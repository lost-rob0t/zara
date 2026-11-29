"""Experimental Prolog-RLM conversational backend for Zara.

This module is intentionally backend-scoped: RuntimeHost remains Zara's only
runtime owner, Zara's ToolRegistry remains effect authority, and planner
completions run outside Zara's PySWIP process — either in a local swipl
subprocess (default) or on a loopback ZARA-RUNTIME/1 sidecar when
``prolog_rlm.sidecar_endpoint`` is configured.
"""

from __future__ import annotations

import asyncio
import hashlib
import http.client
import json
import logging
import os
import threading
from dataclasses import dataclass, field, replace
from pathlib import Path
from typing import Any, Callable, Mapping, Optional
from urllib.parse import urlsplit

from ..agent.approval import ApprovalRequest, ToolApprovalController, valid_tool_name
from ..latency import LatencyTrace
from . import bridge as runtime_bridge
from . import events
from .backend import RuntimeBackend, RuntimeTurnResult, UnsupportedRuntimeCommand

logger = logging.getLogger(__name__)


class PrologRLMRuntimeError(RuntimeError):
    """The experimental Prolog-RLM runtime could not complete a bounded turn."""


class PrologRLMProtocolError(PrologRLMRuntimeError):
    """Prolog-RLM returned an invalid or unauthorized planner action."""


def serialize_planner_context(context: dict[str, Any], limit_bytes: int) -> str:
    """Render one bounded planner context payload shared by every transport."""

    if limit_bytes < 1024:
        raise PrologRLMRuntimeError("prolog_rlm.context_bytes must be at least 1024")
    context_text = json.dumps(
        context,
        ensure_ascii=False,
        separators=(",", ":"),
        default=str,
    )
    if len(context_text.encode("utf-8")) > limit_bytes:
        raise PrologRLMProtocolError(
            f"Prolog-RLM planner context exceeds configured {limit_bytes}-byte ceiling"
        )
    return context_text


def parse_planner_action(text: str) -> dict[str, Any]:
    """Parse the single planner action from a Prolog-RLM completion."""

    candidate = text.strip()
    if candidate.startswith("```") and candidate.endswith("```"):
        lines = candidate.splitlines()
        if len(lines) >= 3:
            candidate = "\n".join(lines[1:-1]).strip()
    try:
        action = json.loads(candidate)
    except json.JSONDecodeError as error:
        raise PrologRLMProtocolError(
            "Prolog-RLM planner output is not valid JSON"
        ) from error
    if not isinstance(action, dict):
        raise PrologRLMProtocolError(
            "Prolog-RLM planner action must be an object"
        )
    action_type = action.get("type")
    if action_type == "final":
        response = action.get("text")
        if not isinstance(response, str) or not response.strip():
            raise PrologRLMProtocolError(
                "final action requires non-empty text"
            )
        return {"type": "final", "text": response.strip()}
    if action_type == "tool":
        name = action.get("name")
        arguments = action.get("arguments")
        if not valid_tool_name(name):
            raise PrologRLMProtocolError("tool action has an invalid name")
        if not isinstance(arguments, dict):
            raise PrologRLMProtocolError(
                "tool action arguments must be an object"
            )
        return {"type": "tool", "name": name, "arguments": arguments}
    raise PrologRLMProtocolError(
        "planner action type must be 'tool' or 'final'"
    )


TURN_HOOK_STAGES = frozenset(
    {
        "before_turn",
        "on_prompt_complete",
        "after_completion",
        "on_turn_finish",
    }
)


@dataclass(frozen=True)
class RuntimeTurnHookContext:
    stage: str
    turn_id: str = ""
    conversation_id: str = ""
    text: str = ""
    response: str = ""
    steps: int = 0
    tool_results: tuple[dict[str, Any], ...] = ()
    metadata: Mapping[str, Any] = field(default_factory=dict)

    def with_updates(self, **changes) -> "RuntimeTurnHookContext":
        return replace(self, **changes)


RuntimeTurnHook = Callable[[RuntimeTurnHookContext], Optional[RuntimeTurnHookContext]]


class RuntimeTurnHookRegistry:
    """Ordered, process-local lifecycle hooks for Prolog-RLM runtime turns.

    Deliberately separate from the agent-mode hook registry: agent-mode stages
    describe autonomous task actions, these stages describe conversational
    runtime turns. Same contract: hooks return an updated context or None, may
    not change the stage, and exceptions propagate to fail the turn.
    """

    def __init__(self) -> None:
        self._lock = threading.RLock()
        self._hooks: dict[str, list[tuple[int, str, RuntimeTurnHook]]] = {
            stage: [] for stage in TURN_HOOK_STAGES
        }

    def register(
        self,
        stage: str,
        name: str,
        hook: RuntimeTurnHook,
        *,
        priority: int = 100,
    ) -> None:
        if stage not in TURN_HOOK_STAGES:
            raise ValueError(f"unknown runtime turn hook stage {stage!r}")
        name = str(name).strip()
        if not name or len(name) > 128:
            raise ValueError("hook name must contain 1 to 128 characters")
        if not callable(hook):
            raise TypeError("hook must be callable")
        with self._lock:
            hooks = [item for item in self._hooks[stage] if item[1] != name]
            hooks.append((int(priority), name, hook))
            hooks.sort(key=lambda item: (item[0], item[1]))
            self._hooks[stage] = hooks

    def unregister(self, stage: str, name: str) -> bool:
        if stage not in TURN_HOOK_STAGES:
            return False
        with self._lock:
            before = self._hooks[stage]
            after = [item for item in before if item[1] != name]
            self._hooks[stage] = after
            return len(before) != len(after)

    def run(self, context: RuntimeTurnHookContext) -> RuntimeTurnHookContext:
        if context.stage not in TURN_HOOK_STAGES:
            raise ValueError(f"unknown runtime turn hook stage {context.stage!r}")
        with self._lock:
            hooks = tuple(self._hooks[context.stage])
        current = context
        for _, _, hook in hooks:
            updated = hook(current)
            if updated is None:
                continue
            if not isinstance(updated, RuntimeTurnHookContext):
                raise TypeError(
                    "runtime turn hooks must return RuntimeTurnHookContext or None"
                )
            if updated.stage != context.stage:
                raise ValueError("runtime turn hooks may not change lifecycle stage")
            current = updated
        return current

    def clear(self) -> None:
        with self._lock:
            for stage in TURN_HOOK_STAGES:
                self._hooks[stage] = []


runtime_turn_hooks = RuntimeTurnHookRegistry()


def register_runtime_turn_hook(
    stage: str,
    name: str,
    hook: RuntimeTurnHook,
    *,
    priority: int = 100,
) -> None:
    runtime_turn_hooks.register(stage, name, hook, priority=priority)


def unregister_runtime_turn_hook(stage: str, name: str) -> bool:
    return runtime_turn_hooks.unregister(stage, name)


class PrologRLMSubprocessRunner:
    """Run bounded Prolog-RLM completions outside Zara's PySWIP process."""

    def __init__(self, config) -> None:
        section = dict(config.get_section("prolog_rlm") or {})
        self._section = section
        self._processes: dict[str, asyncio.subprocess.Process] = {}
        self._root: Optional[Path] = None

    async def start(self) -> None:
        root_value = str(
            self._section.get("root")
            or os.getenv("ZARA_PROLOG_RLM_ROOT")
            or ""
        ).strip()
        if not root_value:
            raise PrologRLMRuntimeError(
                "Prolog-RLM root is not configured; set ZARA_PROLOG_RLM_ROOT or prolog_rlm.root"
            )
        root = Path(root_value).expanduser().resolve()
        entrypoint = root / "bin" / "prolog-rlm.pl"
        if not root.is_dir() or not entrypoint.is_file():
            raise PrologRLMRuntimeError(f"Prolog-RLM CLI is unavailable under {root}")
        self._root = root

    async def run(
        self,
        *,
        prompt: str,
        context: dict[str, Any],
        turn_id: str,
    ) -> dict[str, Any]:
        if self._root is None:
            await self.start()
        assert self._root is not None

        context_limit = int(self._section.get("context_bytes", 8192))
        context_text = serialize_planner_context(context, context_limit)

        command = [
            str(self._section.get("swipl") or "swipl"),
            "-q",
            "-s",
            str(self._root / "bin" / "prolog-rlm.pl"),
            "--",
            "rlm",
            prompt,
            "--context",
            context_text,
            "--context-bytes",
            str(context_limit),
            "--max-tokens",
            str(int(self._section.get("max_tokens", 512))),
            "--max-cost",
            str(float(self._section.get("max_cost_usd", 0.25))),
            "--time-limit",
            str(float(self._section.get("time_limit", 120.0))),
            "--json",
        ]
        model = str(self._section.get("model") or "").strip()
        endpoint = str(self._section.get("endpoint") or "").strip()
        credential_env = str(
            self._section.get("credential_env") or "OPENAI_API_KEY"
        ).strip()
        reasoning_effort = str(self._section.get("reasoning_effort") or "").strip()
        if model:
            command.extend(["--model", model])
        if endpoint:
            if not model:
                raise PrologRLMRuntimeError(
                    "prolog_rlm.model is required when prolog_rlm.endpoint is set"
                )
            command.extend(["--endpoint", endpoint])
            if bool(self._section.get("no_credential", False)):
                command.append("--no-credential")
            elif credential_env:
                command.extend(["--credential-env", credential_env])
        if reasoning_effort:
            command.extend(["--reasoning-effort", reasoning_effort])

        if turn_id in self._processes:
            raise PrologRLMRuntimeError(
                f"Prolog-RLM turn {turn_id!r} already has a live subprocess"
            )

        process = await asyncio.create_subprocess_exec(
            *command,
            stdout=asyncio.subprocess.PIPE,
            stderr=asyncio.subprocess.PIPE,
        )
        self._processes[turn_id] = process
        process_timeout = float(self._section.get("time_limit", 120.0)) + 5.0
        try:
            stdout, stderr = await asyncio.wait_for(
                process.communicate(), timeout=process_timeout
            )
        except asyncio.TimeoutError as error:
            await self._terminate_process(process)
            raise PrologRLMRuntimeError(
                "Prolog-RLM subprocess exceeded its wall-clock limit"
            ) from error
        except asyncio.CancelledError:
            await self._terminate_process(process)
            raise
        finally:
            self._processes.pop(turn_id, None)

        if process.returncode != 0:
            detail = stderr.decode("utf-8", "replace").strip()
            if len(detail) > 1000:
                detail = detail[-1000:]
            raise PrologRLMRuntimeError(
                f"Prolog-RLM exited with status {process.returncode}: "
                f"{detail or 'no diagnostic'}"
            )
        return self._decode_action(stdout)

    async def cancel(self, turn_id: str) -> None:
        process = self._processes.get(turn_id)
        if process is not None:
            await self._terminate_process(process)

    async def stop(self) -> None:
        for process in tuple(self._processes.values()):
            await self._terminate_process(process)
        self._processes.clear()

    @staticmethod
    async def _terminate_process(process: asyncio.subprocess.Process) -> None:
        if process.returncode is not None:
            return
        try:
            process.terminate()
        except ProcessLookupError:
            return
        try:
            await asyncio.wait_for(process.wait(), timeout=2.0)
        except asyncio.TimeoutError:
            try:
                process.kill()
            except ProcessLookupError:
                return
            await process.wait()

    @classmethod
    def _decode_action(cls, stdout: bytes) -> dict[str, Any]:
        text = stdout.decode("utf-8", "replace").strip()
        envelope = None
        candidates = [text] + list(
            reversed([line.strip() for line in text.splitlines() if line.strip()])
        )
        for candidate in candidates:
            try:
                value = json.loads(candidate)
            except json.JSONDecodeError:
                continue
            if (
                isinstance(value, dict)
                and value.get("schema") == "prolog-rlm.trace.v1"
            ):
                envelope = value
                break
        if envelope is None:
            raise PrologRLMProtocolError(
                "Prolog-RLM did not emit a trace JSON envelope"
            )
        payload = envelope.get("payload")
        output = cls._completion_text(payload)
        return parse_planner_action(output)

    @classmethod
    def _completion_text(cls, payload: Any) -> str:
        if not isinstance(payload, dict):
            raise PrologRLMProtocolError(
                "Prolog-RLM completion payload is not an object"
            )
        value = payload.get("value")
        if isinstance(value, str):
            return value
        if isinstance(value, dict):
            for key in ("text", "reasoning"):
                candidate = value.get(key)
                if isinstance(candidate, str) and candidate.strip():
                    return candidate
        raise PrologRLMProtocolError(
            "Prolog-RLM completion has no text channel"
        )


class PrologRLMSidecarRunner:
    """Run bounded Prolog-RLM completions on a loopback ZARA-RUNTIME/1 sidecar.

    The sidecar is a reasoning transport only. It receives one bounded planner
    request per step and returns one completion; every effect still flows back
    through Zara's canonical ToolRegistry and approval policy.
    """

    _PROTOCOL = "ZARA-RUNTIME/1"
    _RUNTIME_ID = "prolog-rlm"
    _MAX_RESPONSE_BYTES = 262144

    def __init__(self, config) -> None:
        section = dict(config.get_section("prolog_rlm") or {})
        self._section = section
        endpoint = str(section.get("sidecar_endpoint") or "").strip()
        parsed = urlsplit(endpoint)
        if (
            parsed.scheme != "http"
            or parsed.hostname != "127.0.0.1"
            or parsed.username
            or parsed.password
            or parsed.query
            or parsed.fragment
            or parsed.path.rstrip("/") != "/zara-runtime/v1"
        ):
            raise ValueError(
                "Prolog-RLM sidecar endpoint must be loopback "
                "http://127.0.0.1:<port>/zara-runtime/v1 speaking ZARA-RUNTIME/1"
            )
        self._host = parsed.hostname
        self._port = parsed.port or 80
        self._path = parsed.path.rstrip("/")
        time_limit = float(section.get("time_limit", 120.0))
        if time_limit <= 0:
            raise PrologRLMRuntimeError("prolog_rlm.time_limit must be positive")
        self._time_limit = time_limit
        self._started = False
        self._inflight: set[str] = set()
        self._cancelled: set[str] = set()

    async def start(self) -> None:
        if self._started:
            return
        discovery = await asyncio.to_thread(self._request, "discover")
        descriptors = discovery.get("runtimes")
        if not isinstance(descriptors, list) or len(descriptors) != 1:
            raise PrologRLMRuntimeError(
                "Prolog-RLM sidecar discovery returned invalid runtimes"
            )
        descriptor = descriptors[0]
        if (
            not isinstance(descriptor, dict)
            or descriptor.get("id") != self._RUNTIME_ID
        ):
            raise PrologRLMRuntimeError(
                "Prolog-RLM sidecar discovery returned an unexpected runtime"
            )
        if descriptor.get("protocol") != self._PROTOCOL:
            raise PrologRLMRuntimeError("Prolog-RLM sidecar protocol is incompatible")
        if (
            descriptor.get("installed") is not True
            or descriptor.get("available") is not True
            or descriptor.get("health") not in {"ready", "busy"}
        ):
            raise PrologRLMRuntimeError("Prolog-RLM sidecar is unavailable")
        self._started = True

    async def run(
        self,
        *,
        prompt: str,
        context: dict[str, Any],
        turn_id: str,
    ) -> dict[str, Any]:
        if turn_id in self._inflight:
            raise PrologRLMRuntimeError(
                f"Prolog-RLM turn {turn_id!r} already has a live request"
            )
        context_limit = int(self._section.get("context_bytes", 8192))
        context_text = serialize_planner_context(context, context_limit)
        if not self._started:
            await self.start()
        request = {
            "protocol": self._PROTOCOL,
            "request_id": turn_id,
            "mode": "rlm",
            "prompt": prompt,
            "inline_context": context_text,
        }
        self._inflight.add(turn_id)
        try:
            response = await asyncio.to_thread(self._request, "generate", request)
            if turn_id in self._cancelled:
                raise asyncio.CancelledError
            return self._validate_completion(response, turn_id)
        finally:
            self._inflight.discard(turn_id)
            self._cancelled.discard(turn_id)

    async def cancel(self, turn_id: str) -> None:
        if turn_id not in self._inflight:
            return
        self._cancelled.add(turn_id)
        await self._notify_cancel(turn_id)

    async def stop(self) -> None:
        inflight = tuple(self._inflight)
        for turn_id in inflight:
            self._cancelled.add(turn_id)
        for turn_id in inflight:
            await self._notify_cancel(turn_id)
        self._started = False
        self._inflight.clear()

    async def _notify_cancel(self, turn_id: str) -> None:
        try:
            await asyncio.to_thread(
                self._request, "cancel", {"request_id": turn_id}
            )
        except PrologRLMRuntimeError:
            logger.warning(
                "Prolog-RLM sidecar cancel notification failed", exc_info=True
            )

    def _request(self, route: str, payload: Optional[dict] = None) -> dict:
        body = None if payload is None else json.dumps(payload).encode("utf-8")
        connection = http.client.HTTPConnection(
            self._host,
            self._port,
            timeout=self._time_limit + 5.0,
        )
        try:
            connection.request(
                "POST" if body is not None else "GET",
                f"{self._path}/{route}",
                body=body,
                headers={"Content-Type": "application/json"}
                if body is not None
                else {},
            )
            response = connection.getresponse()
            if (
                response.status != 200
                or response.getheader("Content-Type", "").split(";", 1)[0].strip()
                != "application/json"
            ):
                raise PrologRLMRuntimeError(
                    "Prolog-RLM sidecar returned an invalid HTTP response"
                )
            content = response.read(self._MAX_RESPONSE_BYTES + 1)
            if len(content) > self._MAX_RESPONSE_BYTES:
                raise PrologRLMRuntimeError(
                    "Prolog-RLM sidecar response exceeds size limit"
                )
            result = json.loads(content)
        except (OSError, http.client.HTTPException, json.JSONDecodeError) as error:
            raise PrologRLMRuntimeError(
                f"Prolog-RLM sidecar request failed: {error}"
            ) from error
        finally:
            connection.close()
        if not isinstance(result, dict):
            raise PrologRLMRuntimeError(
                "Prolog-RLM sidecar returned an invalid response"
            )
        return result

    def _validate_completion(self, response: dict, turn_id: str) -> dict[str, Any]:
        if (
            response.get("protocol") != self._PROTOCOL
            or response.get("runtime_id") != self._RUNTIME_ID
            or response.get("request_id") != turn_id
        ):
            raise PrologRLMRuntimeError("Prolog-RLM response identity mismatch")
        if response.get("status") != "completed":
            error = response.get("error")
            reason = (
                error.get("message", "runtime failed")
                if isinstance(error, dict)
                else "runtime failed"
            )
            raise PrologRLMRuntimeError(f"Prolog-RLM {reason}")
        answer = response.get("text")
        if not isinstance(answer, str):
            raise PrologRLMRuntimeError("Prolog-RLM returned invalid text")
        return parse_planner_action(answer)


def create_planner_runner(config):
    """Select the planner transport.

    ``prolog_rlm.sidecar_endpoint`` opts into the loopback ZARA-RUNTIME/1
    transport; otherwise bounded completions run in a local swipl subprocess
    exactly as before.
    """

    section = dict(config.get_section("prolog_rlm") or {})
    if str(section.get("sidecar_endpoint") or "").strip():
        return PrologRLMSidecarRunner(config)
    return PrologRLMSubprocessRunner(config)


class PrologRLMRuntimeBackend(RuntimeBackend):
    """Experimental Prolog-RLM backend behind Zara's canonical RuntimeHost."""

    _PLANNER_PROMPT = (
        "You are Zara's Prolog-RLM agentic planner. Return ONLY one compact JSON object. "
        "Never claim a tool ran unless an observation says it ran. "
        "To request a host tool use: "
        "{\"type\":\"tool\",\"name\":\"tool_name\",\"arguments\":{...}}. "
        "To answer the user: {\"type\":\"final\",\"text\":\"...\"}. "
        "Use only tools present in the supplied tool catalog."
    )

    def __init__(
        self,
        config,
        *,
        principal=None,
        prolog_engine=None,
        router=None,
        runner=None,
        tool_registry=None,
        approval_controller: Optional[ToolApprovalController] = None,
        memory_manager=None,
    ) -> None:
        self._config = config
        self._principal = principal
        self._prolog_engine = prolog_engine
        self._router = router
        self._runner = runner if runner is not None else create_planner_runner(config)
        self._tool_registry = tool_registry
        self._approval_controller = approval_controller
        self._memory_manager = memory_manager
        self._conversation_manager = None
        self._publisher = runtime_bridge.publish
        self._started = False
        self._memory_session: Optional[str] = None
        self._history: dict[str, list[dict[str, str]]] = {}

    def bind_event_publisher(self, publisher) -> None:
        self._publisher = publisher
        if self._approval_controller is not None:
            self._approval_controller.bind_event_publisher(publisher)

    async def start(self) -> None:
        if self._started:
            return
        start_runner = getattr(self._runner, "start", None)
        if start_runner is not None:
            await start_runner()

        if self._memory_manager is None:
            from ..memory import build_memory_manager

            self._memory_manager = build_memory_manager(
                self._config.get_section("memory"),
                principal=self._principal,
            )
        if self._tool_registry is None:
            from ..agent.tools.registry import ToolRegistry

            self._tool_registry = ToolRegistry(self._prolog_engine, self._config)
            self._tool_registry.load_builtin_tools(self._memory_manager)
            for plugin_dir in self._config.get_module_search_paths():
                self._tool_registry.load_user_tools(str(plugin_dir))
        await self._tool_registry.prepare_async()

        if self._approval_controller is None:
            approval = self._config.get_section("tool_approval")
            self._approval_controller = ToolApprovalController(
                timeout_seconds=float(approval.get("timeout_seconds", 300.0)),
                max_pending=int(approval.get("max_pending", 8)),
                publisher=self._publisher,
            )
        else:
            self._approval_controller.bind_event_publisher(self._publisher)

        from ..agent.conversation import ConversationManager

        agent = self._config.get_section("agent")
        self._conversation_manager = ConversationManager(
            timeout_seconds=int(agent.get("conversation_timeout", 60)),
            principal=self._principal,
        )
        self._started = True

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id: Optional[str] = None,
        context_ids: tuple[str, ...] = (),
        latency_trace: Optional[LatencyTrace] = None,
    ) -> RuntimeTurnResult:
        if (
            not self._started
            or self._tool_registry is None
            or self._approval_controller is None
        ):
            raise RuntimeError("runtime backend is not started")
        if context_ids:
            raise UnsupportedRuntimeCommand(
                "context attachments are not wired into the Prolog-RLM backend yet"
            )

        text = self._run_turn_hook(
            "before_turn",
            turn_id=turn_id,
            conversation_id=conversation_id,
            text=text,
        ).text

        routed = await self._route_before_agent(
            text,
            conversation_id=conversation_id,
            latency_trace=latency_trace,
        )
        if routed is not None:
            return self._finish_turn(
                routed,
                turn_id=turn_id,
                conversation_id=conversation_id,
                text=text,
            )

        agent_config = self._config.get_section("agent")
        max_steps = int(agent_config.get("max_steps", 10))
        if max_steps < 1:
            raise PrologRLMRuntimeError("agent.max_steps must be at least one")

        observations: list[dict[str, Any]] = []
        tool_results: list[dict[str, Any]] = []
        for step in range(max_steps):
            context = await self._planner_context(
                text,
                conversation_id=conversation_id,
                observations=observations,
                step=step,
                max_steps=max_steps,
            )
            action = await self._runner.run(
                prompt=self._PLANNER_PROMPT,
                context=context,
                turn_id=turn_id,
            )
            action = self._validate_action(action)
            if action["type"] == "final":
                response = self._run_turn_hook(
                    "on_prompt_complete",
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    text=text,
                    response=action["text"],
                ).response
                response = self._run_turn_hook(
                    "after_completion",
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    text=text,
                    response=response,
                    steps=step + 1,
                    tool_results=tuple(tool_results),
                ).response
                self._publisher(
                    events.AssistantStarted(
                        turn_id=turn_id,
                        conversation_id=conversation_id,
                        label="prolog-rlm",
                    )
                )
                self._publisher(
                    events.AssistantComplete(
                        turn_id=turn_id,
                        conversation_id=conversation_id,
                        label="prolog-rlm",
                        text=response,
                        success=True,
                    )
                )
                await self._record_completed_turn(
                    text, response, conversation_id
                )
                return self._finish_turn(
                    RuntimeTurnResult(
                        response=response,
                        tool_results=tuple(tool_results),
                        metadata={"backend": "prolog_rlm", "steps": step + 1},
                    ),
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    text=text,
                )

            result = await self._execute_tool_action(
                action,
                turn_id=turn_id,
                conversation_id=conversation_id,
                step=step,
            )
            observations.append(result)
            tool_results.append(result)

        raise PrologRLMProtocolError(
            f"Prolog-RLM reached Zara's {max_steps}-step agent ceiling without a final action"
        )

    def _run_turn_hook(self, stage: str, **values) -> RuntimeTurnHookContext:
        return runtime_turn_hooks.run(RuntimeTurnHookContext(stage=stage, **values))

    def _finish_turn(
        self,
        result: RuntimeTurnResult,
        *,
        turn_id: str,
        conversation_id: Optional[str],
        text: str,
    ) -> RuntimeTurnResult:
        self._run_turn_hook(
            "on_turn_finish",
            turn_id=turn_id,
            conversation_id=conversation_id,
            text=text,
            response=result.response,
            steps=int(result.metadata.get("steps", 0)),
            metadata=result.metadata,
        )
        return result

    async def _route_before_agent(
        self,
        text: str,
        *,
        conversation_id: Optional[str],
        latency_trace: Optional[LatencyTrace],
    ) -> Optional[RuntimeTurnResult]:
        manager = self._conversation_manager
        if manager is not None:
            manager.update_activity()
        if self._router is None or manager is None:
            return None
        in_conversation = bool(manager.in_conversation)
        state = "conversation" if in_conversation else "passive"
        decision = await self._router.route(
            text,
            state=state,
            latency_trace=latency_trace,
            conversation_id=conversation_id,
        )
        if decision.action == "greeting":
            manager.enter_conversation()
            self._clear_history(conversation_id)
            return RuntimeTurnResult(response=decision.response)
        if decision.action == "end_conversation":
            manager.exit_conversation()
            self._clear_history(conversation_id)
            await self._rotate_memory_session()
            return RuntimeTurnResult(response=decision.response)
        if decision.action == "respond":
            await self._record_completed_turn(
                text, decision.response, conversation_id
            )
            return RuntimeTurnResult(response=decision.response)
        if not in_conversation:
            manager.enter_conversation()
            self._clear_history(conversation_id)
        return None

    async def _planner_context(
        self,
        text: str,
        *,
        conversation_id: Optional[str],
        observations: list[dict[str, Any]],
        step: int,
        max_steps: int,
    ) -> dict[str, Any]:
        from ..agent.prompting import build_agent_system_prompt

        memory_context = await self._memory_context(text)
        history_limit = int(
            self._config.get_section("llm").get("history_limit", 20)
        )
        history = self._history.get(
            self._conversation_key(conversation_id), []
        )[-max(0, history_limit) :]
        return {
            "system_prompt": build_agent_system_prompt(self._config),
            "user_input": text,
            "tools": self._tool_catalog(),
            "observations": observations,
            "conversation": history,
            "memories": memory_context,
            "step": step + 1,
            "max_steps": max_steps,
        }

    async def _memory_context(self, text: str) -> list[str]:
        memory = self._memory_manager
        if memory is None:
            return []
        memory_config = self._config.get_section("memory")
        top_k = int(memory_config.get("top_k", 5))
        max_chars = int(memory_config.get("max_chars", 1200))
        try:
            records = await asyncio.to_thread(memory.retrieve, text, k=top_k)
        except Exception:
            logger.warning(
                "Memory retrieval failed for Prolog-RLM turn", exc_info=True
            )
            return []
        rendered: list[str] = []
        used = 0
        for record in records or []:
            value = record.get("text") if isinstance(record, dict) else str(record)
            if not value:
                continue
            value = str(value)
            remaining = max_chars - used
            if remaining <= 0:
                break
            value = value[:remaining]
            rendered.append(value)
            used += len(value)
        return rendered

    def _tool_catalog(self) -> list[dict[str, Any]]:
        assert self._tool_registry is not None
        section = self._config.get_section("prolog_rlm")
        max_tools = int(section.get("max_tools", 64))
        if max_tools < 1:
            raise PrologRLMRuntimeError("prolog_rlm.max_tools must be at least one")
        catalog = []
        for name in sorted(self._tool_registry.list_tools())[:max_tools]:
            tool = self._tool_registry.get_tool(name)
            if tool is None:
                continue
            description = str(getattr(tool, "description", ""))[:512]
            schema = self._json_safe(getattr(tool, "args", {}))
            catalog.append(
                {
                    "name": name,
                    "description": description,
                    "arguments": schema,
                    "approval_required": bool(
                        self._tool_registry.requires_approval(name)
                    ),
                }
            )
        return catalog

    @classmethod
    def _json_safe(cls, value: Any) -> Any:
        if value is None or isinstance(value, (str, int, float, bool)):
            return value
        if isinstance(value, dict):
            return {
                str(key): cls._json_safe(item) for key, item in value.items()
            }
        if isinstance(value, (list, tuple)):
            return [cls._json_safe(item) for item in value]
        return str(value)

    @staticmethod
    def _validate_action(action: Any) -> dict[str, Any]:
        if not isinstance(action, dict):
            raise PrologRLMProtocolError(
                "Prolog-RLM runner returned a non-object action"
            )
        action_type = action.get("type")
        if action_type == "final":
            text = action.get("text")
            if not isinstance(text, str) or not text.strip():
                raise PrologRLMProtocolError(
                    "final action requires non-empty text"
                )
            return {"type": "final", "text": text.strip()}
        if action_type == "tool":
            name = action.get("name")
            arguments = action.get("arguments")
            if not valid_tool_name(name):
                raise PrologRLMProtocolError("tool action has an invalid name")
            if not isinstance(arguments, dict):
                raise PrologRLMProtocolError(
                    "tool action arguments must be an object"
                )
            return {"type": "tool", "name": name, "arguments": arguments}
        raise PrologRLMProtocolError(
            "runner action type must be 'tool' or 'final'"
        )

    async def _execute_tool_action(
        self,
        action: dict[str, Any],
        *,
        turn_id: str,
        conversation_id: Optional[str],
        step: int,
    ) -> dict[str, Any]:
        assert self._tool_registry is not None
        assert self._approval_controller is not None
        name = action["name"]
        arguments = action["arguments"]
        tool = self._tool_registry.get_tool(name)
        if tool is None:
            raise PrologRLMProtocolError(
                f"Prolog-RLM requested unknown tool {name!r}"
            )

        tool_run_id = self._tool_run_id(turn_id, step, name)
        if self._tool_registry.requires_approval(name):
            resolution = await self._approval_controller.wait_for_decision(
                ApprovalRequest(
                    tool_run_id=tool_run_id,
                    tool_name=name,
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                )
            )
            if resolution.decision != "approve":
                return {
                    "tool": name,
                    "arguments": arguments,
                    "result": f"tool {resolution.decision}",
                    "success": False,
                }
        else:
            self._publisher(
                events.ToolQueued(
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    label=name,
                    tool_run_id=tool_run_id,
                    tool_name=name,
                )
            )

        self._publisher(
            events.ToolStarted(
                turn_id=turn_id,
                conversation_id=conversation_id,
                label=name,
                tool_run_id=tool_run_id,
                tool_name=name,
            )
        )
        try:
            output = await asyncio.to_thread(
                self._tool_registry.execute_tool,
                name,
                **arguments,
            )
        except asyncio.CancelledError:
            self._publisher(
                events.ToolCancelled(
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    label=name,
                    tool_run_id=tool_run_id,
                    tool_name=name,
                    reason="turn cancelled",
                )
            )
            raise
        except Exception as error:
            reason = str(error)[:1000]
            self._publisher(
                events.ToolFailed(
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    label=name,
                    tool_run_id=tool_run_id,
                    tool_name=name,
                    reason=reason,
                )
            )
            return {
                "tool": name,
                "arguments": arguments,
                "result": reason,
                "success": False,
            }

        result = str(output)
        self._publisher(
            events.ToolCompleted(
                turn_id=turn_id,
                conversation_id=conversation_id,
                label=name,
                tool_run_id=tool_run_id,
                tool_name=name,
                success=True,
            )
        )
        return {
            "tool": name,
            "arguments": arguments,
            "result": result,
            "success": True,
        }

    @staticmethod
    def _tool_run_id(turn_id: str, step: int, name: str) -> str:
        payload = f"{turn_id}\0{step}\0{name}".encode("utf-8", "replace")
        digest = hashlib.blake2s(payload, digest_size=12).hexdigest()
        return f"rlm-{digest}"

    async def _record_completed_turn(
        self,
        user_text: str,
        response: str,
        conversation_id: Optional[str],
    ) -> None:
        key = self._conversation_key(conversation_id)
        history = self._history.setdefault(key, [])
        history.extend(
            [
                {"role": "user", "text": user_text},
                {"role": "assistant", "text": response},
            ]
        )
        del history[:-40]

        memory = self._memory_manager
        if memory is None:
            return
        try:
            if self._memory_session is None:
                self._memory_session = await asyncio.to_thread(
                    memory.start_session
                )
            await asyncio.to_thread(
                memory.add_message,
                self._memory_session,
                "user",
                user_text,
            )
            if response:
                await asyncio.to_thread(
                    memory.add_message,
                    self._memory_session,
                    "assistant",
                    response,
                )
        except Exception:
            logger.warning(
                "Memory persistence failed for Prolog-RLM turn", exc_info=True
            )

    async def _rotate_memory_session(self) -> None:
        memory = self._memory_manager
        if memory is None:
            return
        try:
            if self._memory_session is not None:
                await asyncio.to_thread(
                    memory.summarise_session, self._memory_session
                )
            self._memory_session = await asyncio.to_thread(memory.start_session)
        except Exception:
            logger.warning(
                "Memory session rotation failed for Prolog-RLM", exc_info=True
            )

    @staticmethod
    def _conversation_key(conversation_id: Optional[str]) -> str:
        return conversation_id or "__default__"

    def _clear_history(self, conversation_id: Optional[str]) -> None:
        self._history.pop(self._conversation_key(conversation_id), None)

    async def cancel_turn(self, turn_id: str) -> None:
        if self._approval_controller is not None:
            await self._approval_controller.cancel_turn(turn_id)
        await self._runner.cancel(turn_id)

    def register_tools(self, tools) -> None:
        if self._tool_registry is None:
            raise RuntimeError("runtime backend is not started")
        self._tool_registry.register_tools(list(tools))

    def unregister_tools(self, names) -> None:
        if self._tool_registry is not None:
            self._tool_registry.unregister_tools(list(names))

    async def approve_tool(self, tool_run_id: str) -> None:
        if self._approval_controller is None:
            raise RuntimeError("runtime backend is not started")
        await self._approval_controller.approve(tool_run_id)

    async def reject_tool(self, tool_run_id: str, reason: str = "") -> None:
        if self._approval_controller is None:
            raise RuntimeError("runtime backend is not started")
        await self._approval_controller.reject(tool_run_id, reason)

    async def stop(self) -> None:
        self._started = False
        if self._approval_controller is not None:
            await self._approval_controller.shutdown()
        if self._tool_registry is not None:
            await self._tool_registry.shutdown_async()
        await self._runner.stop()
        self._history.clear()
