"""Loopback ZARA-RUNTIME/1 client for the native Prolog-RLM sidecar."""

from __future__ import annotations

import asyncio
import http.client
import json
import logging
import re
import secrets
import threading
import time
from typing import Any, Optional
from urllib.parse import urlsplit

from langchain_core.tools import BaseTool

from ..context import (
    ContextAttachmentScope,
    ContextAttachmentStore,
    ContextSensitivity,
    validate_context_acquisition,
)
from ..principals import PrincipalContext
from .backend import RuntimeBackend, RuntimeTurnResult, UnsupportedRuntimeCommand
from .events import AssistantComplete, AssistantDelta, AssistantStarted, ToolWaitingForUser
from .host_read_callback import HostReadCallbackServer
from .host_effect_callback import HostEffectCallbackServer
from .turn_context import current_turn_capability_lease

MAX_CONTEXT_DOCUMENTS = 16
MAX_DOCUMENT_CONTENT_CHARS = 131072
TOTAL_CONTEXT_LIMIT_CHARS = 262144

logger = logging.getLogger(__name__)


class PrologRLMWatchdogTimeout(RuntimeError):
    """The sidecar approval decision never arrived within the watchdog budget."""


class PrologRLMRuntimeBackend(RuntimeBackend):
    _memory_binding_lock = threading.Lock()

    def __init__(self, endpoint: str, *, principal_id: str, timeout: float = 120.0, approval_watchdog_seconds: float = 120.0, read_tooling=None, host_token: Optional[str] = None, effect_journal=None, provider: Optional[dict] = None, principal=None, attachment_store: Optional[ContextAttachmentStore] = None, prolog_engine=None, file_access_policy=None, approval_policy=None) -> None:
        parsed = urlsplit(endpoint)
        if parsed.scheme != "http" or parsed.hostname != "127.0.0.1" or parsed.username or parsed.password or parsed.query or parsed.fragment or parsed.path.rstrip("/") != "/zara-runtime/v1":
            raise ValueError("Prolog-RLM endpoint must use 127.0.0.1 and ZARA-RUNTIME/1 HTTP")
        if not isinstance(principal_id, str) or not principal_id:
            raise ValueError("principal_id is required")
        if timeout <= 0:
            raise ValueError("timeout must be positive")
        try:
            approval_watchdog = float(approval_watchdog_seconds)
        except (TypeError, ValueError) as error:
            raise ValueError("approval_watchdog_seconds must be a positive number") from error
        if approval_watchdog <= 0:
            raise ValueError("approval_watchdog_seconds must be a positive number")
        self._host = parsed.hostname
        self._port = parsed.port or 80
        self._principal_id = principal_id
        if principal is not None:
            if not isinstance(principal, PrincipalContext):
                raise TypeError("principal must be a PrincipalContext")
            if principal.principal_id != principal_id:
                raise ValueError("principal identity does not match principal_id")
            self._principal = principal
        else:
            self._principal = PrincipalContext(
                principal_id=principal_id, kind="runtime-backend"
            )
        if attachment_store is not None:
            if not isinstance(attachment_store, ContextAttachmentStore):
                raise TypeError("attachment_store must be a ContextAttachmentStore")
            if attachment_store.principal != self._principal:
                raise ValueError("context store principal does not match runtime principal")
        self._attachment_store = attachment_store
        self._owns_attachment_store = False
        self._supports_context_documents = False
        self._supports_streaming = False
        self._prolog_engine = prolog_engine
        if file_access_policy is not None:
            from ..agent.tools.file_access import FileAccessPolicy

            if not isinstance(file_access_policy, FileAccessPolicy):
                raise TypeError("file_access_policy must be a FileAccessPolicy")
        self._file_access_policy = file_access_policy
        if approval_policy is not None:
            from ..agent.approval_policy import ChatApprovalPolicy

            if not isinstance(approval_policy, ChatApprovalPolicy):
                raise TypeError("approval_policy must be a ChatApprovalPolicy")
        self._approval_policy = approval_policy
        self._memory = None
        self._memory_session = None
        self._timeout = timeout
        self._approval_watchdog = approval_watchdog
        self._provider = _validated_provider(provider)
        self._started = False
        self._history: dict[str, list[tuple[str, str]]] = {}
        self._registered_tools: dict[str, BaseTool] = {}
        self._publisher = None
        self._pending_approvals: dict[str, dict] = {}
        self._background_tasks: set[asyncio.Task] = set()
        if read_tooling is not None and not host_token:
            raise ValueError("Prolog-RLM host token is required for file tools")
        self._host_token = host_token
        self._read_tooling = read_tooling
        self._callback = (
            HostReadCallbackServer(read_tooling, token=host_token, generation=secrets.randbits(63) or 1)
            if read_tooling is not None else None
        )
        self._generation = self._callback.generation if self._callback else None
        if effect_journal is not None:
            if not host_token:
                raise ValueError("Prolog-RLM host token is required for effects")
            if self._generation is None:
                self._generation = secrets.randbits(63) or 1
            self._effect = HostEffectCallbackServer(
                self._registered_tools, effect_journal, principal_id=principal_id,
                token=host_token, generation=self._generation,
                publisher=self._publish_stream_event,
            )
        else:
            self._effect = None
        self._available_tools: tuple[str, ...] = ("file_read",) if self._callback else ()

    @property
    def principal_id(self) -> str:
        return self._principal_id

    @property
    def file_access_policy(self):
        """Per-chat file access policy when this backend owns one; else None."""
        return self._file_access_policy

    @property
    def approval_policy(self):
        """Per-chat approval policy when this backend owns one; else None."""
        return self._approval_policy

    def register_tools(self, tools) -> None:
        staged = tuple(tools)
        if any(not isinstance(tool, BaseTool) for tool in staged):
            raise TypeError("Prolog-RLM tools must be LangChain BaseTool instances")
        names = [tool.name for tool in staged]
        if len(set(names)) != len(names) or any(name in self._registered_tools for name in names):
            raise ValueError("Prolog-RLM tool is already registered")
        foreign = [name for name in names if not name.startswith("code_")]
        if foreign:
            raise ValueError(
                "Prolog-RLM sidecar does not bridge host tools: "
                + ", ".join(sorted(foreign))
            )
        self._registered_tools.update((tool.name, tool) for tool in staged)

    def bind_event_publisher(self, publisher) -> None:
        self._publisher = publisher

    def _context_acquisition_store(self) -> ContextAttachmentStore:
        store = self._attachment_store
        if store is None:
            store = ContextAttachmentStore(principal=self._principal)
            store.bind_runtime(self)
            self._attachment_store = store
            self._owns_attachment_store = True
        return store

    def acquire_text_context(
        self, text: str, *, conversation_id: str, display_name: str,
        sensitivity: ContextSensitivity,
    ) -> str:
        validate_context_acquisition(text, conversation_id, display_name, sensitivity)
        store = self._context_acquisition_store()
        return store.acquire_text(
            text, conversation_id=conversation_id, display_name=display_name,
            sensitivity=sensitivity, scope=ContextAttachmentScope.CONVERSATION,
        ).id

    def revoke_text_context(self, context_id: str, *, conversation_id: str) -> bool:
        return self._context_acquisition_store().revoke_conversation(
            context_id, conversation_id=conversation_id
        )

    async def query_prolog(
        self,
        goal: str,
        max_solutions: int,
    ) -> tuple[dict[str, Any], ...]:
        engine = self._prolog_engine
        if engine is None:
            raise UnsupportedRuntimeCommand(
                "the running Zara backend has no Prolog engine"
            )
        return tuple(engine.query_all(goal, max_solutions=max_solutions))

    async def bind_memory_provider(self, provider) -> None:
        bind = getattr(provider, "bind_principal", None)
        if not callable(bind):
            raise TypeError("memory provider must implement bind_principal")
        cancelled = threading.Event()
        try:
            await asyncio.to_thread(
                self._bind_memory_principal, provider, self._principal, cancelled
            )
        finally:
            cancelled.set()
        self._memory = provider
        self._memory_session = None

    @classmethod
    def _bind_memory_principal(cls, provider, principal, cancelled) -> None:
        if not cls._memory_binding_lock.acquire(timeout=1.0):
            raise RuntimeError("memory provider binding is busy")
        try:
            if cancelled.is_set():
                raise RuntimeError("memory provider binding was cancelled")
            previous = getattr(provider, "principal", None)
            previous_id = getattr(provider, "principal_id", None)
            if (previous is not None and previous != principal) or (
                previous_id is not None and previous_id != principal.principal_id
            ):
                raise ValueError("memory provider is already bound to another principal")
            provider.bind_principal(principal)
            if cancelled.is_set():
                raise RuntimeError("memory provider binding was cancelled")
            bound = getattr(provider, "principal", None)
            if (
                not isinstance(bound, PrincipalContext)
                or bound != principal
                or getattr(provider, "principal_id", None) != principal.principal_id
            ):
                raise ValueError("memory provider principal does not match runtime principal")
        finally:
            cls._memory_binding_lock.release()

    async def _persist_turn(self, text: str, response: str) -> None:
        memory = self._memory
        if memory is None:
            return
        try:
            if self._memory_session is None:
                self._memory_session = await asyncio.to_thread(memory.start_session)
            await asyncio.to_thread(memory.add_message, self._memory_session, "user", text)
            if response:
                await asyncio.to_thread(
                    memory.add_message, self._memory_session, "assistant", response
                )
        except Exception:
            logger.warning("Memory persistence failed for prolog-rlm turn", exc_info=True)

    async def _rotate_memory_session(self) -> None:
        memory = self._memory
        if memory is None:
            return
        try:
            session = self._memory_session
            if session is not None:
                await asyncio.to_thread(memory.summarise_session, session)
            self._memory_session = None
        except Exception:
            logger.warning(
                "Memory session rotation failed for prolog-rlm backend", exc_info=True
            )

    def customization_diagnostics(self):
        from ..agent import CustomizationDiagnostic
        from ..agent.loops import AgentLoopDiagnostic

        return CustomizationDiagnostic(
            hooks_enabled=False,
            allow_override=False,
            configured_backend="prolog_rlm",
            backend_known=True,
            backend_owner="core",
            advice=(),
            backends=(AgentLoopDiagnostic(
                registration_id=1, name="prolog_rlm", owner="core",
            ),),
            override_winner_id=None,
            override_winner_owner=None,
            override_conflict=False,
        )

    def unregister_tools(self, names) -> None:
        for name in names:
            self._registered_tools.pop(name, None)

    def _request(self, route: str, payload: Optional[dict] = None) -> dict:
        body = None if payload is None else json.dumps(payload).encode("utf-8")
        connection = http.client.HTTPConnection(self._host, self._port, timeout=self._timeout)
        try:
            headers = {"Content-Type": "application/json"} if body is not None else {}
            if self._host_token:
                headers["Authorization"] = f"Bearer {self._host_token}"
            connection.request(
                "POST" if body is not None else "GET",
                f"/zara-runtime/v1/{route}",
                body=body,
                headers=headers,
            )
            response = connection.getresponse()
            if response.status != 200 or response.getheader("Content-Type", "").split(";", 1)[0].strip() != "application/json":
                raise RuntimeError("Prolog-RLM returned an invalid HTTP response")
            content = response.read(262145)
            if len(content) > 262144:
                raise RuntimeError("Prolog-RLM response exceeds size limit")
            result = json.loads(content)
        finally:
            connection.close()
        if not isinstance(result, dict):
            raise RuntimeError("Prolog-RLM returned an invalid response")
        return result

    async def start(self) -> None:
        if self._effect is not None:
            self._effect.start()
        if self._callback is not None:
            self._callback.start()
            try:
                configured = await asyncio.to_thread(self._request, "host-config", {
                    "protocol": "ZARA-RUNTIME/1",
                    "endpoint": self._callback.endpoint,
                    "generation": self._generation,
                    "tools": [{
                        "name": "file_read",
                        "description": "Read UTF-8 text in the configured repository",
                        "arguments": {"type": "object", "properties": {"path": {"type": "string"}}, "required": ["path"]},
                        "result": {"type": "object", "properties": {"content": {"type": "string"}}, "required": ["content"]},
                    }],
                })
                if configured != {"protocol": "ZARA-RUNTIME/1", "status": "configured", "generation": self._generation}:
                    raise RuntimeError("Prolog-RLM host tool configuration was rejected")
            except BaseException:
                self._callback.stop()
                if self._effect is not None:
                    self._effect.stop()
                raise
        try:
            discovery = await asyncio.to_thread(self._request, "discover")
            descriptors = discovery.get("runtimes", [])
            if not isinstance(descriptors, list) or len(descriptors) != 1:
                raise RuntimeError("Prolog-RLM discovery returned invalid runtimes")
            descriptor = descriptors[0]
            if not isinstance(descriptor, dict) or descriptor.get("id") != "prolog-rlm":
                raise RuntimeError("Prolog-RLM discovery returned an unexpected runtime")
            if descriptor.get("protocol") != "ZARA-RUNTIME/1":
                raise RuntimeError("Prolog-RLM protocol is incompatible")
            if descriptor.get("installed") is not True or descriptor.get("available") is not True or descriptor.get("health") not in {"ready", "busy"}:
                raise RuntimeError("Prolog-RLM runtime is unavailable")
            if self._callback is not None and descriptor.get("supports_host_tools") is not True:
                raise RuntimeError("Prolog-RLM host tools are unavailable")
            self._supports_context_documents = descriptor.get("supports_context_documents") is True
            self._supports_streaming = descriptor.get("supports_streaming") is True
        except BaseException:
            if self._callback is not None:
                self._callback.stop()
            if self._effect is not None:
                self._effect.stop()
            raise
        self._started = True

    def _kb_effecting_tools(self) -> Optional[set[str]]:
        """Effect tool names from the KB registry, or None to fall back.

        The KB owns effect classification (kb/tool_effects.pl); a missing
        engine or a consult failure falls back to the built-in effect set
        so an unclassifiable surface never widens permissions.
        """
        engine = self._prolog_engine
        if engine is None:
            return None
        try:
            rows = engine.query_all("kb_tool_effects:effecting_tool(Tool)")
        except Exception:
            logger.warning(
                "KB effect registry consult failed; using the built-in effect set",
                exc_info=True,
            )
            return None
        names = {
            row["Tool"] for row in rows
            if isinstance(row.get("Tool"), str)
        }
        return names or None

    async def finalize_tools(self) -> None:
        if not self._started:
            raise RuntimeError("Prolog-RLM runtime is not started")
        if not self._registered_tools:
            return
        read_tools = tuple(tool for tool in self._registered_tools.values()
                           if (tool.metadata or {}).get("zara_read_only") is True)
        effect_names = self._kb_effecting_tools()
        if effect_names is None:
            effect_names = {"code_tasks", "code_task_cancel"}
        effect_tools = tuple(tool for tool in self._registered_tools.values()
                             if tool.name in effect_names)
        if not read_tools and not effect_tools:
            return
        if self._host_token is None:
            raise RuntimeError("Prolog-RLM host token is required for registered tools")
        if effect_tools and self._effect is None:
            raise RuntimeError("Prolog-RLM effect journal is required for registered effect tools")
        if read_tools:
            if self._callback is not None:
                await asyncio.to_thread(self._callback.stop)
            self._callback = HostReadCallbackServer(
                self._read_tooling, token=self._host_token,
                generation=self._generation, read_tools=read_tools,
            )
            self._callback.start()
        descriptors = []
        if self._read_tooling is not None:
            descriptors.append({
                "name": "file_read", "description": "Read UTF-8 text in the configured repository",
                "arguments": {"type": "object", "properties": {"path": {"type": "string"}}, "required": ["path"]},
                "result": {"type": "object", "properties": {"content": {"type": "string"}}, "required": ["content"]},
            })
        if self._callback is not None:
            descriptors.extend(self._callback.read_tool_descriptors)
        for name, tool in self._registered_tools.items():
            if name not in effect_names:
                continue
            if not (tool.metadata or {}).get("zara_requires_approval"):
                raise RuntimeError("Prolog-RLM effect tool lacks approval policy")
            schema = tool.args_schema.model_json_schema() if tool.args_schema else tool.get_input_schema().model_json_schema()
            descriptors.append({
                "name": name, "description": tool.description[:512], "effect": "process",
                "arguments": _reduced_schema(schema, schema.get("$defs", {})),
                "result": {"type": "object", "properties": {"result": {"type": "string"}}, "required": ["result"]},
            })
        configured = await asyncio.to_thread(self._request, "host-config", {
            "protocol": "ZARA-RUNTIME/1",
            "endpoint": self._callback.endpoint if self._callback else "http://127.0.0.1:1/zara-host-tool/v1/read",
            **({"effect_endpoint": self._effect.endpoint} if effect_tools else {}),
            "generation": self._generation,
            "tools": descriptors,
        })
        if configured != {"protocol": "ZARA-RUNTIME/1", "status": "configured", "generation": self._generation}:
            raise RuntimeError("Prolog-RLM effect tool configuration was rejected")
        self._available_tools = tuple(descriptor["name"] for descriptor in descriptors)

    async def submit_turn(
        self,
        text: str,
        *,
        turn_id: str,
        conversation_id: Optional[str] = None,
        context_ids: tuple[str, ...] = (),
        system_context: Optional[str] = None,
        conversation_history: Optional[list] = None,
        latency_trace=None,
        regenerate_of_turn: Optional[str] = None,
    ) -> RuntimeTurnResult:
        del regenerate_of_turn  # Prolog-RLM owns its own dialogue-state context
        if not self._started:
            raise RuntimeError("Prolog-RLM runtime is not started")
        documents: list[dict[str, str]] = []
        if context_ids:
            store = self._attachment_store
            if store is None:
                raise UnsupportedRuntimeCommand(
                    "context attachments require an explicitly configured store"
                )
            if not conversation_id:
                raise ValueError("context attachments require a conversation identity")
            lease = store.begin_turn(conversation_id=conversation_id, turn_id=turn_id)
            try:
                documents = store.documents(
                    context_ids, conversation_id=conversation_id, turn_id=turn_id
                )
            finally:
                store.finish_turn(lease)
        key = conversation_id or "default"
        task_turn = conversation_history is not None or system_context is not None
        if conversation_history is None:
            entries = self._history.get(key, [])
        else:
            entries = []
            for entry in conversation_history:
                if not isinstance(entry, dict) or entry.get("role") not in {"user", "assistant", "system"} or not isinstance(entry.get("content"), str):
                    raise ValueError("conversation_history contains an invalid message")
                entries.append((entry["role"], entry["content"]))
        history = "\n".join(f"{role}: {content}" for role, content in entries)
        context = "\n".join(part for part in (system_context or "", history) if part)
        if len(context) > 262144:
            raise ValueError("Prolog-RLM inline context exceeds size limit")
        request = {"protocol": "ZARA-RUNTIME/1", "request_id": turn_id, "mode": "rlm", "prompt": text, "inline_context": context}
        if self._provider is not None:
            request["provider"] = self._provider
        if documents:
            if not self._supports_context_documents:
                raise RuntimeError("Prolog-RLM sidecar does not support context documents")
            _validate_context_documents(documents, len(context))
            request["context_documents"] = documents
        # Streaming turns cannot interleave the synchronous approval flow:
        # effect tools keep the buffered transport.
        use_streaming = self._supports_streaming and self._effect is None
        if use_streaming:
            request["stream"] = True
        if self._callback is not None:
            self._callback.register_turn(turn_id, current_turn_capability_lease(), conversation_id)
        if self._available_tools:
            request["host_tools"] = list(self._available_tools)
        try:
            if use_streaming:
                answer = await self._submit_turn_streaming(request, turn_id, conversation_id)
                response = {"protocol": "ZARA-RUNTIME/1", "runtime_id": "prolog-rlm", "request_id": turn_id, "status": "completed", "text": answer}
            else:
                response = await asyncio.to_thread(self._request, "generate", request)
                while response.get("status") == "approval_required":
                    response = await self._await_approval(response, turn_id, conversation_id)
        finally:
            if self._callback is not None:
                self._callback.unregister_turn(turn_id)
        if response.get("protocol") != "ZARA-RUNTIME/1" or response.get("runtime_id") != "prolog-rlm" or response.get("request_id") != turn_id:
            raise RuntimeError("Prolog-RLM response identity mismatch")
        if response.get("status") != "completed":
            error = response.get("error")
            reason = error.get("message", "runtime failed") if isinstance(error, dict) else "runtime failed"
            raise RuntimeError(f"Prolog-RLM {reason}")
        answer = response.get("text")
        if not isinstance(answer, str):
            raise RuntimeError("Prolog-RLM returned invalid text")
        if not task_turn:
            await self._persist_turn(text, answer)
        metadata = {"runtime_id": "prolog-rlm"}
        if conversation_history is None:
            metadata.update({"history_turn_id": turn_id, "history_key": key, "history_input": text})
        return RuntimeTurnResult(response=answer, metadata=metadata)

    async def _submit_turn_streaming(
        self, request: dict, turn_id: str, conversation_id: Optional[str],
    ) -> str:
        handshake = await asyncio.to_thread(self._request, "generate", request)
        if (handshake.get("protocol") != "ZARA-RUNTIME/1"
                or handshake.get("runtime_id") != "prolog-rlm"
                or handshake.get("request_id") != turn_id
                or handshake.get("status") != "streaming"):
            raise RuntimeError("Prolog-RLM streaming handshake mismatch")
        cursor = 0
        started = False
        deadline = time.monotonic() + self._timeout
        while True:
            if time.monotonic() > deadline:
                raise RuntimeError("Prolog-RLM streaming turn timed out")
            poll = await asyncio.to_thread(self._request, "events", {
                "protocol": "ZARA-RUNTIME/1", "request_id": turn_id, "after": cursor,
            })
            if (poll.get("protocol") != "ZARA-RUNTIME/1"
                    or poll.get("runtime_id") != "prolog-rlm"
                    or poll.get("request_id") != turn_id):
                raise RuntimeError("Prolog-RLM events response identity mismatch")
            for event in poll.get("events", []):
                if not isinstance(event, dict):
                    raise RuntimeError("Prolog-RLM events response is invalid")
                seq = event.get("seq")
                if isinstance(seq, int) and seq > cursor:
                    cursor = seq
                kind = event.get("type")
                if kind == "started":
                    if not started:
                        started = True
                        self._publish_stream_event(AssistantStarted(
                            turn_id=turn_id, conversation_id=conversation_id,
                            label="agent",
                        ))
                elif kind == "delta":
                    delta = event.get("text")
                    if not isinstance(delta, str):
                        raise RuntimeError("Prolog-RLM stream delta is invalid")
                    if not started:
                        started = True
                        self._publish_stream_event(AssistantStarted(
                            turn_id=turn_id, conversation_id=conversation_id,
                            label="agent",
                        ))
                    self._publish_stream_event(AssistantDelta(
                        turn_id=turn_id, conversation_id=conversation_id,
                        label="agent", text=delta,
                    ))
            status = poll.get("status")
            if status == "completed":
                reply = poll.get("reply")
                if (not isinstance(reply, dict)
                        or reply.get("request_id") != turn_id
                        or reply.get("status") != "completed"):
                    raise RuntimeError("Prolog-RLM streaming reply identity mismatch")
                answer = reply.get("text")
                if not isinstance(answer, str):
                    raise RuntimeError("Prolog-RLM returned invalid text")
                self._publish_stream_event(AssistantComplete(
                    turn_id=turn_id, conversation_id=conversation_id,
                    label="agent", text=answer,
                ))
                return answer
            if status == "failed":
                reply = poll.get("reply")
                error = reply.get("error") if isinstance(reply, dict) else None
                reason = (error.get("message", "runtime failed")
                          if isinstance(error, dict) else "runtime failed")
                raise RuntimeError(f"Prolog-RLM {reason}")
            if status == "not_found":
                raise RuntimeError("Prolog-RLM streaming state is gone")
            await asyncio.sleep(0.05)

    def _publish_stream_event(self, event) -> None:
        if self._publisher is None:
            return
        try:
            self._publisher(event)
        except Exception:
            logger.debug(
                "Prolog-RLM stream event publication failed for turn %s",
                event.turn_id,
                exc_info=True,
            )

    async def _await_approval(self, response: dict, turn_id: str, conversation_id: Optional[str]) -> dict:
        if response.get("protocol") != "ZARA-RUNTIME/1" or response.get("runtime_id") != "prolog-rlm" or response.get("request_id") != turn_id or response.get("generation") != self._generation:
            raise RuntimeError("Prolog-RLM approval identity mismatch")
        approvals = response.get("approvals")
        if not isinstance(approvals, list) or len(approvals) != 1 or not isinstance(approvals[0], dict):
            raise RuntimeError("Prolog-RLM returned invalid approvals")
        approval = approvals[0]
        approval_id = approval.get("id")
        name = approval.get("name")
        if (not isinstance(approval_id, str) or not approval_id
                or name not in {"code_tasks", "code_task_cancel"}
                or name not in self._registered_tools
                or approval.get("effect") not in {"write", "process"}
                or not isinstance(approval.get("args"), dict)
                or any(not isinstance(approval.get(key), str) or not approval[key]
                       for key in ("fingerprint", "attempt_id", "effect_fingerprint", "idempotency_key"))):
            raise RuntimeError("Prolog-RLM requested an unknown tool approval")
        if approval_id in self._pending_approvals:
            raise RuntimeError("Prolog-RLM duplicated an approval id")
        pending = await asyncio.to_thread(self._request, "host-pending", {
            "protocol": "ZARA-RUNTIME/1", "request_id": turn_id,
            "generation": self._generation,
        })
        if (pending.get("protocol") != "ZARA-RUNTIME/1"
                or pending.get("request_id") != turn_id
                or pending.get("generation") != self._generation
                or pending.get("status") != "approval_required"
                or approval not in pending.get("approvals", [])):
            raise RuntimeError("Prolog-RLM pending approval mismatch")
        lease = current_turn_capability_lease()
        if not lease.active or lease.turn_id != turn_id:
            raise RuntimeError("Prolog-RLM turn capability is stale")
        if self._effect is None:
            raise RuntimeError("Prolog-RLM effect callback is unavailable")
        if self._policy_skips_approval(conversation_id, name):
            logger.info(
                "Prolog-RLM effect %s auto-approved by chat policy for %s",
                name, conversation_id,
            )
            self._effect.register_approval(turn_id, approval, lease)
            try:
                return await self._drive_approval({
                    "protocol": "ZARA-RUNTIME/1", "request_id": turn_id,
                    "generation": self._generation, "approval_id": approval_id,
                }, "approve", lease)
            finally:
                self._effect.unregister_approval(approval_id)
        future = asyncio.get_running_loop().create_future()
        self._pending_approvals[approval_id] = {
            "turn_id": turn_id, "generation": self._generation, "lease": lease,
            "future": future, "approval": approval,
        }
        self._effect.register_approval(turn_id, approval, lease)
        try:
            if self._publisher is not None:
                self._publisher(ToolWaitingForUser(
                    turn_id=turn_id, conversation_id=conversation_id,
                    tool_run_id=approval_id, tool_name=name,
                    prompt=f"Allow {name} to run?",
                ))
            return await asyncio.wait_for(future, timeout=self._approval_watchdog)
        except asyncio.TimeoutError:
            self._cancel_pending_decisions(turn_id)
            self._abandon_turn(turn_id)
            raise PrologRLMWatchdogTimeout(
                f"prolog sidecar did not respond within {self._approval_watchdog:g}s; turn failed"
            ) from None
        finally:
            self._effect.unregister_approval(approval_id)
            self._pending_approvals.pop(approval_id, None)

    def _policy_skips_approval(self, conversation_id: Optional[str], name: str) -> bool:
        policy = self._approval_policy
        if policy is None or not conversation_id:
            return False
        return (
            policy.policy_for(conversation_id) == "allow_all"
            or policy.allows_tool(conversation_id, name)
        )

    def _cancel_pending_decisions(self, turn_id: str) -> None:
        for pending in self._pending_approvals.values():
            if pending["turn_id"] == turn_id and not pending["future"].done():
                pending["future"].cancel()

    def _abandon_turn(self, turn_id: str) -> None:
        async def abandon() -> None:
            try:
                if self._started:
                    await asyncio.to_thread(self._request, "cancel", {"request_id": turn_id})
            except Exception:
                logger.debug(
                    "Prolog-RLM sidecar cancel for watchdog-expired turn %s failed",
                    turn_id,
                    exc_info=True,
                )

        task = asyncio.create_task(abandon())
        self._background_tasks.add(task)
        task.add_done_callback(self._background_tasks.discard)

    async def approve_tool(self, tool_run_id: str) -> None:
        await self._decide_tool(tool_run_id, "approve")

    async def reject_tool(self, tool_run_id: str, reason: str = "") -> None:
        await self._decide_tool(tool_run_id, "deny")

    def _require_approval_policy(self):
        policy = self._approval_policy
        if policy is None:
            raise UnsupportedRuntimeCommand(
                "approval policy is not available in this runtime backend"
            )
        return policy

    async def allow_tool_always(
        self,
        conversation_id: str,
        tool_name: str,
        tool_run_id: Optional[str] = None,
    ) -> None:
        policy_store = self._require_approval_policy()
        policy_store.allow_tool_always(conversation_id, tool_name, actor="desktop")
        if tool_run_id:
            await self.approve_tool(tool_run_id)

    def clear_tool_always(
        self, conversation_id: str, tool_name: str, actor: str = "desktop"
    ) -> tuple[bool, str, tuple[str, ...]]:
        policy_store = self._require_approval_policy()
        revoked = policy_store.forget_tool_always(conversation_id, tool_name, actor=actor)
        return revoked, policy_store.policy_for(conversation_id), policy_store.allowed_tools(
            conversation_id
        )

    def set_chat_approval_policy(
        self, conversation_id: str, policy: str, actor: str = "desktop"
    ) -> tuple[str, tuple[str, ...]]:
        policy_store = self._require_approval_policy()
        applied = policy_store.set_policy(conversation_id, policy, actor=actor)
        return applied, policy_store.allowed_tools(conversation_id)

    def chat_approval_policy(self, conversation_id: str) -> tuple[str, tuple[str, ...]]:
        policy_store = self._require_approval_policy()
        return policy_store.policy_for(conversation_id), policy_store.allowed_tools(
            conversation_id
        )

    def approval_inputs(self, tool_run_id: str) -> tuple[str, str]:
        from ..agent.approval import (
            MAX_APPROVAL_INPUTS_BYTES,
            ToolApprovalError,
            approval_inputs_preview,
        )

        pending = self._pending_approvals.get(tool_run_id)
        if pending is None:
            raise ToolApprovalError("tool approval is not pending")
        approval = pending["approval"]
        return approval.get("name", ""), approval_inputs_preview(
            approval.get("args"), max_bytes=MAX_APPROVAL_INPUTS_BYTES
        )

    async def _decide_tool(self, tool_run_id: str, decision: str) -> None:
        pending = self._pending_approvals.get(tool_run_id)
        if pending is None or not pending["lease"].active or pending["future"].done():
            raise RuntimeError("Prolog-RLM approval is unknown or stale")
        identity = {"protocol": "ZARA-RUNTIME/1", "request_id": pending["turn_id"],
                    "generation": pending["generation"], "approval_id": tool_run_id}
        try:
            result = await self._drive_approval(identity, decision, pending["lease"])
            pending["future"].set_result(result)
        except BaseException as error:
            if not pending["future"].done():
                pending["future"].set_exception(error)
            raise

    async def _drive_approval(self, identity: dict, decision: str, lease) -> dict:
        reply = await asyncio.to_thread(self._request, "host-approval", {**identity, "decision": decision})
        if any(reply.get(key) != value for key, value in identity.items()) or reply.get("status") != "accepted":
            raise RuntimeError("Prolog-RLM approval response mismatch")
        for _ in range(100):
            if not lease.active:
                raise RuntimeError("Prolog-RLM approval became stale")
            status = await asyncio.to_thread(self._request, "host-approval-status", identity)
            if any(status.get(key) != value for key, value in identity.items()):
                raise RuntimeError("Prolog-RLM approval status mismatch")
            if status.get("status") == "completed":
                result = await asyncio.to_thread(self._request, "resume", identity)
                if result.get("request_id") != identity["request_id"] or result.get("protocol") != "ZARA-RUNTIME/1":
                    raise RuntimeError("Prolog-RLM resumed turn identity mismatch")
                return result
            if status.get("status") not in {"accepted", "running", "in_progress"}:
                raise RuntimeError("Prolog-RLM approval did not complete")
            await asyncio.sleep(0.1)
        raise RuntimeError("Prolog-RLM approval timed out")

    def commit_turn_result(
        self,
        result: RuntimeTurnResult,
        *,
        turn_id: str,
        conversation_id: Optional[str] = None,
    ) -> None:
        metadata = result.metadata
        key = conversation_id or "default"
        if metadata.get("history_turn_id") != turn_id or metadata.get("history_key") != key:
            return
        prompt = metadata.get("history_input")
        if not isinstance(prompt, str):
            return
        if key not in self._history and len(self._history) >= 32:
            self._history.pop(next(iter(self._history)))
        entries = self._history.setdefault(key, [])
        entries.extend((("user", prompt), ("assistant", result.response)))
        while len(entries) > 16 or sum(len(content) for _, content in entries) > 32768:
            entries.pop(0)

    async def cancel_turn(self, turn_id: str) -> None:
        self._cancel_pending_decisions(turn_id)
        if self._started:
            await asyncio.to_thread(self._request, "cancel", {"request_id": turn_id})

    async def stop(self) -> None:
        self._started = False
        await self._rotate_memory_session()
        self._memory = None
        self._history.clear()
        self._registered_tools.clear()
        if self._owns_attachment_store:
            self._attachment_store.unbind_runtime(self)
            self._owns_attachment_store = False
        if self._callback is not None:
            await asyncio.to_thread(self._callback.stop)
        if self._effect is not None:
            await asyncio.to_thread(self._effect.stop)


def _validate_context_documents(documents: list[dict[str, str]], inline_length: int) -> None:
    if len(documents) > MAX_CONTEXT_DOCUMENTS:
        raise ValueError("Prolog-RLM context document count exceeds limit")
    total = inline_length + sum(len(document["content"]) for document in documents)
    if total > TOTAL_CONTEXT_LIMIT_CHARS:
        raise ValueError("Prolog-RLM combined context exceeds size limit")
    for document in documents:
        if len(document["content"]) > MAX_DOCUMENT_CONTENT_CHARS:
            raise ValueError("Prolog-RLM context document exceeds size limit")


def _reduced_schema(schema: dict, definitions: dict) -> dict:
    if "$ref" in schema:
        name = schema["$ref"].removeprefix("#/$defs/")
        if name not in definitions:
            raise ValueError("Prolog-RLM tool schema has an unknown reference")
        return _reduced_schema(definitions[name], definitions)
    kind = schema.get("type")
    if kind not in {"object", "array", "string", "integer", "number", "boolean"}:
        raise ValueError("Prolog-RLM tool schema uses an unsupported type")
    result = {"type": kind}
    for field in ("minLength", "maxLength", "minItems", "maxItems", "minimum", "maximum", "enum"):
        if field in schema:
            result[field] = schema[field]
    if kind == "object":
        result["properties"] = {
            name: _reduced_schema(value, definitions)
            for name, value in schema.get("properties", {}).items()
        }
        result["required"] = schema.get("required", [])
    if kind == "array":
        result["items"] = _reduced_schema(schema["items"], definitions)
    return result


def _validated_provider(provider: Optional[dict]) -> Optional[dict]:
    if provider is None:
        return None
    if not isinstance(provider, dict) or provider.get("kind") not in {"openrouter", "openai_compatible"}:
        raise ValueError("Prolog-RLM provider kind is invalid")
    kind = provider["kind"]
    allowed = {"kind", "model"} if kind == "openrouter" else {
        "kind", "endpoint", "model", "credential_env", "no_credential",
    }
    if set(provider) - allowed:
        raise ValueError("Prolog-RLM provider contains unsupported fields")
    for field in ("model", "endpoint"):
        if field in provider and (not isinstance(provider[field], str) or not provider[field] or len(provider[field]) > 512):
            raise ValueError(f"Prolog-RLM provider {field} is invalid")
    if kind == "openai_compatible":
        if "endpoint" not in provider or "model" not in provider:
            raise ValueError("Prolog-RLM provider requires endpoint and model")
        credential_env = provider.get("credential_env")
        if credential_env is not None and (not isinstance(credential_env, str)
                                           or not re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]{0,127}", credential_env)):
            raise ValueError("Prolog-RLM provider credential_env is invalid")
        if "no_credential" in provider and provider["no_credential"] is not True:
            raise ValueError("Prolog-RLM provider no_credential must be true")
        if provider.get("no_credential") is True and credential_env is not None:
            raise ValueError("Prolog-RLM provider cannot combine credential settings")
        if provider.get("no_credential") is True:
            parsed = urlsplit(provider["endpoint"])
            if parsed.scheme != "http" or parsed.hostname != "127.0.0.1":
                raise ValueError("Prolog-RLM provider without credentials must use local loopback")
    return dict(provider)
