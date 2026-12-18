"""LangGraph-based conversation flow."""

from __future__ import annotations

import asyncio
import hashlib
import logging
import uuid
from typing import Annotated, Any, Dict, List, Literal, Optional, TypedDict

from langchain_core.tools import ToolException
from langchain_core.messages import AIMessage, BaseMessage, SystemMessage, ToolMessage
from langchain_core.runnables import RunnableConfig
from langgraph.checkpoint.memory import InMemorySaver
from langgraph.graph import StateGraph, END
from langgraph.prebuilt import ToolNode
from langgraph.types import Command, interrupt

from zara.runtime import bridge as runtime_bridge
from zara.runtime import events
from zara import debug_trace
from zara import provider_retry
from zara.error_text import bounded_error_text as _bounded_error_text
from zara.error_text import reason_text_for
from zara.error_text import redact_secrets as _redact_secrets
from zara.provider_retry import (
    PROVIDER_RETRY_BUDGET_PER_TURN,
    PROVIDER_STALL_TIMEOUT_SECONDS,
    ProviderStallError,
    retry_provider_call,
)

from .approval import (
    ApprovalRequest,
    MAX_TOOL_RUN_ID_LENGTH,
    ToolApprovalController,
    approval_inputs_preview,
    valid_tool_name,
)
from .tools.file_tools import FILE_WRITE_TOOL_NAMES
from . import stream_events
from .sentence_chunker import SentenceChunker

logger = logging.getLogger(__name__)


def _content_text(content: Any) -> str:
    """Extract user-facing text from a message content payload.

    Provider content-block lists (Anthropic) may carry hidden reasoning or
    tool protocol blocks; only text blocks are surfaced.
    """
    if isinstance(content, str):
        return content
    if isinstance(content, list):
        parts = []
        for block in content:
            if isinstance(block, str):
                # LangChain merges list+str chunk content into a mixed
                # list whose text lands as a bare string block.
                parts.append(block)
            elif isinstance(block, dict) and block.get("type") == "text":
                text = block.get("text")
                if isinstance(text, str):
                    parts.append(text)
        return "".join(parts)
    return ""


def _reasoning_text(chunk: Any) -> str:
    """Extract provider-hidden reasoning from one stream chunk.

    Two provider shapes are captured (issue #471): Anthropic thinking
    content blocks and DeepSeek-style ``reasoning_content`` stream kwargs.
    Both arrive as per-chunk deltas, like text.
    """
    parts: List[str] = []
    kwargs = getattr(chunk, "additional_kwargs", None)
    if isinstance(kwargs, dict):
        reasoning = kwargs.get("reasoning_content")
        if isinstance(reasoning, str) and reasoning:
            parts.append(reasoning)
    content = getattr(chunk, "content", "")
    if isinstance(content, list):
        for block in content:
            if not isinstance(block, dict):
                continue
            block_type = block.get("type")
            if block_type == "thinking":
                text = block.get("thinking")
            elif block_type == "reasoning":
                text = block.get("reasoning")
            else:
                continue
            if isinstance(text, str) and text:
                parts.append(text)
    return "".join(parts)


# ----------------------------------------------------------------------
# LangGraph message reducer (critical)

try:
    # LangGraph >= 0.2 style
    from langgraph.graph.message import add_messages  # type: ignore
except Exception:  # pragma: no cover
    try:
        # Some versions export it here
        from langgraph.graph import add_messages  # type: ignore
    except Exception as e:  # pragma: no cover
        raise ImportError(
            "Could not import langgraph add_messages reducer. "
            "Your langgraph version is missing message reducers."
        ) from e


class AgentState(TypedDict, total=False):
    """Runtime state passed through the LangGraph workflow."""

    # Conversation context
    messages: Annotated[List[BaseMessage], add_messages]
    turn_id: str
    conversation_id: Optional[str]

    # Metadata / loop control
    step_count: int
    max_steps: int
    # Cumulative transient-provider retries consumed by this turn (#590).
    provider_retries: int
    # Pinned per-conversation goal (#650): drives the post-tool continuation
    # prompt that keeps multi-step work moving instead of stopping early.
    goal: str

    # Optional extras (kept for compatibility with existing callers)
    user_input: str
    response: Optional[str]
    tool_calls: List[Dict[str, Any]]
    tool_results: List[Dict[str, Any]]
    tool_decisions: Dict[str, Dict[str, str]]


# ----------------------------------------------------------------------
# Helpers

def _tool_call_id(tool_call: Any) -> Optional[str]:
    """
    Tool call ids vary by provider / langchain version:
    - dict: {"id": "..."}
    - object: .id
    """
    if tool_call is None:
        return None
    if isinstance(tool_call, dict):
        return tool_call.get("id")
    return getattr(tool_call, "id", None)


def _tool_call_name(tool_call: Any) -> Optional[str]:
    if tool_call is None:
        return None
    if isinstance(tool_call, dict):
        return tool_call.get("name")
    return getattr(tool_call, "name", None)


def _tool_call_metadata_error(
    tool_name: Any,
    tool_run_id: Any,
    seen_ids: set,
) -> Optional[str]:
    """Return the per-call rejection reason for malformed metadata, else None."""
    if not valid_tool_name(tool_name):
        return "Tool call metadata is invalid."
    if not tool_run_id or len(tool_run_id) > MAX_TOOL_RUN_ID_LENGTH:
        return "Tool call metadata is invalid."
    if tool_run_id in seen_ids:
        return f"Duplicate tool call id {tool_run_id}."
    return None


def validate_and_clean_messages(messages: List[BaseMessage]) -> List[BaseMessage]:
    """Preserve valid contiguous tool-result groups and drop invalid results."""
    cleaned: List[BaseMessage] = []
    index = 0
    while index < len(messages):
        message = messages[index]
        if isinstance(message, ToolMessage):
            logger.warning(
                "[ValidateMessages] Dropping orphan ToolMessage at index %d with id=%s",
                index,
                getattr(message, "tool_call_id", None),
            )
            index += 1
            continue

        cleaned.append(message)
        index += 1
        if not isinstance(message, AIMessage) or not getattr(message, "tool_calls", None):
            continue

        call_ids = [
            tool_id
            for tool_id in (_tool_call_id(call) for call in message.tool_calls)
            if tool_id is not None
        ]
        results: Dict[str, ToolMessage] = {}
        while index < len(messages) and isinstance(messages[index], ToolMessage):
            result = messages[index]
            tool_id = getattr(result, "tool_call_id", None)
            if not tool_id or tool_id not in call_ids:
                logger.warning(
                    "[ValidateMessages] Dropping unknown ToolMessage at index %d "
                    "with id=%s; expected=%s",
                    index,
                    tool_id,
                    call_ids,
                )
            elif tool_id in results:
                logger.warning(
                    "[ValidateMessages] Dropping duplicate ToolMessage at index %d "
                    "with id=%s",
                    index,
                    tool_id,
                )
            else:
                results[tool_id] = result
            index += 1

        cleaned.extend(results[tool_id] for tool_id in call_ids if tool_id in results)

    return cleaned


# ----------------------------------------------------------------------
# Nodes

def _tool_call_fragment_field(fragment: Any, field: str) -> Any:
    if isinstance(fragment, dict):
        return fragment.get(field)
    return getattr(fragment, field, None)


def _fragment_key(fragment: Any) -> Any:
    key = _tool_call_fragment_field(fragment, "index")
    if key is not None:
        return key
    return _tool_call_fragment_field(fragment, "id")


def _streamed_response(
    llm_with_tools,
    msgs: List[BaseMessage],
    publish,
    *,
    trace: Any,
    request_index: int,
    provider_label: str,
    turn_id: Optional[str],
    conversation_id: Optional[str],
    stall_timeout: Optional[float] = None,
):
    """Consume ``astream`` chunks, publish typed events, return the exact aggregate.

    The provider stream is pumped by a dedicated task so the consumer can
    enforce the chunker's max-wait budget with a queue wait timeout; a timed
    out ``wait_for`` around a generator's ``__anext__`` would cancel and kill
    the stream instead.

    A stall watchdog bounds total provider silence (#656): the window resets
    on every received chunk, so a turn that keeps producing is never killed,
    while a hung stream ends in a typed ``ProviderStallError`` that the
    transient-retry seam can safely retry once before failing loudly.
    """
    stream = llm_with_tools.astream(msgs)
    queue: asyncio.Queue = asyncio.Queue()
    sentinel = object()
    chunker = SentenceChunker()
    aggregated: Any = None
    seen_fragments: set = set()
    first_token_recorded = False
    first_sentence_recorded = False
    thought_open = False
    stall_budget = (
        PROVIDER_STALL_TIMEOUT_SECONDS
        if stall_timeout is None
        else max(0.001, float(stall_timeout))
    )
    loop = asyncio.get_running_loop()
    stall_deadline = loop.time() + stall_budget

    async def pump() -> None:
        try:
            async for piece in stream:
                await queue.put(piece)
        except BaseException as error:
            queue.put_nowait(error)
        finally:
            queue.put_nowait(sentinel)

    async def record_first_sentence() -> None:
        nonlocal first_sentence_recorded
        if trace is not None and not first_sentence_recorded:
            trace.record(
                "llm_first_sentence",
                provider=provider_label,
                request_index=request_index,
            )
            first_sentence_recorded = True

    def publish_delta(text: str) -> None:
        publish(stream_events.TextDelta(text=text))

    def publish_thought(text: str) -> None:
        nonlocal thought_open
        thought_open = True
        publish(stream_events.ThoughtDelta(text=text))

    def close_thought() -> None:
        nonlocal thought_open
        if thought_open:
            thought_open = False
            publish(stream_events.ThoughtCompleted())

    async def consume():
        nonlocal aggregated, first_token_recorded, stall_deadline
        while True:
            budget = chunker.wait_budget()
            remaining = stall_deadline - loop.time()
            if remaining <= 0:
                raise ProviderStallError(
                    f"provider stream stalled: no chunks for {stall_budget:.0f}s",
                    stall_seconds=stall_budget,
                )
            if budget is None or budget > remaining:
                budget = remaining
            try:
                item = await asyncio.wait_for(queue.get(), timeout=budget)
            except TimeoutError:
                for piece in chunker.take_due():
                    publish(stream_events.SentenceReady(text=piece, is_final=False))
                    await record_first_sentence()
                continue
            if item is sentinel:
                break
            if isinstance(item, BaseException):
                raise item

            stall_deadline = loop.time() + stall_budget
            aggregated = item if aggregated is None else aggregated + item

            reasoning = _reasoning_text(item)
            if reasoning:
                publish_thought(reasoning)

            for fragment in getattr(item, "tool_call_chunks", None) or []:
                key = _fragment_key(fragment)
                if key not in seen_fragments:
                    seen_fragments.add(key)
                    close_thought()
                    publish(
                        stream_events.ToolCallStarted(
                            name=_tool_call_fragment_field(fragment, "name") or "",
                            id=_tool_call_fragment_field(fragment, "id") or "",
                        )
                    )

            if getattr(item, "tool_call_chunks", None):
                continue

            text = _content_text(getattr(item, "content", ""))
            if not text:
                continue
            close_thought()
            if trace is not None and not first_token_recorded:
                trace.record(
                    "llm_first_token",
                    provider=provider_label,
                    request_index=request_index,
                    buffered_proxy=False,
                )
                first_token_recorded = True
            publish_delta(text)
            for sentence in chunker.feed(text):
                publish(stream_events.SentenceReady(text=sentence, is_final=False))
                await record_first_sentence()
        return aggregated

    async def run() -> AIMessage:
        nonlocal aggregated
        pump_task = asyncio.ensure_future(pump())
        try:
            aggregated = await consume()
        finally:
            if not pump_task.done():
                pump_task.cancel()
            try:
                await pump_task
            except BaseException:
                pass
            await stream.aclose()

        close_thought()

        final_sentences = chunker.flush()
        for index, sentence in enumerate(final_sentences):
            publish(
                stream_events.SentenceReady(
                    text=sentence,
                    is_final=index == len(final_sentences) - 1,
                )
            )
            await record_first_sentence()

        if trace is not None:
            trace.record(
                "llm_final_token",
                provider=provider_label,
                request_index=request_index,
            )
            trace.flush()

        full_text = _content_text(aggregated.content) if aggregated is not None else ""
        leg_has_tool_calls = bool(getattr(aggregated, "tool_calls", None))
        if not leg_has_tool_calls:
            # A leg that ends in tool calls is not a turn terminal: publishing
            # a completion here makes surfaces treat the turn as finished and
            # clear the active turn before the tools run.
            publish(stream_events.Completed(full_text=full_text))
        if aggregated is None:
            return AIMessage(content="")
        return AIMessage(
            content=aggregated.content,
            additional_kwargs=aggregated.additional_kwargs,
            tool_calls=aggregated.tool_calls,
            id=aggregated.id,
            response_metadata=aggregated.response_metadata,
        )

    return run()


def create_agent_node(
    llm_client,
    tool_registry,
    stream_publisher=None,
    latency_trace=None,
    stall_timeout=None,
):
    tools = tool_registry.to_langchain_tools()
    llm_with_tools = llm_client.bind_tools(tools) if tools else llm_client
    can_stream = callable(getattr(llm_with_tools, "astream", None))

    async def agent_node(state: Dict[str, Any], config: Any = None) -> Dict[str, Any]:
        import time

        turn_id = state.get("turn_id")
        conversation_id = state.get("conversation_id")
        msgs = state.get("messages", [])
        from .context import (
            ContextBudgetError,
            StaleContextTurn,
            check_provider_context,
            trim_provider_context,
        )
        try:
            assert isinstance(msgs, list), "state['messages'] must be a list"
            try:
                check_provider_context(msgs)
            except ContextBudgetError:
                # Tool legs append provider-visible messages after the turn was
                # built to fit, so a follow-up leg can exceed the budget through
                # no user fault. Trim this leg's view instead of killing the
                # turn; give up loudly when nothing can fit.
                trimmed = trim_provider_context(msgs)
                if trimmed is None:
                    raise
                logger.warning(
                    "[AgentNode] provider context exceeded budget mid-turn; "
                    "trimmed %d to %d messages for this leg",
                    len(msgs),
                    len(trimmed),
                )
                msgs = trimmed
                check_provider_context(msgs)
        except asyncio.CancelledError:
            raise
        except StaleContextTurn:
            raise
        except Exception as error:
            _signal_turn_entry_failure(error, turn_id, conversation_id, stream_publisher)
            raise
        runtime_bridge.model_started(
            label="llm",
            turn_id=turn_id,
            conversation_id=conversation_id,
        )

        msgs = _with_goal_continuation(msgs, state)

        # NOTE: history is cleaned in AgentManager; we keep logging here light.
        logger.info("[AgentNode] Calling LLM with %d messages", len(msgs))
        logger.info(
            "[AgentNode] Message types=%s",
            [type(m).__name__ for m in msgs[-6:]],
        )
        logger.info(
            "[AgentNode] Last message preview=%r",
            getattr(msgs[-1], "content", None),
        )

        configurable = (config or {}).get("configurable") or {}
        trace = (
            latency_trace
            if latency_trace is not None
            else configurable.get("latency_trace") or state.get("latency_trace")
        )
        request_index = int(state.get("step_count", 0))
        provider_label = type(llm_client).__name__
        trace_id = str(getattr(trace, "trace_id", "") or "")
        if trace is not None:
            trace.record(
                "llm_request",
                provider=provider_label,
                request_index=request_index,
            )
        debug_trace.emit_isolated(
            "llm_request",
            trace_id=trace_id,
            turn_id=str(turn_id or ""),
            provider=provider_label,
            request_index=request_index,
        )
        start_time = time.monotonic()
        streaming = stream_publisher is not None and can_stream
        published = {"any": False}
        retries_consumed = 0

        def guarded_publish(event):
            published["any"] = True
            return stream_publisher(event)

        def note_retry(retry_index: int, delay_ms: float, error_kind: str) -> None:
            nonlocal retries_consumed
            retries_consumed += 1
            if trace is not None:
                trace.record(
                    "llm_retry",
                    provider=provider_label,
                    request_index=request_index,
                    retry_index=retry_index,
                    delay_ms=delay_ms,
                    error_kind=error_kind,
                )
            debug_trace.emit_isolated(
                "llm_retry",
                trace_id=trace_id,
                turn_id=str(turn_id or ""),
                provider=provider_label,
                request_index=request_index,
                retry_index=retry_index,
                delay_ms=delay_ms,
                error_kind=error_kind,
            )
            logger.warning(
                "[AgentNode] transient provider error; retry %d in %.0f ms (%s)",
                retry_index,
                delay_ms,
                error_kind,
            )

        async def provider_attempt():
            published["any"] = False
            if streaming:
                return await _streamed_response(
                    llm_with_tools,
                    msgs,
                    guarded_publish,
                    trace=trace,
                    request_index=request_index,
                    provider_label=provider_label,
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    stall_timeout=stall_timeout,
                )
            response = await llm_with_tools.ainvoke(msgs)
            if stream_publisher is not None:
                # Buffered legs surface reasoning through the same stream
                # vocabulary as streaming legs so the runtime lifecycle and
                # the wire thought path stay single (#643).
                buffered_reasoning = _reasoning_text(response)
                if buffered_reasoning:
                    guarded_publish(stream_events.ThoughtDelta(text=buffered_reasoning))
                    guarded_publish(stream_events.ThoughtCompleted())
                guarded_publish(
                    stream_events.Completed(full_text=_content_text(response.content))
                )
            return response

        try:
            response = await retry_provider_call(
                provider_attempt,
                max_retries=max(
                    0,
                    PROVIDER_RETRY_BUDGET_PER_TURN
                    - int(state.get("provider_retries", 0)),
                ),
                sleep=provider_retry.sleep,
                should_retry=lambda: not published["any"],
                on_retry=note_retry,
            )
        except asyncio.CancelledError:
            if stream_publisher is not None:
                stream_publisher(stream_events.Cancelled())
            raise
        except Exception as error:
            if stream_publisher is not None:
                stream_publisher(
                    stream_events.Failed(error_type=type(error).__name__)
                )
            runtime_bridge.model_failed(
                reason=reason_text_for(error),
                label="llm",
                turn_id=turn_id,
                conversation_id=conversation_id,
            )
            debug_trace.emit_isolated(
                "llm_failed",
                trace_id=trace_id,
                turn_id=str(turn_id or ""),
                provider=provider_label,
                request_index=request_index,
                error_kind=type(error).__name__,
            )
            raise
        elapsed = time.monotonic() - start_time
        if debug_trace.enabled():
            debug_trace.emit_isolated(
                "llm_response",
                trace_id=trace_id,
                turn_id=str(turn_id or ""),
                provider=provider_label,
                request_index=request_index,
                duration_ms=elapsed * 1000.0,
                output_chars=len(_content_text(response.content)),
            )

        if trace is not None and not streaming:
            # ainvoke() buffers a complete AIMessage. Record the observable
            # completion boundary as an explicit buffered first-token proxy.
            trace.record(
                "llm_first_token",
                provider=type(llm_client).__name__,
                request_index=request_index,
                buffered_proxy=True,
            )
            trace.record(
                "llm_final_token",
                provider=type(llm_client).__name__,
                request_index=request_index,
            )
            trace.flush()

        logger.info("[AgentNode] LLM response time: %.2f seconds", elapsed)
        logger.info("[AgentNode] LLM response type=%s", type(response).__name__)
        if getattr(response, "tool_calls", None):
            ids = [_tool_call_id(tc) for tc in response.tool_calls]  # type: ignore[attr-defined]
            logger.info("[AgentNode] tool_calls=%s", [i for i in ids if i])

        # With add_messages reducer, this APPENDS.
        step_count = int(state.get("step_count", 0)) + 1
        runtime_bridge.model_completed(
            success=True,
            label="llm",
            text=_content_text(response.content),
            turn_id=turn_id,
            conversation_id=conversation_id,
        )
        return {
            "messages": [response],
            "step_count": step_count,
            "provider_retries": int(state.get("provider_retries", 0))
            + retries_consumed,
        }

    return agent_node


def create_approval_node(tool_registry):
    def approval_node(state: Dict[str, Any]) -> Dict[str, Any]:
        messages = state.get("messages", [])
        if not messages or not isinstance(messages[-1], AIMessage):
            raise ValueError("approval gate requires a pending assistant tool call")

        tool_calls = messages[-1].tool_calls
        conversation_id = state.get("conversation_id")
        decisions: Dict[str, Dict[str, str]] = {}
        seen_ids: set = set()
        for tool_call in tool_calls:
            tool_name = _tool_call_name(tool_call)
            tool_run_id = _tool_call_id(tool_call)
            if _tool_call_metadata_error(tool_name, tool_run_id, seen_ids) is not None:
                logger.warning(
                    "[ApprovalNode] invalid tool call metadata name=%r id=%r",
                    tool_name,
                    tool_run_id,
                )
                if tool_run_id:
                    seen_ids.add(tool_run_id)
                continue
            seen_ids.add(tool_run_id)
            preview_call, _ = _strip_background_option(tool_call)
            if not tool_name or not tool_registry.requires_approval(
                tool_name,
                conversation_id=conversation_id,
                args=preview_call.get("args"),
            ):
                continue
            resolution = interrupt(
                {
                    "tool_run_id": tool_run_id,
                    "tool_name": tool_name,
                    "inputs": approval_inputs_preview(preview_call.get("args")),
                }
            )
            if not isinstance(resolution, dict):
                raise ValueError("tool approval decision is invalid")
            decision = resolution.get("decision")
            if decision not in {"approve", "reject"}:
                raise ValueError("tool approval decision is invalid")
            decisions[str(tool_run_id)] = {
                "decision": decision,
            }
        return {"tool_decisions": decisions}

    return approval_node


MODEL_HISTORY_TOOL_RESULT_CHARS = 16000


def _bounded_tool_result_text(text: str) -> str:
    limit = MODEL_HISTORY_TOOL_RESULT_CHARS
    if len(text) > limit:
        return text[: limit - 3] + "..."
    return text


def _signal_turn_entry_failure(
    error: Exception,
    turn_id: Optional[str],
    conversation_id: Optional[str],
    stream_publisher,
) -> None:
    reason = _bounded_error_text(f"{type(error).__name__}: {error}")
    logger.error(
        "[AgentNode] turn entry failed turn_id=%s: %s",
        turn_id,
        reason,
    )
    if stream_publisher is not None:
        stream_publisher(stream_events.Failed(error_type=type(error).__name__))
    runtime_bridge.turn_failed(
        reason=reason,
        label="agent",
        turn_id=turn_id,
        conversation_id=conversation_id,
    )


def _tool_error_summary(error: BaseException) -> str:
    message = " ".join(str(error).split())
    if not message:
        return type(error).__name__
    return _redact_secrets(f"{type(error).__name__}: {message}")


def _tool_diff_source(tool: Any) -> Any:
    metadata = getattr(tool, "metadata", None) or {}
    return metadata.get("zara_diff_source")


def _consumed_tool_diff(tool_name: Any, binding: Any) -> str:
    if tool_name not in FILE_WRITE_TOOL_NAMES:
        return ""
    source = _tool_diff_source(binding)
    pop = getattr(source, "pop_last_diff", None)
    if not callable(pop):
        return ""
    return pop()


def _tool_failure_detail(tool_name: str, detail: Any) -> str:
    if not detail:
        return f"Tool {tool_name} failed"
    return _bounded_error_text(f"Tool {tool_name} failed: {detail}")


BACKGROUND_OPTION_KEY = "zara_background"

BACKGROUND_PLACEHOLDER_TEMPLATE = (
    "[backgrounded] {tool_name} continues as background run {run_id}; "
    "its result will be inserted into the conversation when it finishes."
)


def _strip_background_option(tool_call):
    """Remove the reserved backgrounding option from one tool call's args.

    The option is a tool-level request, never a provider schema field, so it
    is consumed at the executor boundary and the tool never sees it.
    """
    if not isinstance(tool_call, dict):
        return tool_call, False
    args = tool_call.get("args")
    if not isinstance(args, dict):
        return tool_call, False
    if BACKGROUND_OPTION_KEY not in args:
        return tool_call, False
    wants_background = bool(args.get(BACKGROUND_OPTION_KEY))
    cleaned = {key: value for key, value in args.items() if key != BACKGROUND_OPTION_KEY}
    return {**tool_call, "args": cleaned}, wants_background


def create_tools_node(
    tool_registry,
    publisher=None,
    stream_publisher=None,
    background_runs=None,
    notices=None,
    active_turn_id=None,
):
    tools = tool_registry.to_langchain_tools()
    tool_node = ToolNode(tools)
    bindings = {tool.name: tool for tool in tools}
    publish = publisher or runtime_bridge.publish

    def publish_tool_result(tool_name: str, tool_run_id: str) -> None:
        if stream_publisher is not None:
            stream_publisher(
                stream_events.ToolResult(name=tool_name, id=tool_run_id)
            )

    async def gated_tools_node(
        state: Dict[str, Any],
        config: RunnableConfig,
    ) -> Dict[str, Any]:
        messages = state.get("messages", [])
        if not messages or not isinstance(messages[-1], AIMessage):
            raise ValueError("tool executor requires a pending assistant tool call")

        decisions = state.get("tool_decisions", {})
        results: List[ToolMessage] = []
        turn_id = state.get("turn_id")
        conversation_id = state.get("conversation_id")
        assistant_message = messages[-1]
        removed_calls = False
        kept_calls: List[Any] = []
        seen_ids: set = set()

        def fail_tool(tool_name, tool_run_id, detail: str, *, keyed: bool = True) -> None:
            publish(
                events.ToolFailed(
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    label=tool_name,
                    tool_run_id=tool_run_id,
                    tool_name=tool_name,
                    reason=detail,
                )
            )
            if not keyed or not tool_run_id:
                return
            results.append(
                ToolMessage(
                    content=_bounded_tool_result_text(detail),
                    name=tool_name,
                    tool_call_id=tool_run_id,
                    status="error",
                )
            )
            publish_tool_result(tool_name or "", tool_run_id)

        def start_background_tool_run(
            tool_name, tool_run_id, cleaned_call, *, turn_id, conversation_id,
        ):
            """Detach one approved, non-approval call onto the background seam.

            The model receives an immediate bounded placeholder tool result so
            the turn keeps moving; the live run settles later through
            ``background_runs`` and its bounded result is delivered into the
            conversation (including after this turn already ended). Returns
            the placeholder ToolMessage, or None to fall back to inline
            execution when the seam is unavailable or saturated.
            """
            single_call = AIMessage(content="", tool_calls=[cleaned_call])
            publish(
                events.ToolStarted(
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    label=tool_name,
                    tool_run_id=tool_run_id,
                    tool_name=tool_name,
                )
            )

            async def background_work() -> str:
                output = await tool_node.ainvoke(
                    {"messages": [single_call]},
                    config,
                )
                tool_messages = output.get("messages", [])
                if len(tool_messages) == 1 and isinstance(tool_messages[0], ToolMessage):
                    result = tool_messages[0]
                    text = (
                        result.content
                        if isinstance(result.content, str)
                        else str(result.content)
                    )
                    if getattr(result, "status", "success") == "error":
                        raise ToolException(text or f"Tool {tool_name} failed")
                    return text
                raise ToolException(f"Tool {tool_name} returned an invalid result.")

            def deliver_outcome(outcome) -> None:
                if notices is None:
                    return
                marker = " (turn already ended)" if outcome.stale_turn else ""
                body = (
                    outcome.result_text
                    if outcome.status == "completed"
                    else f"failed: {outcome.reason}"
                )
                notices(
                    f"[background run {outcome.run_id}] {tool_name} "
                    f"finished{marker}: {body}"
                )

            run_id = uuid.uuid4().hex[:12]
            try:
                background_runs.start(
                    run_id=run_id,
                    tool_name=tool_name,
                    tool_run_id=tool_run_id,
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    work=background_work,
                    on_complete=deliver_outcome,
                    active_turn_id=active_turn_id,
                )
            except Exception as error:
                logger.warning(
                    "[ToolsNode] backgrounding declined for %s (%s); running inline",
                    tool_name,
                    type(error).__name__,
                )
                return None
            return ToolMessage(
                content=_bounded_tool_result_text(
                    BACKGROUND_PLACEHOLDER_TEMPLATE.format(
                        tool_name=tool_name, run_id=run_id
                    )
                ),
                name=tool_name,
                tool_call_id=tool_run_id,
            )

        for tool_call in assistant_message.tool_calls:
            tool_name = _tool_call_name(tool_call)
            tool_run_id = _tool_call_id(tool_call)
            metadata_error = _tool_call_metadata_error(tool_name, tool_run_id, seen_ids)
            if metadata_error is not None:
                logger.warning(
                    "[ToolsNode] invalid tool call metadata name=%r id=%r",
                    tool_name,
                    tool_run_id,
                )
                if not tool_run_id or tool_run_id in seen_ids:
                    removed_calls = True
                    fail_tool(tool_name, tool_run_id, metadata_error, keyed=False)
                else:
                    kept_calls.append(tool_call)
                    seen_ids.add(tool_run_id)
                    fail_tool(tool_name, tool_run_id, metadata_error)
                continue
            seen_ids.add(tool_run_id)
            kept_calls.append(tool_call)

            if tool_registry.requires_approval(
                tool_name,
                conversation_id=conversation_id,
                args=tool_call.get("args"),
            ):
                decision = decisions.get(tool_run_id, {}).get("decision")
                if decision != "approve":
                    results.append(
                        ToolMessage(
                            content=f"Tool {tool_name} was not approved.",
                            name=tool_name,
                            tool_call_id=tool_run_id,
                            status="error",
                        )
                    )
                    publish_tool_result(tool_name, tool_run_id)
                    continue
            else:
                publish(
                    events.ToolQueued(
                        turn_id=turn_id,
                        conversation_id=conversation_id,
                        label=tool_name,
                        tool_run_id=tool_run_id,
                        tool_name=tool_name,
                    )
                )

            if tool_registry.get_tool(tool_name) is not bindings.get(tool_name):
                fail_tool(tool_name, tool_run_id, f"Tool {tool_name} is no longer available.")
                continue

            cleaned_call, wants_background = _strip_background_option(tool_call)
            if (
                wants_background
                and background_runs is not None
                and not tool_registry.requires_approval(
                    tool_name,
                    conversation_id=conversation_id,
                    args=cleaned_call.get("args"),
                )
            ):
                placeholder = start_background_tool_run(
                    tool_name,
                    tool_run_id,
                    cleaned_call,
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                )
                if placeholder is not None:
                    results.append(placeholder)
                    publish_tool_result(tool_name, tool_run_id)
                    continue

            publish(
                events.ToolStarted(
                    turn_id=turn_id,
                    conversation_id=conversation_id,
                    label=tool_name,
                    tool_run_id=tool_run_id,
                    tool_name=tool_name,
                    inputs=approval_inputs_preview(
                        tool_call.get("args"),
                        limit=events.MAX_TOOL_INPUTS_CHARS,
                        max_bytes=None,
                    ),
                )
            )
            single_call = AIMessage(content="", tool_calls=[cleaned_call])
            try:
                output = await tool_node.ainvoke(
                    {"messages": [single_call]},
                    config,
                )
            except asyncio.CancelledError:
                publish(
                    events.ToolCancelled(
                        turn_id=turn_id,
                        conversation_id=conversation_id,
                        label=tool_name,
                        tool_run_id=tool_run_id,
                        tool_name=tool_name,
                        reason="turn cancelled",
                    )
                )
                raise
            except ToolException as error:
                output = {
                    "messages": [
                        ToolMessage(
                            content=str(error),
                            name=tool_name,
                            tool_call_id=tool_run_id,
                            status="error",
                        )
                    ]
                }
            except Exception as error:
                detail = _tool_failure_detail(tool_name, _tool_error_summary(error))
                logger.warning("[ToolsNode] %s", detail)
                fail_tool(tool_name, tool_run_id, detail)
                continue

            tool_messages = output.get("messages", [])
            if len(tool_messages) != 1 or not isinstance(tool_messages[0], ToolMessage):
                detail = f"Tool {tool_name} returned an invalid result."
                logger.warning("[ToolsNode] %s", detail)
                fail_tool(tool_name, tool_run_id, detail)
                continue
            result = tool_messages[0]
            if isinstance(result.content, str):
                total_chars = len(result.content)
                result.content = _bounded_tool_result_text(result.content)
                if len(result.content) < total_chars:
                    message_kwargs = dict(result.additional_kwargs or {})
                    message_kwargs["zara_truncated"] = {
                        "shown": len(result.content),
                        "total": total_chars,
                    }
                    result.additional_kwargs = message_kwargs
            results.append(result)
            publish_tool_result(tool_name, tool_run_id)
            if getattr(result, "status", "success") == "error":
                publish(
                    events.ToolFailed(
                        turn_id=turn_id,
                        conversation_id=conversation_id,
                        label=tool_name,
                        tool_run_id=tool_run_id,
                        tool_name=tool_name,
                        reason=_tool_failure_detail(
                            tool_name, _content_text(result.content)
                        ),
                    )
                )
            else:
                publish(
                    events.ToolCompleted(
                        turn_id=turn_id,
                        conversation_id=conversation_id,
                        label=tool_name,
                        tool_run_id=tool_run_id,
                        tool_name=tool_name,
                        success=True,
                        diff=_consumed_tool_diff(tool_name, bindings.get(tool_name)),
                    )
                )
        if removed_calls and getattr(assistant_message, "id", None):
            results.insert(
                0,
                AIMessage(
                    content=assistant_message.content,
                    additional_kwargs=assistant_message.additional_kwargs,
                    tool_calls=kept_calls,
                    id=assistant_message.id,
                    response_metadata=getattr(
                        assistant_message, "response_metadata", None
                    ),
                ),
            )
        return {"messages": results, "tool_decisions": {}}

    return gated_tools_node


def _with_goal_continuation(msgs: List[BaseMessage], state: Dict[str, Any]) -> List[BaseMessage]:
    """Inject a view-only goal continuation prompt on post-tool legs (#650).

    The diagnosed early-stop cause: the tools→agent transition re-invoked the
    model with bare tool results and no objective, so the model commonly
    answered briefly instead of resuming multi-step work toward the goal.
    When a conversation goal is active and this leg follows tool results, the
    continuation rides the LEADING system message (providers such as
    langchain-anthropic reject any SystemMessage at index > 0). It is never
    returned from the node, so it never enters conversation history; the
    =zara_goal_continuation= marker keeps the carrier identifiable.
    """

    goal = str(state.get("goal") or "").strip()
    if not goal:
        return msgs
    if not msgs or not isinstance(msgs[-1], ToolMessage):
        return msgs
    from .prompting import goal_continuation_text

    continuation = goal_continuation_text(goal)
    if not continuation:
        return msgs

    leading = msgs[0]
    if isinstance(leading, SystemMessage) and isinstance(leading.content, str):
        base = leading.content.strip()
        merged_content = f"{base}\n\n{continuation}" if base else continuation
        merged = SystemMessage(
            content=merged_content,
            id=getattr(leading, "id", None) or "zara-goal-continuation",
            additional_kwargs={
                **dict(getattr(leading, "additional_kwargs", None) or {}),
                "zara_goal_continuation": True,
            },
        )
        return [merged, *msgs[1:]]
    # Defensive: no str-content leading system message — prepend a fresh one
    # at index 0. Never append a system message at index > 0.
    return [
        SystemMessage(
            content=continuation,
            id="zara-goal-continuation",
            additional_kwargs={"zara_goal_continuation": True},
        ),
        *msgs,
    ]


def should_continue(state: Dict[str, Any]) -> Literal["approval", "end"]:
    msgs = state.get("messages", [])
    assert isinstance(msgs, list) and msgs, "state['messages'] must be a non-empty list"
    last = msgs[-1]

    step_count = int(state.get("step_count", 0))
    max_steps = int(state.get("max_steps", 10))

    # Hard stop to avoid infinite tool loops
    if step_count >= max_steps:
        logger.warning("[Routing] max_steps reached (%d >= %d); ending turn", step_count, max_steps)
        return "end"

    if isinstance(last, AIMessage) and getattr(last, "tool_calls", None):
        return "approval"

    return "end"


# ----------------------------------------------------------------------
# Graph + runner

def create_agent_graph(
    llm_client,
    tool_registry,
    *,
    checkpointer=None,
    publisher=None,
    stream_publisher=None,
    latency_trace=None,
    background_runs=None,
    notices=None,
    active_turn_id=None,
    stall_timeout=None,
):
    agent_node = create_agent_node(
        llm_client, tool_registry, stream_publisher, latency_trace, stall_timeout
    )
    approval_node = create_approval_node(tool_registry)
    tools_node = create_tools_node(
        tool_registry,
        publisher,
        stream_publisher,
        background_runs=background_runs,
        notices=notices,
        active_turn_id=active_turn_id,
    )

    workflow = StateGraph(AgentState)

    workflow.add_node("agent", agent_node)
    workflow.add_node("approval", approval_node)
    workflow.add_node("tools", tools_node)

    workflow.set_entry_point("agent")

    workflow.add_conditional_edges(
        "agent",
        should_continue,
        {
            "approval": "approval",
            "end": END,
        },
    )

    workflow.add_edge("approval", "tools")
    workflow.add_edge("tools", "agent")

    return workflow.compile(checkpointer=checkpointer)


def _synthesize_budget_tool_results(messages, stream_publisher) -> int:
    """Close unanswered tool calls left when the step budget ends the turn.

    Ending the turn on max_steps can leave the final AIMessage carrying
    tool_calls that never executed; committing that history is rejected as
    an incomplete tool-call/result group and discards the whole turn. One
    error ToolMessage per pending call id completes the group so the turn
    commits and the graceful stuck-loop response stays reachable.

    Returns the number of synthesized results so the caller can surface the
    specific step-budget death reason (#656) instead of ending silently.
    """
    last = messages[-1]
    if not (isinstance(last, AIMessage) and getattr(last, "tool_calls", None)):
        return 0
    synthesized = 0
    for tool_call in last.tool_calls:
        call_id = _tool_call_id(tool_call)
        call_name = _tool_call_name(tool_call)
        messages.append(
            ToolMessage(
                content="step budget exhausted",
                name=call_name,
                tool_call_id=call_id,
                status="error",
            )
        )
        if stream_publisher is not None:
            stream_publisher(
                stream_events.ToolResult(name=call_name or "", id=call_id or "")
            )
        synthesized += 1
    return synthesized


async def run_conversation_loop(
    llm_client,
    tool_registry,
    state: Dict[str, Any],
    *,
    approval_controller: Optional[ToolApprovalController] = None,
    publisher=None,
    principal_id: str = "local",
    stream_publisher=None,
    background_runs=None,
    stall_timeout=None,
) -> Dict[str, Any]:
    """
    Execute the graph until a final answer is produced or max_steps is hit.

    Dynamic capability providers are prepared before the graph is compiled so
    their tools are bound exactly like native Zara tools for this turn.

    ``background_runs`` is the shared detach seam (#654): when supplied, the
    tools node can background tool calls carrying the reserved option, and
    their results are delivered into the originating conversation context
    owner even after this turn already ended.
    """
    context_owner = state.get("_zara_context_owner")
    notices = getattr(context_owner, "enqueue_background_notice", None)
    turn_watcher = getattr(context_owner, "active_turn_id", None)
    context_prepared = state.get("_zara_context_prepared", False)
    prepare = None if context_prepared else getattr(tool_registry, "prepare_async", None)
    if prepare is not None:
        await prepare()

    dynamic_context = None if context_prepared else getattr(tool_registry, "dynamic_system_context", lambda: None)()
    if dynamic_context:
        messages = list(state.get("messages", []))
        messages = [
            message
            for message in messages
            if getattr(message, "id", None) != "zara-dynamic-capabilities"
        ]
        context_message = SystemMessage(
            content=dynamic_context,
            id="zara-dynamic-capabilities",
        )
        insert_at = max(0, len(messages) - 1)
        messages.insert(insert_at, context_message)
        state = dict(state)
        state["messages"] = messages

    # The latency trace is per-turn runtime context: it must never become a
    # graph channel, or the checkpointer serializes a lock-bearing object
    # after every superstep (#249).
    state = dict(state)
    for key in tuple(state):
        if key.startswith("_zara_context_") or key == "_zara_skill_context":
            state.pop(key)
    latency_trace = state.pop("latency_trace", None)

    saver = InMemorySaver()
    graph = create_agent_graph(
        llm_client,
        tool_registry,
        checkpointer=saver,
        publisher=publisher,
        stream_publisher=stream_publisher,
        latency_trace=latency_trace,
        background_runs=background_runs,
        notices=notices if callable(notices) else None,
        active_turn_id=turn_watcher if callable(turn_watcher) else None,
        stall_timeout=stall_timeout,
    )
    turn_id = str(state.get("turn_id") or f"agent-{uuid.uuid4().hex}")
    conversation_id = state.get("conversation_id")
    from .subagents import bind_parent_turn, reset_parent_turn

    parent_turn_token = bind_parent_turn(turn_id)
    scope = hashlib.blake2s(principal_id.encode("utf-8"), digest_size=10).hexdigest()
    checkpoint_thread_id = f"zara:{scope}:{turn_id}"
    config = {"configurable": {"thread_id": checkpoint_thread_id}}

    try:
        result: Dict[str, Any] = await graph.ainvoke(state, config)
        while result.get("__interrupt__"):
            if approval_controller is None:
                raise RuntimeError("tool approval controller is unavailable")
            interrupts = result["__interrupt__"]
            if len(interrupts) != 1 or not isinstance(interrupts[0].value, dict):
                raise RuntimeError("tool approval interrupt is invalid")
            value = interrupts[0].value
            request = ApprovalRequest(
                tool_run_id=str(value.get("tool_run_id") or ""),
                tool_name=str(value.get("tool_name") or ""),
                turn_id=turn_id,
                conversation_id=conversation_id,
            )
            resolution = await approval_controller.wait_for_decision(
                request, inputs=str(value.get("inputs") or "")
            )
            if resolution.decision == "cancel":
                raise asyncio.CancelledError
            result = await graph.ainvoke(
                Command(resume={"decision": resolution.decision}),
                config,
            )
    finally:
        reset_parent_turn(parent_turn_token)
        await saver.adelete_thread(checkpoint_thread_id)

    messages = result.get("messages", [])
    if not messages:
        result["response"] = "I'm not sure how to respond to that."
        result["tool_results"] = []
        return result

    last = messages[-1]
    synthesized = _synthesize_budget_tool_results(messages, stream_publisher)
    if synthesized:
        # #656: the step budget ended the turn while the model still wanted
        # tools — surface the specific death reason instead of stopping
        # silently behind the graceful stuck-loop reply.
        degraded_publisher = publisher or runtime_bridge.publish
        degraded_publisher(
            events.TurnDegraded(
                reason=(
                    f"step budget exhausted after {int(result.get('step_count', 0))} "
                    f"steps ({synthesized} tool call(s) left unanswered)"
                ),
                label="agent",
                turn_id=turn_id,
                conversation_id=conversation_id,
            )
        )

    # Prefer a final AIMessage without tool_calls
    if isinstance(last, AIMessage) and not getattr(last, "tool_calls", None):
        result["response"] = last.content
    elif isinstance(last, AIMessage):
        # We ended due to max_steps or some interruption
        result["response"] = last.content or "I got stuck in a tool loop and had to stop."
    else:
        result["response"] = "I'm not sure how to respond to that."

    tool_results = []
    for msg in messages:
        if isinstance(msg, ToolMessage):
            tool_results.append(
                {
                    "tool": getattr(msg, "name", "unknown"),
                    "success": getattr(msg, "status", "success") != "error",
                    "result": msg.content,
                }
            )
    result["tool_results"] = tool_results
    return result
