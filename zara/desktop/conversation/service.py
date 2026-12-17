"""Conversation orchestration and runtime-event reduction for desktop surfaces."""

from __future__ import annotations

import threading
import uuid
from dataclasses import dataclass
from datetime import datetime, timezone
from typing import Optional

from zara.runtime import events
from zara.runtime.commands import CommandReceipt

from .models import (
    ApprovalRequest,
    ConversationState,
    MessageRecord,
    MessageRole,
    MessageStatus,
    SteeringEntry,
)
from .store import ConversationStore


def _now_iso() -> str:
    return datetime.now(timezone.utc).replace(tzinfo=None).isoformat(timespec="microseconds")


_DELTA_SAVE_INTERVAL = 24

_THOUGHT_PREFIX = "Thought: "


@dataclass(frozen=True)
class ConversationUpdate:
    conversation_id: str
    message_ids: tuple[str, ...] = ()
    metadata_changed: bool = False
    active_turn_changed: bool = False
    full_reload: bool = False
    approvals_changed: bool = False


class ConversationService:
    """Own durable conversation state without owning any Qt widgets or LLM client."""

    def __init__(self, store: ConversationStore) -> None:
        self.store = store
        self._lock = threading.RLock()
        self._states: dict[str, ConversationState] = {}
        self._pending_requests: dict[str, tuple[str, str]] = {}
        self._last_active_conversation_id: Optional[str] = None
        self._stream_dirty: dict[str, MessageRecord] = {}
        self._stream_deltas_since_save = 0

    def create_conversation(self, title: str = "New chat") -> ConversationState:
        with self._lock:
            record = self.store.create_conversation(title)
            state = ConversationState(conversation=record)
            self._states[record.id] = state
            self._last_active_conversation_id = record.id
            return state

    def get_state(self, conversation_id: str) -> ConversationState:
        with self._lock:
            state = self._states.get(conversation_id)
            if state is None:
                state = self.store.load_state(conversation_id)
                self._states[conversation_id] = state
            return state

    def list_conversations(self, query: str = "", *, limit: int = 100):
        return self.store.list_conversations(query, limit=limit)

    def rename_conversation(self, conversation_id: str, title: str) -> ConversationUpdate:
        with self._lock:
            state = self.get_state(conversation_id)
            record = self.store.rename_conversation(conversation_id, title)
            state.conversation.title = record.title
            state.conversation.updated_at = record.updated_at
            return ConversationUpdate(conversation_id=conversation_id, metadata_changed=True)

    def set_conversation_skills(
        self,
        conversation_id: str,
        skills: Optional[list[str]],
    ) -> ConversationUpdate:
        """Persist one conversation's skill selection; ``None`` inherits all."""
        with self._lock:
            state = self.get_state(conversation_id)
            record = self.store.get_conversation(conversation_id)
            if record is None:
                raise KeyError(conversation_id)
            record.skills = None if skills is None else sorted(set(skills))
            self.store.save_conversation(record)
            state.conversation.skills = record.skills
            return ConversationUpdate(conversation_id=conversation_id, metadata_changed=True)

    def add_user_message(
        self,
        conversation_id: str,
        text: str,
        *,
        request_id: str,
    ) -> tuple[MessageRecord, ConversationUpdate]:
        clean_text = text.strip()
        if not clean_text:
            raise ValueError("message text must not be empty")
        with self._lock:
            state = self.get_state(conversation_id)
            now = _now_iso()
            message = MessageRecord(
                id=uuid.uuid4().hex,
                conversation_id=conversation_id,
                sequence=self.store.next_sequence(conversation_id),
                role=MessageRole.USER,
                content=clean_text,
                status=MessageStatus.COMPLETE,
                created_at=now,
                updated_at=now,
            )
            state.messages.append(message)
            self.store.save_message(message)
            self._pending_requests[request_id] = (conversation_id, message.id)
            self._last_active_conversation_id = conversation_id

            metadata_changed = False
            if state.conversation.title == "New chat" and self._user_message_count(state) == 1:
                state.conversation.title = self._derive_title(clean_text)
                self.store.save_conversation(state.conversation)
                metadata_changed = True

            return message, ConversationUpdate(
                conversation_id=conversation_id,
                message_ids=(message.id,),
                metadata_changed=metadata_changed,
            )

    def resubmit_user_message(
        self,
        conversation_id: str,
        user_message_id: str,
        *,
        request_id: str,
    ) -> tuple[MessageRecord, ConversationUpdate]:
        """Re-bind an existing user message for a regenerate/replay turn.

        Replay must not insert a duplicate row: the existing message is reset
        to COMPLETE and the pending request is registered exactly like
        add_user_message does, so receipt binding and failure marking keep
        working on the same record.
        """
        with self._lock:
            state = self.get_state(conversation_id)
            message = state.message_by_id(user_message_id)
            if message is None or message.role is not MessageRole.USER:
                raise ValueError("user message not found")
            message.status = MessageStatus.COMPLETE
            message.error = ""
            self.store.save_message(message)
            self._pending_requests[request_id] = (conversation_id, message.id)
            self._last_active_conversation_id = conversation_id
            return message, ConversationUpdate(
                conversation_id=conversation_id,
                message_ids=(message.id,),
            )

    def fork_conversation(self, conversation_id: str, message_id: str) -> ConversationState:
        """Branch the conversation at one message into a new conversation.

        The new conversation holds the chat-role (USER + ASSISTANT) prefix
        through ``message_id`` with fresh ids, COMPLETE status, and cleared
        turn/error/tool markers; tool and system activity rows are process
        detail, not chat context, and are not copied. The original
        conversation is untouched, and selection is left alone so the
        caller's surface binds the fork explicitly.
        """
        with self._lock:
            state = self.get_state(conversation_id)
            pivot = state.message_by_id(message_id)
            if pivot is None:
                raise ValueError("message not found")
            cutoff = state.messages.index(pivot)
            prefix = [
                message
                for message in state.messages[: cutoff + 1]
                if message.role in {MessageRole.USER, MessageRole.ASSISTANT}
            ]
            title = f"Fork: {state.conversation.title}"
            if len(title) > 60:
                title = title[:57].rstrip() + "…"
            forked = self.create_conversation(title)
            for message in prefix:
                now = _now_iso()
                copy = MessageRecord(
                    id=uuid.uuid4().hex,
                    conversation_id=forked.conversation.id,
                    sequence=self.store.next_sequence(forked.conversation.id),
                    role=message.role,
                    content=message.content,
                    status=MessageStatus.COMPLETE,
                    created_at=now,
                    updated_at=now,
                )
                forked.messages.append(copy)
                self.store.save_message(copy)
            return forked

    def owns_request(self, request_id: str) -> bool:
        with self._lock:
            return request_id in self._pending_requests

    def enqueue_steering(self, conversation_id: str, text: str) -> SteeringEntry:
        """Queue one mid-generation message to start its own turn later."""
        clean_text = text.strip()
        if not clean_text:
            raise ValueError("steering text must not be empty")
        with self._lock:
            state = self.get_state(conversation_id)
            entry = SteeringEntry(id=uuid.uuid4().hex, text=clean_text)
            state.steering_queue.append(entry)
            return entry

    def steering_entries(self, conversation_id: str) -> tuple[SteeringEntry, ...]:
        with self._lock:
            return tuple(self.get_state(conversation_id).steering_queue)

    def remove_steering(self, conversation_id: str, entry_id: str) -> Optional[ConversationUpdate]:
        with self._lock:
            state = self.get_state(conversation_id)
            remaining = [entry for entry in state.steering_queue if entry.id != entry_id]
            if len(remaining) == len(state.steering_queue):
                return None
            state.steering_queue = remaining
            return ConversationUpdate(conversation_id=conversation_id)

    def prioritize_steering(self, conversation_id: str, entry_id: str) -> Optional[SteeringEntry]:
        """Hoist one queued entry to the front so the next flush delivers it."""
        with self._lock:
            state = self.get_state(conversation_id)
            queue = state.steering_queue
            index = next(
                (position for position, entry in enumerate(queue) if entry.id == entry_id),
                None,
            )
            if index is None:
                return None
            if index:
                queue.insert(0, queue.pop(index))
            return queue[0]

    def pop_steering(self, conversation_id: str) -> Optional[SteeringEntry]:
        with self._lock:
            queue = self.get_state(conversation_id).steering_queue
            if not queue:
                return None
            return queue.pop(0)

    def has_pending_request(self, conversation_id: str) -> bool:
        with self._lock:
            return any(cid == conversation_id for cid, _ in self._pending_requests.values())

    def bind_receipt(self, receipt: CommandReceipt) -> Optional[ConversationUpdate]:
        with self._lock:
            pending = self._pending_requests.pop(receipt.request_id, None)
            if pending is None:
                return None
            conversation_id, message_id = pending
            state = self.get_state(conversation_id)
            message = state.message_by_id(message_id)
            changed_ids: list[str] = []
            active_changed = False
            if message is not None and receipt.turn_id:
                message.turn_id = receipt.turn_id
                self.store.save_message(message)
                changed_ids.append(message.id)
                # Under load the turn's events can be applied before the
                # receipt arrives. Binding must not resurrect a turn that
                # already reached a terminal state.
                assistant = state.latest_message(
                    role=MessageRole.ASSISTANT, turn_id=receipt.turn_id
                )
                turn_finished = assistant is not None and assistant.status in {
                    MessageStatus.COMPLETE,
                    MessageStatus.ERROR,
                    MessageStatus.CANCELLED,
                }
                if not turn_finished:
                    state.active_turn_id = receipt.turn_id
                    active_changed = True
            return ConversationUpdate(
                conversation_id=conversation_id,
                message_ids=tuple(changed_ids),
                active_turn_changed=active_changed,
            )

    def mark_command_failed(self, request_id: str, reason: str) -> Optional[ConversationUpdate]:
        with self._lock:
            pending = self._pending_requests.pop(request_id, None)
            if pending is None:
                return None
            conversation_id, user_message_id = pending
            state = self.get_state(conversation_id)
            user_message = state.message_by_id(user_message_id)
            turn_id = user_message.turn_id if user_message else None
            error_message = self._new_message(
                state,
                role=MessageRole.SYSTEM,
                turn_id=turn_id,
                content="Message could not be sent.",
                status=MessageStatus.ERROR,
                error=reason or "runtime rejected the turn",
            )
            state.active_turn_id = None
            return ConversationUpdate(
                conversation_id=conversation_id,
                message_ids=(error_message.id,),
                active_turn_changed=True,
            )

    def add_system_notice(
        self,
        conversation_id: str,
        content: str,
        error: str = "",
    ) -> Optional[ConversationUpdate]:
        """Append one one-line system row so non-turn command failures stay
        visible in the transcript instead of being consumed silently."""

        with self._lock:
            try:
                state = self.get_state(conversation_id)
            except KeyError:
                return None
            notice = self._new_message(
                state,
                role=MessageRole.SYSTEM,
                turn_id=None,
                content=content,
                status=MessageStatus.ERROR,
                error=error or content,
            )
            return ConversationUpdate(
                conversation_id=conversation_id,
                message_ids=(notice.id,),
            )

    def apply_event(self, event: events.RuntimeEvent) -> Optional[ConversationUpdate]:
        with self._lock:
            conversation_id = event.conversation_id or self._last_active_conversation_id

            if isinstance(event, events.ProviderChanged):
                # ProviderChanged carries a new default selection. Per-chat
                # pins are immutable snapshots: no conversation is retargeted
                # here, unpinned chats follow the default at turn start.
                return None

            if conversation_id is None:
                return None

            try:
                state = self.get_state(conversation_id)
            except KeyError:
                # Runtime events must not invent durable conversations. The UI
                # creates the conversation before SubmitTurn crosses RuntimeHost.
                return None

            self._last_active_conversation_id = conversation_id

            turn_id = getattr(event, "turn_id", None)
            if (
                turn_id
                and not isinstance(event, events.TurnCancelled)
                and self._turn_is_cancelled(state, turn_id)
            ):
                # Cancellation is a durable terminal fence, not a process-local
                # UI hint. Ignore every later turn-scoped runtime event so stale
                # text, tool/effect status, failures, or completion callbacks
                # cannot mutate history after restart.
                return None

            if isinstance(event, events.TurnStarted):
                changed: list[str] = []
                if event.turn_id:
                    state.active_turn_id = event.turn_id
                    pending_user = self._latest_unbound_user(state)
                    if pending_user is not None:
                        pending_user.turn_id = event.turn_id
                        self.store.save_message(pending_user)
                        changed.append(pending_user.id)
                return ConversationUpdate(
                    conversation_id=conversation_id,
                    message_ids=tuple(changed),
                    active_turn_changed=bool(event.turn_id),
                )

            if isinstance(event, events.AssistantStarted):
                message = self._ensure_assistant(state, event.turn_id)
                message.status = MessageStatus.STREAMING
                message.error = ""
                self.store.save_message(message)
                if event.turn_id:
                    state.active_turn_id = event.turn_id
                return ConversationUpdate(
                    conversation_id=conversation_id,
                    message_ids=(message.id,),
                    active_turn_changed=bool(event.turn_id),
                )

            if isinstance(event, events.AssistantDelta):
                message = self._ensure_assistant(state, event.turn_id)
                if (
                    event.text
                    and message.content
                    and self._tool_follows(state, message)
                ):
                    message.status = MessageStatus.COMPLETE
                    self.store.save_message(message)
                    message = self._new_message(
                        state,
                        role=MessageRole.ASSISTANT,
                        turn_id=event.turn_id,
                        content="",
                        status=MessageStatus.PENDING,
                    )
                if event.text:
                    message.content += event.text
                message.status = MessageStatus.STREAMING
                self._defer_stream_save(message)
                if event.turn_id:
                    state.active_turn_id = event.turn_id
                return ConversationUpdate(
                    conversation_id=conversation_id,
                    message_ids=(message.id,),
                    active_turn_changed=bool(event.turn_id),
                )

            if isinstance(event, events.AssistantComplete):
                legs = [
                    message
                    for message in state.messages
                    if message.role is MessageRole.ASSISTANT
                    and message.turn_id == event.turn_id
                ]
                message = legs[-1] if legs else self._ensure_assistant(state, event.turn_id)
                if event.text:
                    prefix = "".join(leg.content for leg in legs[:-1])
                    if prefix and event.text.startswith(prefix):
                        message.content = event.text[len(prefix):]
                    elif not message.content or event.text.startswith(message.content):
                        message.content = event.text
                    elif event.text != message.content:
                        message.content += event.text
                message.status = MessageStatus.COMPLETE if event.success else MessageStatus.ERROR
                if not event.success and not message.error:
                    message.error = "assistant generation failed"
                self.store.save_message(message)
                # An assistant completion is a leg boundary, not the turn
                # terminal: the turn's text spans one record per interleaved
                # tool call, and the active turn is cleared only by genuine
                # terminals (AgentCompleted/AgentFailed/TurnCancelled).
                return ConversationUpdate(
                    conversation_id=conversation_id,
                    message_ids=(message.id,),
                )

            if isinstance(event, events.ResponseText):
                # RuntimeHost's current buffered fallback emits one complete
                # response. Represent it as one durable content update; never
                # synthesize fake token deltas.
                message = self._ensure_assistant(state, event.turn_id)
                if not message.content or event.text.startswith(message.content):
                    message.content = event.text
                elif event.text != message.content:
                    message.content += event.text
                message.status = MessageStatus.COMPLETE
                self.store.save_message(message)
                return ConversationUpdate(
                    conversation_id=conversation_id,
                    message_ids=(message.id,),
                )

            if isinstance(event, (
                events.ReasoningStarted,
                events.ReasoningDelta,
                events.ReasoningCompleted,
            )):
                if not event.turn_id:
                    return None
                message = self._reduce_reasoning_event(state, event)
                return ConversationUpdate(
                    conversation_id=conversation_id,
                    message_ids=(message.id,),
                )

            if isinstance(event, (events.AssistantFailed, events.AgentFailed, events.TurnFailed)):
                message = self._ensure_assistant(state, event.turn_id)
                reason = event.reason or "assistant failed"
                message.status = MessageStatus.ERROR
                message.error = reason
                if not message.content:
                    message.content = "Zara could not complete this response."
                self.store.save_message(message)
                closed_thoughts = self._close_open_thoughts(state, event.turn_id)
                approvals_changed = self._clear_turn_approvals(state, event.turn_id)
                if state.active_turn_id == event.turn_id:
                    state.active_turn_id = None
                return ConversationUpdate(
                    conversation_id=conversation_id,
                    message_ids=(message.id,) + closed_thoughts,
                    active_turn_changed=True,
                    approvals_changed=approvals_changed,
                )

            if isinstance(event, events.TurnCancelled):
                changed_ids: list[str] = []
                cancellation_reason = event.reason or "turn cancelled"
                for message in state.messages:
                    if message.turn_id != event.turn_id:
                        continue
                    if message.role not in {MessageRole.ASSISTANT, MessageRole.TOOL}:
                        continue
                    if message.status not in {MessageStatus.PENDING, MessageStatus.STREAMING}:
                        continue
                    message.status = MessageStatus.CANCELLED
                    message.error = cancellation_reason
                    self.store.save_message(message)
                    changed_ids.append(message.id)

                if not self._turn_is_cancelled(state, event.turn_id):
                    # A turn may be cancelled after receipt binding but before an
                    # assistant/tool record exists. Reuse the bound user record
                    # as the durable cancellation marker so a recreated process
                    # can still reject late output/effects for this turn.
                    user_message = state.latest_message(
                        role=MessageRole.USER,
                        turn_id=event.turn_id,
                    )
                    if user_message is not None:
                        user_message.status = MessageStatus.CANCELLED
                        user_message.error = cancellation_reason
                        self.store.save_message(user_message)
                        changed_ids.append(user_message.id)

                if state.active_turn_id == event.turn_id:
                    state.active_turn_id = None
                approvals_changed = self._clear_turn_approvals(state, event.turn_id)
                return ConversationUpdate(
                    conversation_id=conversation_id,
                    message_ids=tuple(changed_ids),
                    active_turn_changed=True,
                    approvals_changed=approvals_changed,
                )

            if isinstance(event, (events.AgentCompleted, events.OutputReady)):
                approvals_changed = False
                if event.turn_id:
                    approvals_changed = self._clear_turn_approvals(state, event.turn_id)
                if event.turn_id and state.active_turn_id == event.turn_id:
                    state.active_turn_id = None
                    return ConversationUpdate(
                        conversation_id=conversation_id,
                        active_turn_changed=True,
                        approvals_changed=approvals_changed,
                    )
                if approvals_changed:
                    return ConversationUpdate(
                        conversation_id=conversation_id,
                        approvals_changed=True,
                    )
                return None

            if isinstance(event, (
                events.ToolQueued,
                events.ToolStarted,
                events.ToolProgress,
                events.ToolWaitingForUser,
                events.ToolCompleted,
                events.ToolFailed,
                events.ToolCancelled,
            )):
                # Reasoning closes before tool activity begins; keep the
                # rows in that order even when the runtime boundary was
                # lost (mirrors Android's closeOpenThought).
                if isinstance(
                    event, (events.ToolQueued, events.ToolStarted, events.ToolWaitingForUser)
                ):
                    self._close_open_thoughts(state, event.turn_id)
                message = self._reduce_tool_event(state, event)
                return ConversationUpdate(
                    conversation_id=conversation_id,
                    message_ids=(message.id,),
                    approvals_changed=self._track_approval_event(state, event),
                )

            if isinstance(event, events.RuntimeError) and event.turn_id:
                message = self._new_message(
                    state,
                    role=MessageRole.SYSTEM,
                    turn_id=event.turn_id,
                    content="Runtime error",
                    status=MessageStatus.ERROR,
                    error=event.reason or "runtime error",
                )
                return ConversationUpdate(
                    conversation_id=conversation_id,
                    message_ids=(message.id,),
                )

            return None

    def flush_streaming_saves(self) -> int:
        """Persist deferred streaming legs now; returns the saved count.

        Streaming deltas mutate their record in memory and defer the
        durable write (issue #649): leg boundaries, terminal states, and
        every non-delta event already save immediately, so this only
        carries the still-streaming legs between bounded write bursts.
        """
        with self._lock:
            if not self._stream_dirty:
                return 0
            dirty = [
                message
                for message in self._stream_dirty.values()
                if message.status is MessageStatus.STREAMING
            ]
            self._stream_dirty.clear()
            self._stream_deltas_since_save = 0
            for message in dirty:
                self.store.save_message(message)
            return len(dirty)

    def _defer_stream_save(self, message: MessageRecord) -> None:
        self._stream_dirty[message.id] = message
        self._stream_deltas_since_save += 1
        if self._stream_deltas_since_save >= _DELTA_SAVE_INTERVAL:
            self.flush_streaming_saves()

    def _track_approval_event(self, state: ConversationState, event: events.RuntimeEvent) -> bool:
        tool_run_id = getattr(event, "tool_run_id", None)
        if isinstance(event, events.ToolWaitingForUser):
            if not tool_run_id:
                return False
            state.pending_approvals[tool_run_id] = ApprovalRequest(
                tool_run_id=tool_run_id,
                tool_name=getattr(event, "tool_name", None) or "tool",
                prompt=getattr(event, "prompt", "") or "",
                turn_id=getattr(event, "turn_id", None),
            )
            return True
        if isinstance(event, (
            events.ToolStarted,
            events.ToolCompleted,
            events.ToolFailed,
            events.ToolCancelled,
        )):
            if tool_run_id and tool_run_id in state.pending_approvals:
                state.pending_approvals.pop(tool_run_id)
                return True
        return False

    def _clear_turn_approvals(self, state: ConversationState, turn_id: Optional[str]) -> bool:
        if not turn_id or not state.pending_approvals:
            return False
        stale = [
            tool_run_id
            for tool_run_id, request in state.pending_approvals.items()
            if request.turn_id == turn_id
        ]
        for tool_run_id in stale:
            state.pending_approvals.pop(tool_run_id)
        return bool(stale)

    def pending_approvals(self, conversation_id: str) -> tuple[ApprovalRequest, ...]:
        with self._lock:
            state = self.get_state(conversation_id)
            return tuple(state.pending_approvals.values())

    def _ensure_assistant(self, state: ConversationState, turn_id: Optional[str]) -> MessageRecord:
        if turn_id:
            existing = state.latest_message(role=MessageRole.ASSISTANT, turn_id=turn_id)
            if existing is not None:
                return existing
        else:
            latest = state.latest_message(role=MessageRole.ASSISTANT)
            if latest is not None and latest.status in {MessageStatus.PENDING, MessageStatus.STREAMING}:
                return latest
        return self._new_message(
            state,
            role=MessageRole.ASSISTANT,
            turn_id=turn_id,
            content="",
            status=MessageStatus.PENDING,
        )

    def _reduce_tool_event(self, state: ConversationState, event: events.RuntimeEvent) -> MessageRecord:
        tool_run_id = getattr(event, "tool_run_id", None)
        message = self._find_tool_message(state, event, tool_run_id)
        if message is None:
            message = self._new_message(
                state,
                role=MessageRole.TOOL,
                turn_id=event.turn_id,
                content="",
                status=MessageStatus.PENDING,
                tool_run_id=tool_run_id,
            )

        name = getattr(event, "tool_name", None) or "tool"
        result = (getattr(event, "result", "") or "").strip()
        if isinstance(event, events.ToolQueued):
            message.content = f"{name}: queued"
            message.status = MessageStatus.PENDING
        elif isinstance(event, events.ToolStarted):
            message.content = f"{name}: running"
            message.status = MessageStatus.STREAMING
            message.tool_inputs = (getattr(event, "inputs", "") or "").strip()
        elif isinstance(event, events.ToolProgress):
            detail = event.message.strip()
            message.content = f"{name}: {detail}" if detail else f"{name}: running"
            message.status = MessageStatus.STREAMING
        elif isinstance(event, events.ToolWaitingForUser):
            message.content = f"{name}: waiting for approval"
            message.status = MessageStatus.PENDING
        elif isinstance(event, events.ToolCompleted):
            message.content = f"{name}: {result}" if result else f"{name}: completed"
            message.status = MessageStatus.COMPLETE if event.success else MessageStatus.ERROR
            message.tool_diff = (getattr(event, "diff", "") or "").strip()
        elif isinstance(event, events.ToolFailed):
            message.content = f"{name}: {result}" if result else f"{name}: failed"
            message.status = MessageStatus.ERROR
            message.error = event.reason or message.error
        elif isinstance(event, events.ToolCancelled):
            message.content = f"{name}: cancelled"
            message.status = MessageStatus.CANCELLED
            message.error = event.reason
        self.store.save_message(message)
        return message

    def _reduce_reasoning_event(
        self, state: ConversationState, event: events.RuntimeEvent
    ) -> MessageRecord:
        message = self._open_thought(state, event.turn_id)
        if isinstance(event, events.ReasoningStarted):
            if message is not None:
                message.status = MessageStatus.COMPLETE
                self.store.save_message(message)
            return self._new_message(
                state,
                role=MessageRole.TOOL,
                turn_id=event.turn_id,
                content=_THOUGHT_PREFIX,
                status=MessageStatus.STREAMING,
            )
        if message is None:
            message = self._new_message(
                state,
                role=MessageRole.TOOL,
                turn_id=event.turn_id,
                content=_THOUGHT_PREFIX,
                status=MessageStatus.STREAMING,
            )
        if isinstance(event, events.ReasoningDelta):
            if event.text:
                message.content = (
                    message.content + event.text
                )[: len(_THOUGHT_PREFIX) + events.MAX_THOUGHT_CHARS]
                message.status = MessageStatus.STREAMING
                self._defer_stream_save(message)
            return message
        message.status = MessageStatus.COMPLETE
        self.store.save_message(message)
        return message

    def _open_thought(
        self, state: ConversationState, turn_id: Optional[str]
    ) -> Optional[MessageRecord]:
        if not turn_id:
            return None
        for candidate in reversed(state.messages):
            if (
                candidate.role is MessageRole.TOOL
                and candidate.turn_id == turn_id
                and candidate.status is MessageStatus.STREAMING
                and candidate.content.startswith(_THOUGHT_PREFIX)
            ):
                return candidate
        return None

    def _close_open_thoughts(
        self, state: ConversationState, turn_id: Optional[str]
    ) -> tuple[str, ...]:
        if not turn_id:
            return ()
        closed: list[str] = []
        for candidate in state.messages:
            if (
                candidate.role is MessageRole.TOOL
                and candidate.turn_id == turn_id
                and candidate.status is MessageStatus.STREAMING
                and candidate.content.startswith(_THOUGHT_PREFIX)
            ):
                candidate.status = MessageStatus.COMPLETE
                self.store.save_message(candidate)
                closed.append(candidate.id)
        return tuple(closed)

    def _tool_follows(self, state: ConversationState, message: MessageRecord) -> bool:
        following = False
        for candidate in state.messages:
            if candidate is message:
                following = True
                continue
            if following and candidate.role is MessageRole.TOOL and candidate.turn_id == message.turn_id:
                return True
        return False

    def _find_tool_message(
        self,
        state: ConversationState,
        event: events.RuntimeEvent,
        tool_run_id: Optional[str],
    ) -> Optional[MessageRecord]:
        if tool_run_id:
            for candidate in reversed(state.messages):
                if candidate.role is MessageRole.TOOL and candidate.tool_run_id == tool_run_id:
                    return candidate
            return None
        name = getattr(event, "tool_name", None)
        if not name or not event.turn_id:
            return None
        status_only = {
            f"{name}: queued",
            f"{name}: running",
            f"{name}: waiting for approval",
            f"{name}: completed",
            f"{name}: failed",
            f"{name}: cancelled",
        }
        for candidate in state.messages:
            if (
                candidate.role is MessageRole.TOOL
                and candidate.turn_id == event.turn_id
                and candidate.content in status_only
            ):
                return candidate
        return None

    def _new_message(
        self,
        state: ConversationState,
        *,
        role: MessageRole,
        turn_id: Optional[str],
        content: str,
        status: MessageStatus,
        error: str = "",
        tool_run_id: Optional[str] = None,
    ) -> MessageRecord:
        now = _now_iso()
        message = MessageRecord(
            id=uuid.uuid4().hex,
            conversation_id=state.conversation.id,
            sequence=self.store.next_sequence(state.conversation.id),
            turn_id=turn_id,
            role=role,
            content=content,
            status=status,
            error=error,
            tool_run_id=tool_run_id,
            created_at=now,
            updated_at=now,
        )
        state.messages.append(message)
        self.store.save_message(message)
        return message

    @staticmethod
    def _turn_is_cancelled(state: ConversationState, turn_id: str) -> bool:
        return any(
            message.turn_id == turn_id and message.status is MessageStatus.CANCELLED
            for message in state.messages
        )

    @staticmethod
    def _derive_title(text: str) -> str:
        single_line = " ".join(text.split())
        return single_line if len(single_line) <= 60 else single_line[:57].rstrip() + "…"

    @staticmethod
    def _user_message_count(state: ConversationState) -> int:
        return sum(1 for message in state.messages if message.role is MessageRole.USER)

    @staticmethod
    def _latest_unbound_user(state: ConversationState) -> Optional[MessageRecord]:
        for message in reversed(state.messages):
            if message.role is MessageRole.USER and message.turn_id is None:
                return message
        return None


__all__ = ["ConversationService", "ConversationUpdate"]
