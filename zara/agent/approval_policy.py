"""Per-chat tool approval policy: ask/allow_all modes plus allow-always memory.

Each conversation owns its approval policy and its own allow-always tool
memory. Trusted local surfaces mutate this state only through typed runtime
commands; model output, tool results, plugin payloads and remote peers are
data and never authority to change a chat's scope.

Policies:

- ``ask``: approval-protected tools block on the canonical approval gate.
- ``allow_all``: approval prompts are skipped for that chat entirely.

The master default comes from ``[tool_approval] approvals_enabled``: chats
without an explicit override ask while approvals are enabled and run freely
once the operator turns prompts off.
"""

from __future__ import annotations

import json
import os
import tempfile
import threading
import time
from collections import deque
from pathlib import Path
from typing import Optional

from .approval import valid_tool_name

APPROVAL_POLICY_NAMES = ("ask", "allow_all")
DEFAULT_POLICY_NAME = "ask"

_MAX_AUDIT = 128
_MAX_STORE_BYTES = 262144
_DEFAULT_MAX_ENTRIES = 512
_STORE_VERSION = 1
_MAX_CONVERSATION_ID_CHARS = 256


def parse_approval_policy(value) -> str:
    if value in APPROVAL_POLICY_NAMES:
        return value
    raise ValueError(
        "approval policy must be one of: " + ", ".join(APPROVAL_POLICY_NAMES)
    )


class ChatApprovalPolicy:
    """Resolve and mutate per-chat approval scope with bounded persistence."""

    def __init__(
        self,
        *,
        default_enabled: bool = True,
        store_path: Optional[Path] = None,
        max_entries: int = _DEFAULT_MAX_ENTRIES,
    ):
        if not isinstance(default_enabled, bool):
            raise ValueError("default_enabled must be true or false")
        if isinstance(max_entries, bool) or not isinstance(max_entries, int):
            raise ValueError("max_entries must be an integer")
        if max_entries < 1:
            raise ValueError("max_entries must be a positive integer")
        self._default_enabled = bool(default_enabled)
        self._store_path = Path(store_path) if store_path is not None else None
        self._max_entries = max_entries
        self._lock = threading.RLock()
        self._chats: dict[str, dict] = {}
        self._audit: deque = deque(maxlen=_MAX_AUDIT)
        self._load_store()

    @property
    def default_enabled(self) -> bool:
        return self._default_enabled

    def policy_for(self, conversation_id) -> str:
        with self._lock:
            entry = self._chat_entry(conversation_id)
            policy = entry.get("policy") if entry else None
            if policy is not None:
                return str(policy)
        return DEFAULT_POLICY_NAME if self._default_enabled else "allow_all"

    def set_policy(self, conversation_id, policy, *, actor) -> str:
        parsed = parse_approval_policy(policy)
        key = self._conversation_key(conversation_id)
        with self._lock:
            entry = self._entry_for_mutation(key)
            entry["policy"] = parsed
            self._bump_and_persist(
                entry, key=key, actor=actor, action="policy", target=parsed
            )
        return parsed

    def allows_tool(self, conversation_id, tool_name) -> bool:
        if not isinstance(tool_name, str):
            return False
        with self._lock:
            entry = self._chat_entry(conversation_id)
            if entry is None:
                return False
            return tool_name in entry["allowed"]

    def allow_tool_always(self, conversation_id, tool_name, *, actor) -> None:
        if not valid_tool_name(tool_name):
            raise ValueError("tool name is invalid")
        key = self._conversation_key(conversation_id)
        with self._lock:
            entry = self._entry_for_mutation(key)
            allowed = entry["allowed"]
            if tool_name not in allowed:
                entry["allowed"] = (*allowed, tool_name)
            self._bump_and_persist(
                entry, key=key, actor=actor, action="allow_always", target=tool_name
            )

    def forget_tool_always(self, conversation_id, tool_name, *, actor) -> bool:
        if not valid_tool_name(tool_name):
            raise ValueError("tool name is invalid")
        key = self._conversation_key(conversation_id)
        with self._lock:
            entry = self._chats.get(key)
            if entry is None or tool_name not in entry["allowed"]:
                return False
            entry["allowed"] = tuple(
                name for name in entry["allowed"] if name != tool_name
            )
            self._bump_and_persist(
                entry, key=key, actor=actor, action="forget_always", target=tool_name
            )
            return True

    def allowed_tools(self, conversation_id) -> tuple[str, ...]:
        with self._lock:
            entry = self._chat_entry(conversation_id)
            if entry is None:
                return ()
            return tuple(entry["allowed"])

    def audit_log(self) -> tuple[dict, ...]:
        with self._lock:
            return tuple(dict(entry) for entry in self._audit)

    # ------------------------------------------------------------------
    # Internals

    @staticmethod
    def _conversation_key(conversation_id) -> str:
        return str(conversation_id)[:_MAX_CONVERSATION_ID_CHARS]

    def _chat_entry(self, conversation_id) -> Optional[dict]:
        if conversation_id is None:
            return None
        return self._chats.get(self._conversation_key(conversation_id))

    def _entry_for_mutation(self, key: str) -> dict:
        entry = self._chats.get(key)
        if entry is None:
            entry = {"policy": None, "allowed": (), "revision": 0}
            self._chats[key] = entry
        return entry

    def _bump_and_persist(self, entry: dict, *, key: str, actor, action, target) -> None:
        entry["revision"] = int(entry["revision"]) + 1
        self._evict_bounded()
        self._record(conversation=key, actor=actor, action=action, target=target)
        self._save_store()

    def _record(self, *, conversation, actor, action, target) -> None:
        self._audit.append(
            {
                "timestamp": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
                "actor": str(actor)[:128],
                "conversation": str(conversation)[:256],
                "action": str(action)[:64],
                "target": str(target)[:256],
            }
        )

    def _evict_bounded(self) -> None:
        if len(self._chats) <= self._max_entries:
            return
        ordered = sorted(
            self._chats.items(), key=lambda item: item[1]["revision"]
        )
        for key, _entry in ordered[: len(self._chats) - self._max_entries]:
            self._chats.pop(key, None)

    def _load_store(self) -> None:
        if self._store_path is None:
            return
        try:
            raw = self._store_path.read_text(encoding="utf-8")
            if len(raw) > _MAX_STORE_BYTES:
                raise ValueError("approval policy store exceeds size limit")
            document = json.loads(raw)
            if not isinstance(document, dict):
                raise ValueError("approval policy store is not an object")
            if int(document.get("version", 0)) != _STORE_VERSION:
                raise ValueError("approval policy store version is unsupported")
            chats = document.get("chats", {})
            if not isinstance(chats, dict):
                raise ValueError("approval policy chats are malformed")
            loaded: dict[str, dict] = {}
            for key, entry in chats.items():
                if not isinstance(entry, dict):
                    raise ValueError("approval policy chat entry is malformed")
                policy = entry.get("policy")
                if policy is not None:
                    policy = parse_approval_policy(policy)
                allowed = entry.get("allowed", ())
                if not isinstance(allowed, (list, tuple)):
                    raise ValueError("approval policy allowed tools are malformed")
                tools: list[str] = []
                for name in allowed:
                    if not valid_tool_name(name):
                        raise ValueError("approval policy allowed tool is malformed")
                    if name not in tools:
                        tools.append(name)
                revision = entry.get("revision", 0)
                if isinstance(revision, bool) or not isinstance(revision, int):
                    raise ValueError("approval policy revision is malformed")
                loaded[str(key)[:_MAX_CONVERSATION_ID_CHARS]] = {
                    "policy": policy,
                    "allowed": tuple(tools),
                    "revision": revision,
                }
            self._chats = loaded
        except (OSError, ValueError, TypeError, json.JSONDecodeError):
            self._chats = {}

    def _save_store(self) -> None:
        if self._store_path is None:
            return
        document = {
            "version": _STORE_VERSION,
            "default_enabled": self._default_enabled,
            "chats": {
                key: {
                    "policy": entry["policy"],
                    "allowed": list(entry["allowed"]),
                    "revision": entry["revision"],
                }
                for key, entry in self._chats.items()
            },
        }
        payload = json.dumps(document, sort_keys=True)
        if len(payload.encode("utf-8")) > _MAX_STORE_BYTES:
            return
        try:
            self._store_path.parent.mkdir(parents=True, exist_ok=True)
            descriptor, temporary = tempfile.mkstemp(
                prefix=".approval-policy-", dir=self._store_path.parent
            )
            try:
                with os.fdopen(descriptor, "w", encoding="utf-8") as handle:
                    handle.write(payload)
                    handle.flush()
                    os.fsync(handle.fileno())
                os.replace(temporary, self._store_path)
            except OSError:
                try:
                    os.unlink(temporary)
                except OSError:
                    pass
                raise
        except OSError:
            return
