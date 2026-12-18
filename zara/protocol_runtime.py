"""Explicit adapters between ZARA/1 messages and Zara runtime contracts.

No reflection-based serialization lives here. Every runtime command/event that
crosses the wire is deliberately allowlisted so provider internals, labels,
paths, exception text, and future dataclass fields do not become protocol by
accident.
"""

from __future__ import annotations

import json
import re
from typing import Any, Sequence

from zara.agent.context import ContextUsageSnapshot
from zara.protocol import (
    AUDIO_OUTPUT_CONTENT_TYPE,
    MAX_IMPORT_RESULT_JSON_BYTES,
    MAX_TOOL_DIFF_CHARS,
    MAX_TOOL_INPUTS_CHARS,
    POST_V2_PROTOCOL_VERSION,
    POST_V3_PROTOCOL_VERSION,
    SUPPORTED_PROTOCOL_VERSIONS,
    ProtocolMessage,
)
from zara.runtime import events
from zara.runtime.bridge import EventEnvelope
from zara.runtime.commands import (
    AcquireTextContext,
    AllowToolAlways,
    ApproveTool,
    CancelTurn,
    ChatListReceipt,
    ChatRecordReceipt,
    ClearToolAlways,
    CompactContext,
    ContextAutoCompactReceipt,
    ContextCompactedReceipt,
    ContextUsageReceipt,
    FetchApprovalInputs,
    FetchChatApprovalPolicy,
    FetchContextUsage,
    FetchFileAccess,
    ImportForget,
    ImportResultReceipt,
    ImportRun,
    ImportUploadAcceptedReceipt,
    ImportUploadBegin,
    ImportUploadCancelledReceipt,
    ImportUploadCancel,
    ImportUploadChunkAcceptedReceipt,
    ImportUploadChunk,
    ImportUploadCommit,
    ImportUploadCommittedReceipt,
    ListPeerChats,
    PluginCatalogReceipt,
    ProviderCatalogReceipt,
    ProviderSelectionReceipt,
    ReadPeerChat,
    RejectTool,
    RevokeTextContext,
    RequestPluginCatalog,
    RequestProviderCatalog,
    RequestConversationPin,
    RequestSkillCatalog,
    RunPrologQuery,
    RuntimeCommand,
    SelectProvider,
    SetChatApprovalPolicy,
    SetContextAutoCompact,
    SetConversationSkills,
    SetFileAccess,
    PinConversation,
    SubmitTurn,
)

def _wire_pin_text(value: Any, *, max_bytes: int = 256) -> str:
    if not isinstance(value, str):
        return ""
    if any(ord(character) < 0x20 or ord(character) == 0x7F for character in value):
        return ""
    return value[:max_bytes]


def conversation_pinned_body(receipt) -> dict[str, Any]:
    """Serialize a PinConversationReceipt into a bounded wire body."""
    from zara.runtime.commands import PinConversationReceipt

    if not isinstance(receipt, PinConversationReceipt):
        raise RuntimeCodecError("conversation.pin response requires a pin receipt")
    return {
        "conversation_id": _wire_tool_token("conversation id", receipt.conversation_id, max_bytes=128),
        "provider": _wire_tool_token("provider", receipt.provider, max_bytes=64),
        "model": _wire_provider_model(receipt.model),
        "endpoint": _wire_pin_text(receipt.endpoint),
        "key_source": _wire_pin_text(receipt.key_source),
        "applied": bool(receipt.applied),
        "error": _wire_pin_text(receipt.error or "", max_bytes=256),
    }


def conversation_pin_body(receipt) -> dict[str, Any]:
    """Serialize a ConversationPinReceipt into a bounded wire body."""
    from zara.runtime.commands import ConversationPinReceipt

    if not isinstance(receipt, ConversationPinReceipt):
        raise RuntimeCodecError("conversation.pin.fetch response requires a pin snapshot receipt")
    return {
        "conversation_id": _wire_tool_token("conversation id", receipt.conversation_id, max_bytes=128),
        "provider": _wire_tool_token("provider", receipt.provider, max_bytes=64),
        "model": _wire_provider_model(receipt.model),
        "endpoint": _wire_pin_text(receipt.endpoint),
        "key_source": _wire_pin_text(receipt.key_source),
    }


def conversation_pinned_from_wire(body: dict[str, Any], *, request_id: str = ""):
    from zara.runtime.commands import PinConversationReceipt

    try:
        return PinConversationReceipt(
            request_id=request_id,
            conversation_id=body["conversation_id"],
            provider=body["provider"],
            model=body["model"],
            endpoint=body["endpoint"],
            key_source=body["key_source"],
            applied=bool(body["applied"]),
            error=body["error"],
        )
    except KeyError as error:
        raise RuntimeCodecError(f"conversation.pinned body is missing {error}") from error
    except (TypeError, ValueError) as error:
        raise RuntimeCodecError(f"conversation.pinned body is invalid: {error}") from error


def conversation_pin_from_wire(body: dict[str, Any], *, request_id: str = ""):
    from zara.runtime.commands import ConversationPinReceipt

    try:
        return ConversationPinReceipt(
            request_id=request_id,
            conversation_id=body["conversation_id"],
            provider=body["provider"],
            model=body["model"],
            endpoint=body["endpoint"],
            key_source=body["key_source"],
        )
    except KeyError as error:
        raise RuntimeCodecError(f"conversation.pin.snapshot body is missing {error}") from error
    except (TypeError, ValueError) as error:
        raise RuntimeCodecError(f"conversation.pin.snapshot body is invalid: {error}") from error


def skills_receipt_body(receipt) -> dict[str, Any]:
    """Serialize a ConversationSkillsReceipt into a bounded wire body."""
    from zara.runtime.commands import ConversationSkillsReceipt

    if not isinstance(receipt, ConversationSkillsReceipt):
        raise RuntimeCodecError("conversation.skills response requires a skills receipt")
    return {
        "conversation_id": _wire_tool_token("conversation id", receipt.conversation_id, max_bytes=128),
        "skills": [_wire_pin_text(name, max_bytes=128) for name in receipt.skills],
        "applied": bool(receipt.applied),
        "error": _wire_pin_text(receipt.error or "", max_bytes=256),
    }


def skills_receipt_from_wire(body: dict[str, Any], *, request_id: str = ""):
    from zara.runtime.commands import ConversationSkillsReceipt

    try:
        raw_skills = body["skills"]
        if not isinstance(raw_skills, list):
            raise TypeError("skills must be a list")
        return ConversationSkillsReceipt(
            request_id=request_id,
            conversation_id=body["conversation_id"],
            skills=tuple(raw_skills),
            applied=bool(body["applied"]),
            error=body["error"],
        )
    except KeyError as error:
        raise RuntimeCodecError(f"conversation.skills.accepted body is missing {error}") from error
    except (TypeError, ValueError) as error:
        raise RuntimeCodecError(f"conversation.skills.accepted body is invalid: {error}") from error


def skill_catalog_body(receipt) -> dict[str, Any]:
    """Serialize a SkillCatalogReceipt into a bounded wire body."""
    from zara.runtime.commands import SkillCatalogEntry, SkillCatalogReceipt

    if not isinstance(receipt, SkillCatalogReceipt):
        raise RuntimeCodecError("skill.catalog response requires a catalog receipt")
    skills: list[dict[str, Any]] = []
    for entry in receipt.skills[:MAX_WIRE_CATALOG_ENTRIES]:
        if not isinstance(entry, SkillCatalogEntry):
            raise RuntimeCodecError("skill catalog entries must be catalog entries")
        skills.append(
            {
                "name": _wire_pin_text(entry.name, max_bytes=128),
                "description": _wire_pin_text(entry.description or "", max_bytes=256),
            }
        )
    return {"skills": skills}


def skill_catalog_from_wire(body: dict[str, Any], *, request_id: str = ""):
    from zara.runtime.commands import SkillCatalogEntry, SkillCatalogReceipt

    raw_entries = body.get("skills")
    if not isinstance(raw_entries, list):
        raise RuntimeCodecError("skill catalog response requires a skills list")
    decoded: list[SkillCatalogEntry] = []
    for raw in raw_entries[:MAX_WIRE_CATALOG_ENTRIES]:
        if not isinstance(raw, dict):
            raise RuntimeCodecError("skill catalog entry must be an object")
        try:
            decoded.append(
                SkillCatalogEntry(
                    name=_wire_pin_text(raw["name"], max_bytes=128),
                    description=_wire_pin_text(raw["description"] or "", max_bytes=256),
                )
            )
        except KeyError as error:
            raise RuntimeCodecError(f"skill catalog entry is missing {error}") from error
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(f"skill catalog entry is invalid: {error}") from error
    return SkillCatalogReceipt(request_id=request_id, skills=tuple(decoded))


MAX_WIRE_CATALOG_ENTRIES = 256
MAX_WIRE_CAPABILITIES = 32
MAX_WIRE_PROVIDER_MODELS = 16
MAX_WIRE_PROVIDER_ENTRIES = 8
IMPORT_WIRE_PREVIEW_ROWS = 100
IMPORT_WIRE_RECORD_IDS = 128
_IMPORT_UPLOAD_ID_RE = re.compile(r"^[A-Za-z0-9_.:-]+$")


class RuntimeCodecError(ValueError):
    """A protocol message/event cannot be mapped to the runtime vocabulary."""


_TOOL_NAME_RE = re.compile(r"^[A-Za-z0-9_.:-]+$")


def _wire_tool_token(name: str, value: Any, *, max_bytes: int) -> str:
    if not isinstance(value, str) or not value:
        raise RuntimeCodecError(f"wire tool event {name} must be a non-empty string")
    try:
        encoded = value.encode("ascii")
    except UnicodeEncodeError as error:
        raise RuntimeCodecError(f"wire tool event {name} must be printable ASCII") from error
    if len(encoded) > max_bytes:
        raise RuntimeCodecError(f"wire tool event {name} exceeds byte limit")
    if any(byte < 0x21 or byte > 0x7E for byte in encoded):
        raise RuntimeCodecError(
            f"wire tool event {name} must be printable ASCII without whitespace"
        )
    return value


def _wire_tool_text(name: str, value: Any) -> str:
    if not isinstance(value, str):
        raise RuntimeCodecError(f"wire tool event {name} must be a string")
    if len(value.encode("utf-8")) > 256:
        raise RuntimeCodecError(f"wire tool event {name} exceeds byte limit")
    # Tool text is semantic payload: reject rather than strip, so silent
    # sanitization cannot corrupt data (thought deltas below strip instead —
    # they are display-only and one provider quirk must not cost the delta).
    if any(ord(character) < 0x20 or ord(character) == 0x7F for character in value):
        raise RuntimeCodecError(f"wire tool event {name} contains control characters")
    return value


def _wire_tool_result(value: Any) -> str:
    if not isinstance(value, str):
        return ""
    return value[: events.MAX_TOOL_RESULT_CHARS]


_THOUGHT_CONTROL_CHARS = frozenset(
    (set(range(0x00, 0x20)) | {0x7F}) - {0x09, 0x0A, 0x0D}
)


def _wire_thought_text(name: str, value: Any) -> str:
    """Bound and sanitize one reasoning delta for the wire (#643).

    Dangerous control characters are stripped rather than rejected so one
    provider quirk cannot cost every peer the delta; tab, LF and CR survive
    for verbatim reasoning display. Bounding is unchanged.
    """
    if not isinstance(value, str):
        raise RuntimeCodecError(f"wire thought event {name} must be a string")
    cleaned = "".join(
        character
        for character in value
        if ord(character) not in _THOUGHT_CONTROL_CHARS
    )
    return cleaned[: events.MAX_THOUGHT_CHARS]


def _wire_tool_inputs(value: Any) -> str:
    if not isinstance(value, str):
        return ""
    clean = "".join(
        character
        for character in value
        if ord(character) >= 0x20 and ord(character) != 0x7F
    )
    return clean[:MAX_TOOL_INPUTS_CHARS]


def _wire_tool_diff(value: Any) -> str:
    if not isinstance(value, str):
        return ""
    clean = "".join(
        character
        for character in value
        if ord(character) not in _THOUGHT_CONTROL_CHARS
    )
    return clean[:MAX_TOOL_DIFF_CHARS]


def _closed_body(
    message: ProtocolMessage,
    *,
    allowed: frozenset[str],
    required: frozenset[str] = frozenset(),
) -> dict[str, Any]:
    body = message.body
    if body is None:
        if required:
            raise RuntimeCodecError(f"{message.type} requires a body")
        return {}
    if not isinstance(body, dict):
        raise RuntimeCodecError(f"{message.type} body must be an object")
    unknown = set(body) - allowed
    if unknown:
        raise RuntimeCodecError(f"{message.type} body contains unknown fields")
    missing = required - set(body)
    if missing:
        raise RuntimeCodecError(f"{message.type} body is missing required fields")
    return body


def _context_ids(value: Any) -> tuple[str, ...]:
    if value is None:
        return ()
    if not isinstance(value, list):
        raise RuntimeCodecError("turn.submit context_ids must be a list")
    result: list[str] = []
    for item in value:
        if not isinstance(item, str) or not item or item.strip() != item:
            raise RuntimeCodecError("turn.submit context_ids must contain non-empty canonical strings")
        result.append(item)
    return tuple(result)


def command_from_message(
    message: ProtocolMessage,
    payloads: Sequence[bytes] = (),
) -> RuntimeCommand:
    """Map one executable ZARA/1 request onto the existing runtime command API."""

    if not isinstance(message, ProtocolMessage):
        raise RuntimeCodecError("runtime command codec requires ProtocolMessage")

    if message.type == "import.upload.begin":
        body = _closed_body(
            message,
            allowed=frozenset({"name", "size_bytes", "upload_id"}),
            required=frozenset({"name", "size_bytes", "upload_id"}),
        )
        try:
            return ImportUploadBegin(
                request_id=message.id,
                upload_id=body["upload_id"],
                name=body["name"],
                size_bytes=body["size_bytes"],
            )
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(str(error)) from None

    if message.type == "import.upload.chunk":
        _closed_body(message, allowed=frozenset())
        if message.stream_id is None or message.seq is None:
            raise RuntimeCodecError("import.upload.chunk requires stream correlation")
        if len(payloads) != 1 or not isinstance(payloads[0], bytes) or not payloads[0]:
            raise RuntimeCodecError("import.upload.chunk requires exactly one payload frame")
        try:
            return ImportUploadChunk(
                request_id=message.id,
                upload_id=message.stream_id,
                seq=message.seq,
                payload=payloads[0],
            )
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(str(error)) from None

    if message.type == "import.upload.commit":
        body = _closed_body(
            message,
            allowed=frozenset({"sha256", "upload_id"}),
            required=frozenset({"sha256", "upload_id"}),
        )
        try:
            return ImportUploadCommit(
                request_id=message.id,
                upload_id=body["upload_id"],
                sha256=body["sha256"],
            )
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(str(error)) from None

    if message.type == "import.upload.cancel":
        body = _closed_body(
            message,
            allowed=frozenset({"upload_id"}),
            required=frozenset({"upload_id"}),
        )
        try:
            return ImportUploadCancel(request_id=message.id, upload_id=body["upload_id"])
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(str(error)) from None

    if message.type == "import.run":
        body = _closed_body(
            message,
            allowed=frozenset({"consent", "dry_run", "exclude_conversation_ids", "provider", "upload_id"}),
            required=frozenset({"consent", "dry_run", "exclude_conversation_ids", "provider", "upload_id"}),
        )
        exclusions = body["exclude_conversation_ids"]
        if not isinstance(exclusions, list):
            raise RuntimeCodecError("import.run exclude_conversation_ids must be a proper list")
        try:
            return ImportRun(
                request_id=message.id,
                upload_id=body["upload_id"],
                provider=body["provider"],
                dry_run=body["dry_run"],
                consent=body["consent"],
                exclude_conversation_ids=tuple(exclusions),
            )
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(str(error)) from None

    if message.type == "import.forget":
        body = _closed_body(
            message,
            allowed=frozenset({"consent", "source", "channel_id"}),
            required=frozenset({"consent", "source"}),
        )
        try:
            return ImportForget(
                request_id=message.id,
                source=body["source"],
                channel_id=body.get("channel_id", ""),
                consent=body["consent"],
            )
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(str(error)) from None

    if message.type == "turn.submit":
        body = _closed_body(
            message,
            allowed=frozenset({"text", "context_ids", "regenerate_of_turn"}),
            required=frozenset({"text"}),
        )
        text = body["text"]
        if not isinstance(text, str) or not text.strip():
            raise RuntimeCodecError("turn.submit text must be a non-empty string")
        regenerate_of_turn = body.get("regenerate_of_turn")
        if regenerate_of_turn is not None and (
            not isinstance(regenerate_of_turn, str) or not regenerate_of_turn.strip()
        ):
            raise RuntimeCodecError(
                "turn.submit regenerate_of_turn must be a non-empty string when present"
            )
        return SubmitTurn(
            request_id=message.id,
            text=text,
            conversation_id=message.conversation_id,
            context_ids=_context_ids(body.get("context_ids")),
            regenerate_of_turn=regenerate_of_turn,
        )

    if message.type == "context.usage":
        _closed_body(message, allowed=frozenset())
        if message.conversation_id is not None and (
            not isinstance(message.conversation_id, str) or not message.conversation_id.strip()
        ):
            raise RuntimeCodecError("context.usage conversation_id must be a non-empty string")
        return FetchContextUsage(request_id=message.id, conversation_id=message.conversation_id)

    if message.type == "context.compact":
        _closed_body(message, allowed=frozenset())
        if not isinstance(message.conversation_id, str) or not message.conversation_id.strip():
            raise RuntimeCodecError("context.compact requires a non-empty conversation_id")
        return CompactContext(request_id=message.id, conversation_id=message.conversation_id)

    if message.type == "context.compaction":
        body = _closed_body(
            message,
            allowed=frozenset({"auto_compact"}),
            required=frozenset({"auto_compact"}),
        )
        enabled = body["auto_compact"]
        if type(enabled) is not bool:
            raise RuntimeCodecError("context.compaction auto_compact must be boolean")
        return SetContextAutoCompact(request_id=message.id, enabled=enabled)

    if message.type == "turn.cancel":
        _closed_body(message, allowed=frozenset())
        if not isinstance(message.turn_id, str) or not message.turn_id:
            raise RuntimeCodecError("turn.cancel requires turn_id")
        return CancelTurn(request_id=message.id, turn_id=message.turn_id)

    if message.type in {"context.text.acquire", "context.text.revoke"}:
        from zara.context import ContextSensitivity

        acquire = message.type == "context.text.acquire"
        fields = frozenset({"text", "display_name", "sensitivity"} if acquire else {"context_id"})
        body = _closed_body(message, allowed=fields, required=fields)
        try:
            if acquire:
                return AcquireTextContext(
                    request_id=message.id, conversation_id=message.conversation_id,
                    text=body["text"], display_name=body["display_name"],
                    sensitivity=ContextSensitivity(body["sensitivity"]),
                )
            return RevokeTextContext(
                request_id=message.id, conversation_id=message.conversation_id,
                context_id=body["context_id"],
            )
        except (TypeError, ValueError):
            raise RuntimeCodecError("invalid context command") from None

    if message.type in {"tool.approve", "tool.reject"}:
        allowed = frozenset({"tool_run_id"})
        if message.type == "tool.reject":
            allowed = frozenset({"tool_run_id", "reason"})
        body = _closed_body(
            message,
            allowed=allowed,
            required=frozenset({"tool_run_id"}),
        )
        tool_run_id = body["tool_run_id"]
        if not isinstance(tool_run_id, str) or not tool_run_id:
            raise RuntimeCodecError(f"{message.type} tool_run_id must be a non-empty string")
        if message.type == "tool.approve":
            return ApproveTool(request_id=message.id, tool_run_id=tool_run_id)
        reason = body.get("reason", "")
        if not isinstance(reason, str):
            raise RuntimeCodecError("tool.reject reason must be a string")
        return RejectTool(
            request_id=message.id,
            tool_run_id=tool_run_id,
            reason=reason,
        )

    if message.type == "approval.policy":
        conversation_id = message.conversation_id
        if not isinstance(conversation_id, str) or not conversation_id:
            raise RuntimeCodecError("approval.policy conversation_id must be a non-empty string")
        body = _closed_body(message, allowed=frozenset({"policy"}))
        policy = body.get("policy")
        if policy is None:
            return FetchChatApprovalPolicy(
                request_id=message.id,
                conversation_id=conversation_id,
            )
        if policy not in ("ask", "allow_all"):
            raise RuntimeCodecError("approval.policy policy must be ask or allow_all")
        return SetChatApprovalPolicy(
            request_id=message.id,
            conversation_id=conversation_id,
            policy=policy,
        )

    if message.type == "approval.always":
        conversation_id = message.conversation_id
        if not isinstance(conversation_id, str) or not conversation_id:
            raise RuntimeCodecError("approval.always conversation_id must be a non-empty string")
        body = _closed_body(
            message,
            allowed=frozenset({"tool_name", "tool_run_id"}),
            required=frozenset({"tool_name"}),
        )
        tool_name = body["tool_name"]
        tool_run_id = body.get("tool_run_id")
        if not isinstance(tool_name, str) or not tool_name:
            raise RuntimeCodecError("approval.always tool_name must be a non-empty string")
        if tool_run_id is not None and (not isinstance(tool_run_id, str) or not tool_run_id):
            raise RuntimeCodecError("approval.always tool_run_id must be a non-empty string")
        return AllowToolAlways(
            request_id=message.id,
            conversation_id=conversation_id,
            tool_name=tool_name,
            tool_run_id=tool_run_id,
        )

    if message.type == "approval.always.clear":
        conversation_id = message.conversation_id
        if not isinstance(conversation_id, str) or not conversation_id:
            raise RuntimeCodecError("approval.always.clear conversation_id must be a non-empty string")
        body = _closed_body(message, allowed=frozenset({"tool_name"}), required=frozenset({"tool_name"}))
        tool_name = body["tool_name"]
        if not isinstance(tool_name, str) or not tool_name.strip():
            raise RuntimeCodecError("approval.always.clear tool_name must be a non-empty string")
        return ClearToolAlways(
            request_id=message.id,
            conversation_id=conversation_id,
            tool_name=tool_name,
        )

    if message.type == "file.access":
        conversation_id = message.conversation_id
        if not isinstance(conversation_id, str) or not conversation_id:
            raise RuntimeCodecError("file.access conversation_id must be a non-empty string")
        body = _closed_body(message, allowed=frozenset({"mode"}))
        mode = body.get("mode")
        if mode is None:
            return FetchFileAccess(request_id=message.id, conversation_id=conversation_id)
        if not isinstance(mode, str) or mode not in ("readonly", "ask", "sandbox", "full"):
            raise RuntimeCodecError("file.access mode must be one of readonly, ask, sandbox, full")
        return SetFileAccess(
            request_id=message.id,
            conversation_id=conversation_id,
            mode=mode,
        )

    if message.type == "approval.inputs":
        body = _closed_body(message, allowed=frozenset({"tool_run_id"}), required=frozenset({"tool_run_id"}))
        tool_run_id = body["tool_run_id"]
        if not isinstance(tool_run_id, str) or not tool_run_id:
            raise RuntimeCodecError("approval.inputs tool_run_id must be a non-empty string")
        return FetchApprovalInputs(request_id=message.id, tool_run_id=tool_run_id)

    if message.type == "prolog.query":
        body = _closed_body(
            message,
            allowed=frozenset({"goal", "max_solutions"}),
            required=frozenset({"goal", "max_solutions"}),
        )
        try:
            return RunPrologQuery(
                request_id=message.id,
                goal=body["goal"],
                max_solutions=body["max_solutions"],
            )
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(str(error)) from error

    if message.type == "provider.catalog":
        _closed_body(message, allowed=frozenset())
        return RequestProviderCatalog(request_id=message.id)

    if message.type == "provider.select":
        body = _closed_body(
            message,
            allowed=frozenset({"model", "provider"}),
            required=frozenset({"provider"}),
        )
        try:
            return SelectProvider(
                request_id=message.id,
                provider=body["provider"],
                model=body.get("model"),
            )
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(str(error)) from None

    if message.type == "conversation.pin":
        conversation_id = message.conversation_id
        if not isinstance(conversation_id, str) or not conversation_id.strip():
            raise RuntimeCodecError("conversation.pin conversation_id must be a non-empty string")
        body = _closed_body(
            message,
            allowed=frozenset({"model", "provider"}),
            required=frozenset({"provider"}),
        )
        try:
            return PinConversation(
                request_id=message.id,
                conversation_id=conversation_id,
                provider=body["provider"],
                model=body.get("model"),
            )
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(str(error)) from None

    if message.type == "conversation.pin.fetch":
        conversation_id = message.conversation_id
        if not isinstance(conversation_id, str) or not conversation_id.strip():
            raise RuntimeCodecError("conversation.pin.fetch conversation_id must be a non-empty string")
        _closed_body(message, allowed=frozenset())
        return RequestConversationPin(request_id=message.id, conversation_id=conversation_id)

    if message.type == "conversation.skills":
        conversation_id = message.conversation_id
        if not isinstance(conversation_id, str) or not conversation_id.strip():
            raise RuntimeCodecError("conversation.skills conversation_id must be a non-empty string")
        body = _closed_body(message, allowed=frozenset({"skills"}))
        raw_skills = body.get("skills")
        if raw_skills is None:
            skills = None
        else:
            if not isinstance(raw_skills, list) or not raw_skills:
                raise RuntimeCodecError("conversation.skills skills must be a non-empty list or absent")
            if not all(isinstance(name, str) for name in raw_skills):
                raise RuntimeCodecError("conversation.skills entries must be strings")
            skills = tuple(raw_skills)
        try:
            return SetConversationSkills(
                request_id=message.id,
                conversation_id=conversation_id,
                skills=skills,
            )
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(str(error)) from None

    if message.type == "skill.catalog":
        _closed_body(message, allowed=frozenset())
        return RequestSkillCatalog(request_id=message.id)

    if message.type == "plugin.catalog":
        from zara.plugins.catalog import PluginCatalogHealth

        body = _closed_body(message, allowed=frozenset({"health"}))
        health = body.get("health")
        if health is None:
            return RequestPluginCatalog(request_id=message.id)
        if not isinstance(health, str) or health not in {item.value for item in PluginCatalogHealth}:
            raise RuntimeCodecError("plugin.catalog health filter is invalid")
        return RequestPluginCatalog(
            request_id=message.id,
            health=PluginCatalogHealth(health),
        )

    if message.type == "chats.list":
        body = _closed_body(message, allowed=frozenset({"device_id"}))
        device_id = body.get("device_id")
        if device_id is not None and (
            not isinstance(device_id, str) or not device_id.strip()
        ):
            raise RuntimeCodecError("chats.list device_id must be a non-empty string")
        return ListPeerChats(request_id=message.id, device_id=device_id)

    if message.type == "chats.read":
        body = _closed_body(
            message,
            allowed=frozenset({"conversation_id"}),
            required=frozenset({"conversation_id"}),
        )
        conversation_id = body["conversation_id"]
        if not isinstance(conversation_id, str) or not conversation_id.strip():
            raise RuntimeCodecError("chats.read conversation_id must be a non-empty string")
        if len(conversation_id.encode("utf-8")) > 128:
            raise RuntimeCodecError("chats.read conversation_id exceeds the byte limit")
        return ReadPeerChat(request_id=message.id, conversation_id=conversation_id)

    raise RuntimeCodecError("unsupported runtime command message")


def runtime_event_to_message(
    envelope: EventEnvelope,
    *,
    message_id: str,
    timestamp_ns: int,
    negotiated_version: int,
) -> ProtocolMessage:
    """Encode one explicitly supported RuntimeEvent as a ZARA/1 event.

    ``negotiated_version`` is the hello-negotiated protocol version of the
    destination connection; post-v2 unsolicited vocabulary (failure
    ``reason``, tool ``result``) is emitted only to v3 peers and post-v3
    vocabulary (tool ``inputs``/``diff`` previews, ``assistant.thought``
    deltas) only to v4 peers, so older clients never receive fields their
    strict codec rejects (#639, #643).
    """

    if not isinstance(envelope, EventEnvelope):
        raise RuntimeCodecError("runtime event codec requires EventEnvelope")
    if (
        type(negotiated_version) is not int
        or negotiated_version not in SUPPORTED_PROTOCOL_VERSIONS
    ):
        raise RuntimeCodecError(
            f"unsupported negotiated protocol version: {negotiated_version!r}"
        )

    event = envelope.event
    message_type: str
    body: dict[str, Any]
    stream_id = None
    trace_id = None
    carry_post_v2_vocabulary = negotiated_version >= POST_V2_PROTOCOL_VERSION
    carry_post_v3_vocabulary = negotiated_version >= POST_V3_PROTOCOL_VERSION

    if type(event) is events.TurnStarted:
        message_type, body = "turn.started", {}
    elif type(event) is events.TurnCancelled:
        message_type, body = "turn.cancelled", {"reason": event.reason}
    elif type(event) is events.AgentCompleted:
        message_type, body = "turn.completed", {"success": event.success}
    elif type(event) in {events.AgentFailed, events.TurnFailed}:
        body = {"success": False}
        if carry_post_v2_vocabulary and event.reason:
            body["reason"] = event.reason
        message_type = "turn.completed"
    elif type(event) is events.TurnDegraded:
        # #656: turn.degraded is post-v2 vocabulary — a v2 floor peer's
        # strict codec rejects unknown types, so it never leaves for them
        # (the transport skips the encode error); v3 peers get the bounded
        # {reason} body.
        if not carry_post_v2_vocabulary:
            raise RuntimeCodecError("turn.degraded requires protocol v3")
        message_type, body = "turn.degraded", {"reason": event.reason}
    elif type(event) is events.AssistantStarted:
        message_type, body = "assistant.started", {}
    elif type(event) is events.AssistantDelta:
        message_type, body = "assistant.delta", {"text": event.text}
    elif type(event) is events.ReasoningDelta:
        # #643: assistant.thought is post-v2 vocabulary — a v2 floor peer's
        # strict codec rejects unknown types, so it never leaves for them
        # (the transport skips the encode error) and v3 peers get the
        # bounded {text} delta.
        if not carry_post_v2_vocabulary:
            raise RuntimeCodecError("assistant.thought requires protocol v3")
        message_type, body = "assistant.thought", {
            "text": _wire_thought_text("text", event.text)
        }
    elif type(event) in {events.ReasoningStarted, events.ReasoningCompleted}:
        raise RuntimeCodecError("reasoning lifecycle boundaries stay in process")
    elif type(event) is events.AssistantComplete:
        message_type, body = "assistant.completed", {
            "text": event.text,
            "success": event.success,
        }
    elif type(event) is events.AudioOutputStarted:
        message_type, body = "audio.output.start", {
            "codec": "pcm_s16le",
            "sample_rate": int(event.sample_rate),
            "channels": int(event.channels),
        }
        stream_id = event.stream_id
    elif type(event) is events.AudioOutputChunk:
        message_type, body = "audio.output.chunk", None
        stream_id = event.stream_id
    elif type(event) is events.AudioOutputFinished:
        message_type, body = "audio.output.done", None
        stream_id = event.stream_id
    elif type(event) is events.ResponseText:
        message_type, body = "assistant.response", {
            "text": event.text,
            "truncated": event.truncated,
        }
    elif type(event) is events.VoiceSpeechStarted:
        message_type, body = "voice.speech.started", {
            "pre_speech_samples": event.pre_speech_samples,
        }
        stream_id, trace_id = event.stream_id, event.trace_id
    elif type(event) is events.VoiceTranscriptPartial:
        message_type, body = "voice.transcript.partial", {"text": event.text}
        stream_id, trace_id = event.stream_id, event.trace_id
    elif type(event) is events.VoiceSpeechEnded:
        message_type, body = "voice.speech.ended", {"reason": event.reason}
        stream_id, trace_id = event.stream_id, event.trace_id
    elif type(event) is events.VoiceTranscriptFinal:
        message_type, body = "voice.transcript.final", {"text": event.text}
        stream_id, trace_id = event.stream_id, event.trace_id
    elif type(event) in {
        events.ToolQueued,
        events.ToolStarted,
        events.ToolCompleted,
        events.ToolFailed,
        events.ToolCancelled,
        events.ToolWaitingForUser,
    }:
        if not event.turn_id:
            raise RuntimeCodecError("wire tool event requires turn and tool correlation")
        tool_run_id = _wire_tool_token("tool_run_id", event.tool_run_id, max_bytes=256)
        tool_name = _wire_tool_token("tool_name", event.tool_name, max_bytes=128)
        if _TOOL_NAME_RE.fullmatch(tool_name) is None:
            raise RuntimeCodecError("wire tool event tool_name is invalid")
        body = {
            "tool_run_id": tool_run_id,
            "tool_name": tool_name,
        }
        if type(event) is events.ToolQueued:
            message_type = "tool.queued"
        elif type(event) is events.ToolStarted:
            message_type = "tool.started"
            if carry_post_v3_vocabulary and event.inputs:
                body["inputs"] = _wire_tool_inputs(event.inputs)
        elif type(event) is events.ToolCompleted:
            message_type = "tool.completed"
            if type(event.success) is not bool:
                raise RuntimeCodecError("wire tool event success must be boolean")
            body["success"] = event.success
            if carry_post_v2_vocabulary:
                body["result"] = _wire_tool_result(event.result)
            if carry_post_v3_vocabulary and event.diff:
                body["diff"] = _wire_tool_diff(event.diff)
        elif type(event) is events.ToolFailed:
            message_type = "tool.failed"
            body["reason"] = _wire_tool_text("reason", event.reason)
            if carry_post_v2_vocabulary:
                body["result"] = _wire_tool_result(event.result)
        elif type(event) is events.ToolCancelled:
            message_type = "tool.cancelled"
            body["reason"] = _wire_tool_text("reason", event.reason)
        else:
            message_type = "tool.waiting"
            if event.kind != "approval":
                raise RuntimeCodecError("wire tool event kind must be approval")
            body.update({"kind": event.kind, "prompt": _wire_tool_text("prompt", event.prompt)})
    elif type(event) is events.RuntimeError:
        message_type, body = "runtime.error", {
            "reason": event.reason,
            "fatal": event.fatal,
        }
    elif type(event) is events.RuntimeStopped:
        message_type, body = "runtime.stopped", {"reason": event.reason}
    else:
        raise RuntimeCodecError("unsupported runtime event")

    payload_count = 0
    content_type = None
    seq = envelope.sequence
    if type(event) in (events.AudioOutputStarted, events.AudioOutputFinished):
        seq = None
    elif type(event) is events.AudioOutputChunk:
        payload_count = 1
        content_type = AUDIO_OUTPUT_CONTENT_TYPE

    return ProtocolMessage(
        type=message_type,
        id=message_id,
        timestamp_ns=timestamp_ns,
        payload_count=payload_count,
        content_type=content_type,
        conversation_id=event.conversation_id,
        turn_id=event.turn_id,
        stream_id=stream_id,
        trace_id=trace_id,
        seq=seq,
        body=body,
    )


def context_usage_body(receipt) -> dict[str, Any]:
    """Project a context-usage receipt family onto its closed wire body."""
    snapshot = receipt.snapshot
    body = {
        "used_tokens": int(snapshot.used_tokens),
        "budget_tokens": int(snapshot.budget_tokens),
        "auto_compact": bool(snapshot.auto_compact),
        "auto_compact_threshold_pct": min(
            100, max(0, round(float(snapshot.auto_compact_threshold) * 100))
        ),
        "compaction_supported": bool(snapshot.compaction_supported),
        "active_conversation_id": snapshot.active_conversation_id,
    }
    if isinstance(receipt, ContextCompactedReceipt):
        body["changed"] = bool(receipt.changed)
        body["before_tokens"] = int(receipt.before_tokens)
        body["after_tokens"] = int(receipt.after_tokens)
    return body


MAX_WIRE_CONTEXT_USAGE_TOKENS = 1_000_000_000_000
_CONTEXT_USAGE_SNAPSHOT_FIELDS = frozenset(
    {
        "used_tokens",
        "budget_tokens",
        "auto_compact",
        "auto_compact_threshold_pct",
        "compaction_supported",
        "active_conversation_id",
    }
)
_CONTEXT_USAGE_RESPONSE_EXTRA_FIELDS = frozenset({"changed", "before_tokens", "after_tokens"})


def context_usage_from_wire(body: Any) -> ContextUsageSnapshot:
    """Rebuild a bounded usage snapshot from a validated wire body."""
    if not isinstance(body, dict):
        raise RuntimeCodecError("context usage body must be an object")
    unknown = set(body) - _CONTEXT_USAGE_SNAPSHOT_FIELDS - _CONTEXT_USAGE_RESPONSE_EXTRA_FIELDS
    missing = _CONTEXT_USAGE_SNAPSHOT_FIELDS - set(body)
    if unknown or missing:
        raise RuntimeCodecError("context usage body has invalid fields")
    used = body["used_tokens"]
    budget = body["budget_tokens"]
    auto_compact = body["auto_compact"]
    threshold_pct = body["auto_compact_threshold_pct"]
    compaction_supported = body["compaction_supported"]
    active_conversation_id = body["active_conversation_id"]
    if isinstance(used, bool) or not isinstance(used, int) or not 0 <= used <= MAX_WIRE_CONTEXT_USAGE_TOKENS:
        raise RuntimeCodecError("context usage used_tokens must be a bounded non-negative integer")
    if isinstance(budget, bool) or not isinstance(budget, int) or not 0 <= budget <= MAX_WIRE_CONTEXT_USAGE_TOKENS:
        raise RuntimeCodecError("context usage budget_tokens must be a bounded non-negative integer")
    if type(auto_compact) is not bool or type(compaction_supported) is not bool:
        raise RuntimeCodecError("context usage flags must be boolean")
    if isinstance(threshold_pct, bool) or not isinstance(threshold_pct, int) or not 0 <= threshold_pct <= 100:
        raise RuntimeCodecError("context usage threshold must be a percentage from 0 to 100")
    if not isinstance(active_conversation_id, str):
        raise RuntimeCodecError("context usage active_conversation_id must be a string")
    if len(active_conversation_id.encode("utf-8")) > 128:
        raise RuntimeCodecError("context usage active_conversation_id exceeds the byte limit")
    return ContextUsageSnapshot(
        used_tokens=used,
        budget_tokens=budget,
        auto_compact=auto_compact,
        auto_compact_threshold=threshold_pct / 100.0,
        compaction_supported=compaction_supported,
        active_conversation_id=active_conversation_id,
    )


def project_import_result(result: Any) -> Any:
    """Project a plugin result into the bounded wire shape the android codec accepts.

    The chat-import plugin module is frozen; this daemon-layer projection
    bounds the only unbounded structures in its result shapes (preview
    conversation rows and stored-record id lists) while keeping every count
    and flag verbatim, and guarantees the serialized result fits the android
    decodeReply ceiling (MAX_IMPORT_RESULT_JSON_BYTES)."""
    if isinstance(result, str):
        try:
            result = json.loads(result)
        except ValueError as error:
            raise RuntimeCodecError("import result is not valid JSON") from error
    if not isinstance(result, dict):
        raise RuntimeCodecError("import result must be a JSON object")

    def bound_record_ids(container: dict) -> None:
        record_ids = container.get("record_ids")
        if isinstance(record_ids, list) and len(record_ids) > IMPORT_WIRE_RECORD_IDS:
            container["record_ids"] = list(record_ids[:IMPORT_WIRE_RECORD_IDS])
            container["record_ids_truncated"] = True

    row_cap = IMPORT_WIRE_PREVIEW_ROWS
    id_cap = IMPORT_WIRE_RECORD_IDS
    while True:
        projected = json.loads(json.dumps(result, ensure_ascii=False))
        conversations = projected.get("conversations")
        if isinstance(conversations, list) and len(conversations) > row_cap:
            projected["conversations"] = conversations[:row_cap]
            projected["conversations_truncated"] = True
        for scope in ("personal", "social"):
            nested = projected.get(scope)
            if isinstance(nested, dict):
                bound_record_ids(nested)
        partial = projected.get("partial_state")
        if isinstance(partial, dict):
            for scope in ("personal", "social"):
                nested = partial.get(scope)
                if isinstance(nested, dict):
                    bound_record_ids(nested)
        serialized = json.dumps(projected, ensure_ascii=False, separators=(",", ":"))
        if len(serialized.encode("utf-8")) <= MAX_IMPORT_RESULT_JSON_BYTES:
            return projected
        if row_cap == 0 and id_cap == 0:
            raise RuntimeCodecError("import result exceeds the wire byte limit")
        row_cap //= 2
        id_cap //= 2


def import_receipt_body(receipt) -> dict[str, Any]:
    """Serialize an import receipt into the exact reply body the android codec decodes."""

    if isinstance(receipt, ImportUploadAcceptedReceipt):
        return {"chunk_size": receipt.chunk_size, "upload_id": receipt.upload_id}
    if isinstance(receipt, ImportUploadChunkAcceptedReceipt):
        return {
            "received_bytes": receipt.received_bytes,
            "seq": receipt.seq,
            "upload_id": receipt.upload_id,
        }
    if isinstance(receipt, ImportUploadCommittedReceipt):
        return {
            "received_bytes": receipt.received_bytes,
            "sha256_verified": receipt.sha256_verified,
            "upload_id": receipt.upload_id,
        }
    if isinstance(receipt, ImportUploadCancelledReceipt):
        return {"upload_id": receipt.upload_id}
    if isinstance(receipt, ImportResultReceipt):
        return {"result": project_import_result(receipt.result)}
    raise RuntimeCodecError("import response requires an import receipt")


def plugin_catalog_body(receipt) -> dict[str, Any]:
    """Serialize a PluginCatalogReceipt into a bounded, redacted wire body."""

    from zara.plugins.catalog import PluginCatalogEntry

    if not isinstance(receipt, PluginCatalogReceipt):
        raise RuntimeCodecError("plugin catalog response requires a catalog receipt")

    entries: list[dict[str, Any]] = []
    for entry in receipt.entries[:MAX_WIRE_CATALOG_ENTRIES]:
        if not isinstance(entry, PluginCatalogEntry):
            raise RuntimeCodecError("plugin catalog entries must be catalog entries")
        entries.append(
            {
                "name": _wire_tool_text("name", entry.name),
                "version": _wire_tool_text("version", entry.version),
                "plugin_type": _wire_tool_text("plugin_type", entry.plugin_type),
                "source": _wire_tool_text("source", entry.source),
                "health": entry.health.value,
                "enabled": bool(entry.enabled),
                "capabilities": [
                    _wire_tool_token("capability", name, max_bytes=128)
                    for name in entry.capabilities[:MAX_WIRE_CAPABILITIES]
                ],
                "composable_capabilities": [
                    _wire_tool_token("capability", name, max_bytes=128)
                    for name in entry.composable_capabilities[:MAX_WIRE_CAPABILITIES]
                ],
                "config_key": _wire_tool_text("config_key", entry.config_key),
                "diagnostic": _wire_tool_text("diagnostic", entry.diagnostic),
            }
        )
    return {"entries": entries, "truncated": bool(receipt.truncated)}


def plugin_catalog_entries_from_wire(body: dict[str, Any]) -> tuple:
    """Decode a plugin.catalog.completed body back into typed catalog entries."""

    from zara.plugins.catalog import PluginCatalogEntry, PluginCatalogHealth

    raw_entries = body.get("entries")
    if not isinstance(raw_entries, list):
        raise RuntimeCodecError("plugin catalog response requires an entries list")
    decoded: list[PluginCatalogEntry] = []
    for raw in raw_entries[:MAX_WIRE_CATALOG_ENTRIES]:
        if not isinstance(raw, dict):
            raise RuntimeCodecError("plugin catalog entry must be an object")
        try:
            decoded.append(
                PluginCatalogEntry(
                    name=_wire_tool_text("name", raw["name"]),
                    version=_wire_tool_text("version", raw.get("version", "")),
                    plugin_type=_wire_tool_text("plugin_type", raw.get("plugin_type", "service")),
                    source=_wire_tool_text("source", raw.get("source", "user")),
                    health=PluginCatalogHealth(raw["health"]),
                    enabled=bool(raw.get("enabled", False)),
                    capabilities=tuple(
                        _wire_tool_token("capability", name, max_bytes=128)
                        for name in raw.get("capabilities", ())
                    ),
                    composable_capabilities=tuple(
                        _wire_tool_token("capability", name, max_bytes=128)
                        for name in raw.get("composable_capabilities", ())
                    ),
                    config_key=_wire_tool_text("config_key", raw.get("config_key", "")),
                    diagnostic=_wire_tool_text("diagnostic", raw.get("diagnostic", "")),
                )
            )
        except KeyError as error:
            raise RuntimeCodecError(f"plugin catalog entry is missing {error}") from error
        except ValueError as error:
            raise RuntimeCodecError(f"plugin catalog entry is invalid: {error}") from error
    return tuple(decoded)


def provider_selection_body(receipt) -> dict[str, Any]:
    """Serialize a ProviderSelectionReceipt into a bounded wire body."""
    from zara.runtime.commands import ProviderSelectionReceipt

    if not isinstance(receipt, ProviderSelectionReceipt):
        raise RuntimeCodecError("provider response requires a provider selection receipt")
    error = receipt.error or ""
    if len(error.encode("utf-8")) > 256:
        error = error.encode("utf-8")[:256].decode("utf-8", errors="ignore")
    return {
        "provider": receipt.provider,
        "model": receipt.model,
        "applied": bool(receipt.applied),
        "error": error,
    }


def provider_catalog_body(receipt) -> dict[str, Any]:
    """Serialize a ProviderCatalogReceipt into a bounded, redacted wire body."""
    from zara.llm import ProviderCatalogEntry
    from zara.runtime.commands import ProviderCatalogReceipt

    if not isinstance(receipt, ProviderCatalogReceipt):
        raise RuntimeCodecError("provider catalog response requires a catalog receipt")

    providers: list[dict[str, Any]] = []
    for entry in receipt.providers[:MAX_WIRE_PROVIDER_ENTRIES]:
        if not isinstance(entry, ProviderCatalogEntry):
            raise RuntimeCodecError("provider catalog entries must be catalog entries")
        providers.append(
            {
                "id": _wire_tool_token("provider id", entry.id, max_bytes=64),
                "requires_key": bool(entry.requires_key),
                "models": [
                    _wire_provider_model(model)
                    for model in entry.models[:MAX_WIRE_PROVIDER_MODELS]
                ],
            }
        )
    active = None
    if receipt.active_provider is not None:
        active = {
            "provider": _wire_tool_token("active provider", receipt.active_provider, max_bytes=64),
            "model": _wire_provider_model(receipt.active_model or ""),
        }
    return {"providers": providers, "active": active}


def _wire_provider_model(value: Any) -> str:
    if not isinstance(value, str):
        return ""
    if any(ord(character) < 0x20 or ord(character) == 0x7F for character in value):
        return ""
    return value[:128]


def provider_catalog_entries_from_wire(body: dict[str, Any]) -> tuple:
    """Decode a provider.catalog.completed body back into typed catalog entries."""
    from zara.llm import ProviderCatalogEntry

    raw_entries = body.get("providers")
    if not isinstance(raw_entries, list):
        raise RuntimeCodecError("provider catalog response requires a providers list")
    decoded: list[ProviderCatalogEntry] = []
    for raw in raw_entries[:MAX_WIRE_PROVIDER_ENTRIES]:
        if not isinstance(raw, dict):
            raise RuntimeCodecError("provider catalog entry must be an object")
        try:
            models = raw["models"]
            if not isinstance(models, tuple):
                models = tuple(models)
            decoded.append(
                ProviderCatalogEntry(
                    id=_wire_tool_token("provider id", raw["id"], max_bytes=64),
                    requires_key=bool(raw["requires_key"]),
                    models=tuple(
                        _wire_provider_model(model) for model in models[:MAX_WIRE_PROVIDER_MODELS]
                    ),
                )
            )
        except KeyError as error:
            raise RuntimeCodecError(f"provider catalog entry is missing {error}") from error
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(f"provider catalog entry is invalid: {error}") from error
    return tuple(decoded)


def chat_list_body(receipt) -> dict[str, Any]:
    """Serialize a ChatListReceipt into a bounded wire body."""

    from zara.chat_records import ChatSummary

    if not isinstance(receipt, ChatListReceipt):
        raise RuntimeCodecError("chat list response requires a chat list receipt")
    chats = []
    for summary in receipt.chats[:MAX_WIRE_CATALOG_ENTRIES]:
        if not isinstance(summary, ChatSummary):
            raise RuntimeCodecError("chat list entries must be chat summaries")
        chats.append(chat_summary_entry(summary))
    return {"chats": chats, "truncated": bool(receipt.truncated)}


def chat_summary_entry(summary) -> dict[str, Any]:
    return {
        "conversation_id": _wire_tool_text("conversation_id", summary.conversation_id),
        "title": _wire_tool_text("title", summary.title),
        "principal_id": _wire_tool_text("principal_id", summary.principal_id),
        "device_id": _wire_tool_text("device_id", summary.device_id),
        "started_at": _wire_tool_text("started_at", summary.started_at),
        "updated_at": _wire_tool_text("updated_at", summary.updated_at),
        "message_count": int(summary.message_count),
    }


def chat_record_body(receipt) -> dict[str, Any]:
    """Serialize a ChatRecordReceipt into a bounded wire body."""

    from zara.chat_records import ChatRecord

    if not isinstance(receipt, ChatRecordReceipt):
        raise RuntimeCodecError("chat record response requires a chat record receipt")
    record = receipt.record
    if not isinstance(record, ChatRecord):
        raise RuntimeCodecError("chat record response requires a chat record")
    body = chat_summary_entry(record)
    body["messages"] = [
        {
            "role": _wire_tool_text("role", message.role),
            "text": _wire_tool_text("text", message.text),
            "timestamp": _wire_tool_text("timestamp", message.timestamp),
        }
        for message in record.messages
    ]
    return {"chat": body}


def chat_list_from_wire(body: dict[str, Any]) -> tuple:
    """Decode a chats.list.completed body back into typed chat summaries."""

    from zara.chat_records import ChatSummary

    raw_chats = body.get("chats")
    if not isinstance(raw_chats, list):
        raise RuntimeCodecError("chat list response requires a chats list")
    decoded = []
    for raw in raw_chats[:MAX_WIRE_CATALOG_ENTRIES]:
        if not isinstance(raw, dict):
            raise RuntimeCodecError("chat summary must be an object")
        try:
            decoded.append(
                ChatSummary(
                    conversation_id=raw["conversation_id"],
                    title=raw.get("title", ""),
                    principal_id=raw.get("principal_id", ""),
                    device_id=raw.get("device_id", ""),
                    started_at=raw.get("started_at", ""),
                    updated_at=raw.get("updated_at", ""),
                    message_count=int(raw.get("message_count", 0)),
                )
            )
        except KeyError as error:
            raise RuntimeCodecError(f"chat summary is missing {error}") from error
        except (TypeError, ValueError) as error:
            raise RuntimeCodecError(f"chat summary is invalid: {error}") from error
    return tuple(decoded)


def chat_record_from_wire(body: dict[str, Any]) -> object:
    """Decode a chats.read.completed body back into a typed chat record."""

    from zara.chat_records import ChatMessage, ChatRecord

    raw = body.get("chat")
    if not isinstance(raw, dict):
        raise RuntimeCodecError("chat record response requires a chat object")
    try:
        messages = tuple(
            ChatMessage(
                role=message["role"],
                text=message["text"],
                timestamp=message["timestamp"],
            )
            for message in raw.get("messages", ())
        )
        return ChatRecord(
            conversation_id=raw["conversation_id"],
            title=raw.get("title", ""),
            principal_id=raw.get("principal_id", ""),
            device_id=raw.get("device_id", ""),
            started_at=raw.get("started_at", ""),
            updated_at=raw.get("updated_at", ""),
            messages=messages,
        )
    except KeyError as error:
        raise RuntimeCodecError(f"chat record is missing {error}") from error
    except (TypeError, ValueError) as error:
        raise RuntimeCodecError(f"chat record is invalid: {error}") from error


def protocol_error_from_exception(
    error: BaseException,
    *,
    message_id: str,
    timestamp_ns: int,
    reply_to: str | None = None,
) -> ProtocolMessage:
    """Convert an internal exception to a deliberately content-free wire error."""

    if not isinstance(error, BaseException):
        raise TypeError("error must be an exception")
    return ProtocolMessage(
        type="protocol.error",
        id=message_id,
        reply_to=reply_to,
        timestamp_ns=timestamp_ns,
        payload_count=0,
        body={
            "code": "internal_error",
            "message": "internal server error",
            "retryable": False,
        },
    )


__all__ = [
    "RuntimeCodecError",
    "command_from_message",
    "import_receipt_body",
    "plugin_catalog_body",
    "plugin_catalog_entries_from_wire",
    "provider_catalog_body",
    "provider_catalog_entries_from_wire",
    "provider_selection_body",
    "conversation_pinned_body",
    "conversation_pinned_from_wire",
    "conversation_pin_body",
    "conversation_pin_from_wire",
    "skills_receipt_body",
    "skills_receipt_from_wire",
    "skill_catalog_body",
    "skill_catalog_from_wire",
    "project_import_result",
    "protocol_error_from_exception",
    "runtime_event_to_message",
]
