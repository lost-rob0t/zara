"""ZARA/1 wire surface for per-chat pinning and skill selection (spp6).

The desktop settings pages drive PinConversation / SetConversationSkills /
RequestSkillCatalog in-process; Android is a remote client, so the same
commands must ride the ZARA/1 text protocol with bounded, closed bodies and
typed receipts on both platforms.
"""

from __future__ import annotations

import pytest

from zara.protocol import ProtocolMessage
from zara.protocol_runtime import (
    RuntimeCodecError,
    command_from_message,
    conversation_pin_body,
    conversation_pin_from_wire,
    conversation_pinned_body,
    conversation_pinned_from_wire,
    skills_receipt_body,
    skills_receipt_from_wire,
    skill_catalog_body,
    skill_catalog_from_wire,
)
from zara.runtime.commands import (
    PinConversationReceipt,
    ConversationPinReceipt,
    PinConversationReceipt,
    ConversationSkillsReceipt,
    PinConversation,
    RequestConversationPin,
    RequestSkillCatalog,
    SetConversationSkills,
    SkillCatalogEntry,
    SkillCatalogReceipt,
)


def protocol_message(message_type, body=None, conversation_id=None):
    return ProtocolMessage(
        type=message_type,
        id="req-spp6",
        timestamp_ns=1_000,
        payload_count=0,
        session_id="sess-spp6",
        conversation_id=conversation_id,
        body=body,
    )


# --- command decode ---------------------------------------------------------


def test_conversation_pin_decodes_with_envelope_conversation_id():
    command = command_from_message(
        protocol_message(
            "conversation.pin",
            body={"provider": "anthropic", "model": "claude-x"},
            conversation_id="conv-1",
        )
    )
    assert isinstance(command, PinConversation)
    assert command.conversation_id == "conv-1"
    assert command.provider == "anthropic"
    assert command.model == "claude-x"


def test_conversation_pin_rejects_missing_conversation_and_closed_body():
    with pytest.raises(RuntimeCodecError):
        command_from_message(protocol_message("conversation.pin", body={"provider": "anthropic"}))
    with pytest.raises(RuntimeCodecError):
        command_from_message(
            protocol_message(
                "conversation.pin",
                body={"provider": "anthropic", "extra": 1},
                conversation_id="conv-1",
            )
        )


def test_conversation_pin_fetch_decodes():
    command = command_from_message(
        protocol_message("conversation.pin.fetch", conversation_id="conv-1")
    )
    assert isinstance(command, RequestConversationPin)
    assert command.conversation_id == "conv-1"


def test_conversation_skills_decodes_pinned_and_inherit():
    pinned = command_from_message(
        protocol_message(
            "conversation.skills",
            body={"skills": ["research", "coding"]},
            conversation_id="conv-1",
        )
    )
    assert isinstance(pinned, SetConversationSkills)
    assert pinned.skills == ("research", "coding")

    inherit = command_from_message(
        protocol_message("conversation.skills", conversation_id="conv-1")
    )
    assert isinstance(inherit, SetConversationSkills)
    assert inherit.skills is None


def test_conversation_skills_rejects_invalid_selection():
    with pytest.raises(RuntimeCodecError):
        command_from_message(
            protocol_message(
                "conversation.skills",
                body={"skills": []},
                conversation_id="conv-1",
            )
        )
    with pytest.raises(RuntimeCodecError):
        command_from_message(
            protocol_message(
                "conversation.skills",
                body={"skills": ["dup", "dup"]},
                conversation_id="conv-1",
            )
        )


def test_skill_catalog_decodes():
    command = command_from_message(protocol_message("skill.catalog"))
    assert isinstance(command, RequestSkillCatalog)


# --- receipt bodies ---------------------------------------------------------


def pin_receipt():
    return PinConversationReceipt(
        request_id="req-spp6",
        conversation_id="conv-1",
        provider="anthropic",
        model="claude-x",
        endpoint="https://api.example.com",
        key_source="env:ANTHROPIC_API_KEY",
        applied=True,
        error="",
    )


def test_conversation_pinned_body_round_trips():
    body = conversation_pinned_body(pin_receipt())
    assert body == {
        "conversation_id": "conv-1",
        "provider": "anthropic",
        "model": "claude-x",
        "endpoint": "https://api.example.com",
        "key_source": "env:ANTHROPIC_API_KEY",
        "applied": True,
        "error": "",
    }
    decoded = conversation_pinned_from_wire(body, request_id="req-spp6")
    assert decoded == pin_receipt()


def test_conversation_pinned_body_requires_receipt_type():
    with pytest.raises(RuntimeCodecError):
        conversation_pinned_body(ConversationPinReceipt(request_id="req-spp6"))


def test_conversation_pin_snapshot_body_round_trips():
    receipt = ConversationPinReceipt(
        request_id="req-spp6",
        conversation_id="conv-1",
        provider="openai",
        model="gpt-x",
        endpoint="https://api.openai.com/v1",
        key_source="config",
    )
    body = conversation_pin_body(receipt)
    assert body["conversation_id"] == "conv-1"
    assert body["endpoint"] == "https://api.openai.com/v1"
    assert conversation_pin_from_wire(body, request_id="req-spp6") == receipt


def test_skills_receipt_body_round_trips_pinned_and_inherit():
    receipt = ConversationSkillsReceipt(
        request_id="req-spp6",
        conversation_id="conv-1",
        skills=("research",),
        applied=True,
        error="",
    )
    body = skills_receipt_body(receipt)
    assert body == {
        "conversation_id": "conv-1",
        "skills": ["research"],
        "applied": True,
        "error": "",
    }
    assert skills_receipt_from_wire(body, request_id="req-spp6") == receipt

    inherit = ConversationSkillsReceipt(request_id="req-spp6", conversation_id="conv-1", skills=(), applied=True)
    assert skills_receipt_body(inherit)["skills"] == []
    assert skills_receipt_from_wire(skills_receipt_body(inherit), request_id="req-spp6") == inherit


def test_skill_catalog_body_round_trips():
    receipt = SkillCatalogReceipt(
        request_id="req-spp6",
        skills=(
            SkillCatalogEntry(name="research", description="deep research"),
            SkillCatalogEntry(name="coding", description=""),
        )
    )
    body = skill_catalog_body(receipt)
    assert body == {
        "skills": [
            {"name": "research", "description": "deep research"},
            {"name": "coding", "description": ""},
        ]
    }
    assert skill_catalog_from_wire(body, request_id="req-spp6") == receipt


def test_skill_catalog_body_rejects_foreign_entries():
    with pytest.raises(RuntimeCodecError):
        skill_catalog_body(SkillCatalogReceipt(request_id="req-spp6", skills=({"name": "x"},)))


# --- protocol validation + capability mapping -------------------------------


def test_protocol_accepts_new_pin_and_skill_types():
    from zara.protocol import encode_message

    def validate_message(message):
        encode_message(message)

    validate_message(
        protocol_message(
            "conversation.pin",
            body={"provider": "anthropic", "model": "claude-x"},
            conversation_id="conv-1",
        )
    )
    validate_message(protocol_message("conversation.pin.fetch", conversation_id="conv-1"))
    validate_message(
        protocol_message(
            "conversation.skills",
            body={"skills": ["research"]},
            conversation_id="conv-1",
        )
    )
    validate_message(protocol_message("skill.catalog"))


def test_capability_mapping_covers_pin_and_skill_commands():
    from zara.security_gateway import SecureZaraZmqGateway as SecurityGateway

    for message_type in (
        "conversation.pin",
        "conversation.pin.fetch",
        "conversation.skills",
        "skill.catalog",
    ):
        capability = SecurityGateway._capability_for(message_type)
        assert capability is not None
