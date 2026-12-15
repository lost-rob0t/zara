import json
from pathlib import Path

import pytest

from zara.agent.approval_policy import (
    APPROVAL_POLICY_NAMES,
    ChatApprovalPolicy,
    parse_approval_policy,
)
from zara.agent.tools.file_access import FileAccessPolicy
from zara.agent.tools.registry import ToolRegistry
from zara.config import ConfigError, ZaraConfig

REPO_ROOT = Path(__file__).resolve().parents[1]


# --- policy resolution ----------------------------------------------------------


def test_policy_defaults_to_ask_when_approvals_enabled():
    policy = ChatApprovalPolicy(default_enabled=True)
    assert policy.policy_for("conversation-1") == "ask"
    assert policy.policy_for("conversation-2") == "ask"


def test_policy_defaults_to_allow_all_when_approvals_disabled():
    policy = ChatApprovalPolicy(default_enabled=False)
    assert policy.policy_for("conversation-1") == "allow_all"


def test_explicit_policy_override_wins_over_master_default():
    enabled = ChatApprovalPolicy(default_enabled=True)
    enabled.set_policy("c1", "allow_all", actor="desktop")
    disabled = ChatApprovalPolicy(default_enabled=False)
    disabled.set_policy("c1", "ask", actor="desktop")
    assert enabled.policy_for("c1") == "allow_all"
    assert disabled.policy_for("c1") == "ask"
    assert enabled.policy_for("c2") == "ask"
    assert disabled.policy_for("c2") == "allow_all"


@pytest.mark.parametrize("policy", ["yolo", "", "ASK ", None, 1])
def test_set_policy_rejects_unknown_policy(policy):
    store = ChatApprovalPolicy(default_enabled=True)
    with pytest.raises(ValueError, match="approval policy"):
        store.set_policy("c1", policy, actor="desktop")


def test_parse_approval_policy_accepts_exact_names_only():
    assert set(APPROVAL_POLICY_NAMES) == {"ask", "allow_all"}
    assert parse_approval_policy("ask") == "ask"
    assert parse_approval_policy("allow_all") == "allow_all"
    with pytest.raises(ValueError, match="approval policy"):
        parse_approval_policy("allow-all")


def test_constructor_rejects_invalid_bounds():
    with pytest.raises(ValueError, match="max_entries"):
        ChatApprovalPolicy(max_entries=0)
    with pytest.raises(ValueError, match="default_enabled"):
        ChatApprovalPolicy(default_enabled="yes")


# --- per-chat isolation ---------------------------------------------------------


def test_allow_always_memory_is_scoped_to_one_chat():
    store = ChatApprovalPolicy(default_enabled=True)
    store.allow_tool_always("c1", "bash", actor="desktop")
    store.set_policy("c1", "allow_all", actor="desktop")
    assert store.allows_tool("c1", "bash") is True
    assert store.allowed_tools("c1") == ("bash",)
    assert store.allows_tool("c2", "bash") is False
    assert store.allowed_tools("c2") == ()
    assert store.policy_for("c2") == "ask"


def test_allow_always_memory_does_not_leak_across_chats_or_defaults():
    store = ChatApprovalPolicy(default_enabled=False)
    store.allow_tool_always("c1", "code_environment", actor="desktop")
    assert store.allows_tool("c1", "bash") is False
    assert store.allows_tool("c2", "code_environment") is False


def test_allow_always_registration_deduplicates():
    store = ChatApprovalPolicy(default_enabled=True)
    store.allow_tool_always("c1", "bash", actor="desktop")
    store.allow_tool_always("c1", "bash", actor="desktop")
    assert store.allowed_tools("c1") == ("bash",)


@pytest.mark.parametrize(
    "tool_name", ["", "bad name", "x" * 129, None, "bash;rm", "../escape"]
)
def test_allow_tool_always_validates_tool_names(tool_name):
    store = ChatApprovalPolicy(default_enabled=True)
    with pytest.raises(ValueError, match="tool name"):
        store.allow_tool_always("c1", tool_name, actor="desktop")


def test_allow_tool_always_accepts_registry_shape_names():
    store = ChatApprovalPolicy(default_enabled=True)
    for tool_name in ("bash", "code_environment", "web:fetch", "mcp.server_tool"):
        store.allow_tool_always("c1", tool_name, actor="desktop")
    assert store.allowed_tools("c1") == (
        "bash",
        "code_environment",
        "web:fetch",
        "mcp.server_tool",
    )


# --- allow-always revocation -----------------------------------------------------


def test_forget_tool_always_removes_grant_and_persists(tmp_path):
    store_path = tmp_path / "approval_policies.json"
    store = ChatApprovalPolicy(default_enabled=True, store_path=store_path)
    store.allow_tool_always("c1", "bash", actor="desktop")
    store.allow_tool_always("c1", "code_environment", actor="desktop")

    revoked = store.forget_tool_always("c1", "bash", actor="desktop")

    assert revoked is True
    assert store.allows_tool("c1", "bash") is False
    assert store.allowed_tools("c1") == ("code_environment",)

    reloaded = ChatApprovalPolicy(default_enabled=True, store_path=store_path)
    assert reloaded.allows_tool("c1", "bash") is False
    assert reloaded.allowed_tools("c1") == ("code_environment",)
    document = json.loads(store_path.read_text(encoding="utf-8"))
    assert document["version"] == 1
    assert document["chats"]["c1"]["allowed"] == ["code_environment"]


def test_forget_tool_always_missing_grant_is_clean_no_op(tmp_path):
    store_path = tmp_path / "approval_policies.json"
    store = ChatApprovalPolicy(default_enabled=True, store_path=store_path)
    store.allow_tool_always("c1", "bash", actor="desktop")
    raw_before = store_path.read_text(encoding="utf-8")

    assert store.forget_tool_always("c1", "web:fetch", actor="desktop") is False
    assert store.forget_tool_always("missing-chat", "bash", actor="desktop") is False

    assert store.allows_tool("c1", "bash") is True
    assert store.allowed_tools("missing-chat") == ()
    assert store_path.read_text(encoding="utf-8") == raw_before
    assert store.audit_log()[-1]["action"] == "allow_always"


def test_forget_tool_always_keeps_explicit_chat_policy():
    store = ChatApprovalPolicy(default_enabled=True)
    store.set_policy("c1", "allow_all", actor="desktop")
    store.allow_tool_always("c1", "bash", actor="desktop")

    assert store.forget_tool_always("c1", "bash", actor="desktop") is True
    assert store.allowed_tools("c1") == ()
    assert store.policy_for("c1") == "allow_all"


@pytest.mark.parametrize(
    "tool_name", ["", "bad name", "x" * 129, None, "bash;rm", "../escape"]
)
def test_forget_tool_always_validates_tool_names(tool_name):
    store = ChatApprovalPolicy(default_enabled=True)
    with pytest.raises(ValueError, match="tool name"):
        store.forget_tool_always("c1", tool_name, actor="desktop")


def test_forget_always_is_audited_with_actor_and_target():
    store = ChatApprovalPolicy(default_enabled=True)
    store.allow_tool_always("c1", "bash", actor="desktop")

    store.forget_tool_always("c1", "bash", actor="settings-menu")

    entry = store.audit_log()[-1]
    assert entry["action"] == "forget_always"
    assert entry["actor"] == "settings-menu"
    assert entry["conversation"] == "c1"
    assert entry["target"] == "bash"


# --- persistence ----------------------------------------------------------------


def test_store_round_trips_policies_and_memory(tmp_path):
    store_path = tmp_path / "approval_policies.json"
    first = ChatApprovalPolicy(default_enabled=True, store_path=store_path)
    first.set_policy("c1", "allow_all", actor="desktop")
    first.allow_tool_always("c1", "bash", actor="desktop")
    first.allow_tool_always("c2", "read_file", actor="desktop")

    second = ChatApprovalPolicy(default_enabled=True, store_path=store_path)
    assert second.policy_for("c1") == "allow_all"
    assert second.allows_tool("c1", "bash") is True
    assert second.allowed_tools("c2") == ("read_file",)
    assert second.policy_for("c9") == "ask"


def test_store_document_is_versioned_and_content_free(tmp_path):
    store_path = tmp_path / "approval_policies.json"
    store = ChatApprovalPolicy(default_enabled=False, store_path=store_path)
    store.set_policy("c1", "ask", actor="desktop")
    store.allow_tool_always("c1", "bash", actor="desktop")

    document = json.loads(store_path.read_text(encoding="utf-8"))
    assert document["version"] == 1
    assert isinstance(document["default_enabled"], bool)
    entry = document["chats"]["c1"]
    assert set(entry) == {"policy", "allowed", "revision"}
    assert entry["policy"] == "ask"
    assert entry["allowed"] == ["bash"]


@pytest.mark.parametrize(
    "document",
    [
        "not json at all {",
        "[]",
        json.dumps({"version": 99, "chats": {}}),
        json.dumps({"version": 1, "chats": {"c1": "junk"}}),
        json.dumps({"version": 1, "chats": {"c1": {"policy": "yolo", "allowed": []}}}),
        json.dumps({"version": 1, "chats": {"c1": {"policy": "ask", "allowed": "bash"}}}),
        json.dumps(
            {"version": 1, "chats": {"c1": {"policy": "ask", "allowed": [123]}}}
        ),
        json.dumps({"version": 1, "chats": {"c1": {"policy": 7, "allowed": []}}}),
    ],
)
def test_corrupt_store_fails_closed_to_defaults(tmp_path, document):
    store_path = tmp_path / "approval_policies.json"
    store_path.write_text(document, encoding="utf-8")

    store = ChatApprovalPolicy(default_enabled=False, store_path=store_path)
    assert store.policy_for("c1") == "allow_all"
    assert store.allows_tool("c1", "bash") is False
    assert store.allowed_tools("c1") == ()

    store.allow_tool_always("c1", "bash", actor="desktop")
    assert store.allows_tool("c1", "bash") is True


def test_oversized_store_fails_closed(tmp_path):
    store_path = tmp_path / "approval_policies.json"
    store_path.write_text("x" * 300000, encoding="utf-8")
    store = ChatApprovalPolicy(default_enabled=True, store_path=store_path)
    assert store.policy_for("c1") == "ask"


def test_missing_store_directory_is_tolerated(tmp_path):
    store_path = tmp_path / "missing-dir" / "approval_policies.json"
    store = ChatApprovalPolicy(default_enabled=True, store_path=store_path)
    store.set_policy("c1", "allow_all", actor="desktop")
    assert ChatApprovalPolicy(default_enabled=True, store_path=store_path).policy_for(
        "c1"
    ) == "allow_all"


# --- bounded store --------------------------------------------------------------


def test_store_evicts_least_recently_mutated_chats(tmp_path):
    store_path = tmp_path / "approval_policies.json"
    store = ChatApprovalPolicy(default_enabled=True, store_path=store_path, max_entries=2)
    store.set_policy("old", "allow_all", actor="desktop")
    store.set_policy("kept-a", "ask", actor="desktop")
    store.set_policy("kept-b", "allow_all", actor="desktop")

    assert store.policy_for("old") == "ask"
    assert store.policy_for("kept-a") == "ask"
    assert store.policy_for("kept-b") == "allow_all"

    reloaded = ChatApprovalPolicy(default_enabled=True, store_path=store_path)
    assert reloaded.policy_for("old") == "ask"
    assert reloaded.policy_for("kept-b") == "allow_all"


def test_store_save_skips_payload_over_the_size_cap(tmp_path):
    store_path = tmp_path / "approval_policies.json"
    store = ChatApprovalPolicy(
        default_enabled=True, store_path=store_path, max_entries=1024
    )

    for index in range(1000):
        store.allow_tool_always(f"c{index}".ljust(256, "-"), "bash", actor="desktop")

    raw = store_path.read_text(encoding="utf-8")
    assert len(raw.encode("utf-8")) <= 262144
    document = json.loads(raw)
    assert len(document["chats"]) < 1001
    assert store.allows_tool("c999".ljust(256, "-"), "bash") is True


# --- audit ----------------------------------------------------------------------


def test_audit_records_actor_and_target_without_content():
    secret = "PRIVATE-ARGUMENT-PAYLOAD"
    store = ChatApprovalPolicy(default_enabled=True)
    store.set_policy("c1", "allow_all", actor="desktop")
    store.allow_tool_always("c1", "bash", actor="desktop")

    entries = store.audit_log()
    assert len(entries) == 2
    assert all(
        set(entry) == {"timestamp", "actor", "conversation", "action", "target"}
        for entry in entries
    )
    assert entries[0]["action"] == "policy"
    assert entries[0]["target"] == "allow_all"
    assert entries[0]["actor"] == "desktop"
    assert entries[1]["action"] == "allow_always"
    assert entries[1]["target"] == "bash"
    assert all(secret not in repr(entry) for entry in entries)


def test_audit_bounds_actor_and_conversation_fields():
    store = ChatApprovalPolicy(default_enabled=True)
    store.set_policy("c" * 500, "ask", actor="a" * 500)
    entry = store.audit_log()[-1]
    assert len(entry["actor"]) <= 128
    assert len(entry["conversation"]) <= 256


# --- registry consult -----------------------------------------------------------


def _registry_with_policy(policy):
    registry = ToolRegistry()
    registry.attach_approval_policy(policy)
    return registry


def test_registry_attach_and_property_mirror_file_access_pattern():
    policy = ChatApprovalPolicy(default_enabled=True)
    registry = ToolRegistry()
    assert registry.approval_policy is None
    registry.attach_approval_policy(policy)
    assert registry.approval_policy is policy


def test_registry_allow_all_policy_disables_approval_for_that_chat():
    policy = ChatApprovalPolicy(default_enabled=True)
    policy.set_policy("c-free", "allow_all", actor="desktop")
    registry = _registry_with_policy(policy)
    registry._configured_approval_required = frozenset({"bash"})

    assert registry.requires_approval("bash", conversation_id="c-free") is False
    assert registry.requires_approval("bash", conversation_id="c-ask") is True


def test_registry_allow_always_memory_disables_approval_for_that_chat():
    policy = ChatApprovalPolicy(default_enabled=True)
    policy.allow_tool_always("c1", "bash", actor="desktop")
    registry = _registry_with_policy(policy)
    registry._configured_approval_required = frozenset({"bash"})

    assert registry.requires_approval("bash", conversation_id="c1") is False
    assert registry.requires_approval("bash", conversation_id="c2") is True


def test_registry_allow_always_answers_file_access_ask_until_revoked(tmp_path):
    policy = ChatApprovalPolicy(default_enabled=True)
    file_access = FileAccessPolicy(default_mode="sandbox", store_path=tmp_path / "file_access_modes.json")
    file_access.set_mode("c1", "ask", expected_revision=0, actor="desktop")
    registry = _registry_with_policy(policy)
    registry.attach_file_access_policy(file_access)

    policy.allow_tool_always("c1", "write_file", actor="desktop")
    assert registry.requires_approval("write_file", conversation_id="c1") is False

    assert policy.forget_tool_always("c1", "write_file", actor="desktop") is True
    assert registry.requires_approval("write_file", conversation_id="c1") is True


def test_composed_invocation_stays_fail_closed_despite_allow_always_memory(tmp_path):
    policy = ChatApprovalPolicy(default_enabled=True)
    file_access = FileAccessPolicy(default_mode="sandbox", store_path=tmp_path / "file_access_modes.json")
    file_access.set_mode("c1", "ask", expected_revision=0, actor="desktop")
    registry = _registry_with_policy(policy)
    registry.attach_file_access_policy(file_access)
    policy.allow_tool_always("c1", "write_file", actor="desktop")

    with pytest.raises(PermissionError):
        registry.invoke_composed_tool(
            "write_file", {"path": "notes.txt", "content": "hi"}
        )

    policy.forget_tool_always("c1", "write_file", actor="desktop")
    with pytest.raises(PermissionError):
        registry.invoke_composed_tool(
            "write_file", {"path": "notes.txt", "content": "hi"}
        )


def test_registry_without_conversation_keeps_existing_gates():
    policy = ChatApprovalPolicy(default_enabled=True)
    policy.set_policy("c-free", "allow_all", actor="desktop")
    registry = _registry_with_policy(policy)
    registry._configured_approval_required = frozenset({"bash"})

    assert registry.requires_approval("bash") is True
    assert registry.requires_approval("bash", conversation_id=None) is True


def test_registry_without_policy_keeps_existing_gates():
    registry = ToolRegistry()
    registry._configured_approval_required = frozenset({"bash"})
    assert registry.requires_approval("bash", conversation_id="c1") is True


# --- config wiring --------------------------------------------------------------


def _write_config(tmp_path, body: str) -> ZaraConfig:
    config_path = tmp_path / "config.toml"
    config_path.write_text(body, encoding="utf-8")
    return ZaraConfig(str(config_path))


def test_config_approvals_enabled_defaults_true(tmp_path):
    config = _write_config(tmp_path, '[tool_approval]\nmax_pending = 4\n')
    approval_config = config.get_section("tool_approval")
    assert approval_config.get("approvals_enabled", True) is True
    assert config.get_approval_policy_config() == {"approvals_enabled": True}


def test_config_approvals_enabled_round_trip(tmp_path):
    config = _write_config(
        tmp_path, '[tool_approval]\napprovals_enabled = false\n'
    )
    assert config.get_approval_policy_config() == {"approvals_enabled": False}


def test_config_rejects_non_boolean_approvals_enabled(tmp_path):
    with pytest.raises(ConfigError, match="approvals_enabled"):
        _write_config(tmp_path, '[tool_approval]\napprovals_enabled = "no"\n')
