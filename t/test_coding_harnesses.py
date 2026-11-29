"""Harness-agnostic coding agent specs and argv construction."""

import pytest

from zara.coding.harnesses import (
    BUILTIN_HARNESSES,
    HarnessSpec,
    build_headless_argv,
    build_interactive_argv,
    harness_spec_from_config,
    resolve_harness,
)


def test_builtins_cover_opencode_and_claude():
    assert set(BUILTIN_HARNESSES) >= {"opencode", "claude"}


def test_opencode_new_and_resume_share_one_session_flag():
    spec = BUILTIN_HARNESSES["opencode"]
    new_argv = build_headless_argv(spec, "fix the flaky test", session_id="abc-123")
    assert new_argv == [
        "opencode",
        "run",
        "--format",
        "json",
        "--session",
        "abc-123",
        "fix the flaky test",
    ]
    resumed = build_headless_argv(spec, "now run the tests", session_id="abc-123")
    assert resumed[-2:] == ["abc-123", "now run the tests"]
    assert "--session" in resumed


def test_claude_uses_session_id_for_new_and_resume_flag_afterwards():
    spec = BUILTIN_HARNESSES["claude"]
    new_argv = build_headless_argv(
        spec, "summarize failures", session_id="5f0d-uuid"
    )
    assert new_argv == [
        "claude",
        "--print",
        "--output-format",
        "json",
        "--session-id",
        "5f0d-uuid",
        "summarize failures",
    ]
    resumed = build_headless_argv(spec, "continue", session_id="5f0d-uuid", resume=True)
    assert resumed == [
        "claude",
        "--print",
        "--output-format",
        "json",
        "--resume",
        "5f0d-uuid",
        "continue",
    ]


def test_harness_without_session_control_cannot_address_sessions():
    spec = HarnessSpec(
        name="bare",
        interactive=("bare",),
        headless_prefix=("bare", "run"),
        new_session_args=None,
        resume_args=None,
    )
    assert build_headless_argv(spec, "hi") == ["bare", "run", "hi"]
    with pytest.raises(ValueError, match="cannot"):
        build_headless_argv(spec, "hi", session_id="abc", resume=False)
    with pytest.raises(ValueError, match="cannot"):
        build_headless_argv(spec, "hi", session_id="abc", resume=True)


def test_unknown_placeholder_in_session_args_is_rejected():
    spec = HarnessSpec(
        name="broken",
        interactive=("broken",),
        headless_prefix=("broken",),
        new_session_args=("--sid", "{sid}"),
        resume_args=("--sid", "{sid}"),
    )
    with pytest.raises(ValueError, match="placeholder"):
        build_headless_argv(spec, "hi", session_id="abc")


def test_interactive_argv_passes_through():
    spec = BUILTIN_HARNESSES["claude"]
    assert build_interactive_argv(spec) == ["claude"]


def test_spec_from_config_requires_interactive_command():
    with pytest.raises(ValueError, match="interactive"):
        harness_spec_from_config("mine", {"headless_prefix": ["mine"]})


def test_spec_from_config_rejects_non_list_commands():
    with pytest.raises(ValueError, match="must be a list"):
        harness_spec_from_config("mine", {"interactive": "mine"})


def test_spec_from_config_rejects_unknown_keys():
    with pytest.raises(ValueError, match="unknown"):
        harness_spec_from_config("mine", {"interactive": ["m"], "wat": ["x"]})


def test_resolve_harness_prefers_config_override_of_builtin():
    overrides = {
        "opencode": {
            "interactive": ["oc"],
            "headless_prefix": ["oc", "ask"],
            "new_session_args": ["-s", "{session}"],
            "resume_args": ["-s", "{session}"],
        }
    }
    spec = resolve_harness("opencode", overrides)
    assert build_headless_argv(spec, "hi", session_id=None) == ["oc", "ask", "hi"]


def test_resolve_harness_builds_config_only_harness():
    overrides = {"codex": {"interactive": ["codex"], "headless_prefix": ["codex", "exec"]}}
    spec = resolve_harness("codex", overrides)
    assert spec.interactive == ("codex",)


def test_resolve_harness_fails_closed_for_unknown_name():
    with pytest.raises(ValueError, match="unknown harness"):
        resolve_harness("aider", None)
    with pytest.raises(ValueError, match="unknown harness"):
        resolve_harness("aider", {})
