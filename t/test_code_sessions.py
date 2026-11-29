"""CodingSessionManager lifecycle, dispatch, and fail-closed behavior."""

import pytest

from zara.coding.sessions import (
    CODING_SESSION_TERMINAL_STATES,
    CodingAgentError,
    CodingSessionManager,
    CodingSessionState,
)


class FakeExecutor:
    def __init__(self, results=None, fail=None):
        self.calls = []
        self.results = list(results or [])
        self.fail = fail

    async def run(self, argv, cwd, timeout):
        self.calls.append({"argv": list(argv), "cwd": cwd, "timeout": timeout})
        if self.fail is not None:
            raise self.fail
        if self.results:
            return self.results.pop(0)
        return (0, "", "")


def build_manager(tmp_path, executor, **overrides):
    project = tmp_path / "proj"
    project.mkdir(exist_ok=True)
    config = {
        "default_harness": "opencode",
        "max_sessions": 2,
        "command_timeout_seconds": 60.0,
        "max_output_chars": 200,
        "projects": {"proj": str(project)},
        "harnesses": overrides.pop("harnesses", {}),
    }
    config.update(overrides)
    executor_arg = executor.run if executor is not None else None
    return CodingSessionManager(config, executor=executor_arg), project


@pytest.mark.asyncio
async def test_start_resolves_project_alias_to_headless_session(tmp_path):
    executor = FakeExecutor()
    manager, project = build_manager(tmp_path, executor)

    session = await manager.start(project="proj")

    assert session.state is CodingSessionState.READY
    assert session.mode == "headless"
    assert session.harness == "opencode"
    assert session.project == str(project)
    assert session.session_id
    assert executor.calls == []


@pytest.mark.asyncio
async def test_start_accepts_absolute_project_path(tmp_path):
    executor = FakeExecutor()
    manager, project = build_manager(tmp_path, executor)

    session = await manager.start(project=str(project))

    assert session.project == str(project)


@pytest.mark.asyncio
async def test_start_rejects_unknown_alias(tmp_path):
    manager, _ = build_manager(tmp_path, FakeExecutor())

    with pytest.raises(CodingAgentError, match="unknown project"):
        await manager.start(project="nowhere")


@pytest.mark.asyncio
async def test_start_rejects_missing_directory(tmp_path):
    executor = FakeExecutor()
    manager, project = build_manager(tmp_path, executor)
    missing = str(tmp_path / "missing")

    with pytest.raises(CodingAgentError, match="does not exist"):
        await manager.start(project=missing)


@pytest.mark.asyncio
async def test_start_rejects_unknown_harness(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(tmp_path, executor)

    with pytest.raises(CodingAgentError, match="unknown harness"):
        await manager.start(project="proj", harness="aider")


@pytest.mark.asyncio
async def test_start_enforces_session_capacity(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(tmp_path, executor)
    await manager.start(project="proj")
    await manager.start(project="proj")

    with pytest.raises(CodingAgentError, match="session limit"):
        await manager.start(project="proj")


@pytest.mark.asyncio
async def test_start_ignores_terminal_sessions_for_capacity(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(tmp_path, executor)
    first = await manager.start(project="proj")
    await manager.stop(first.session_id)
    assert CODING_SESSION_TERMINAL_STATES == {
        CodingSessionState.STOPPED,
        CodingSessionState.FAILED,
    }

    extra = await manager.start(project="proj")
    await manager.start(project="proj")
    with pytest.raises(CodingAgentError):
        await manager.start(project="proj")
    assert extra.state is CodingSessionState.READY


@pytest.mark.asyncio
async def test_send_runs_harness_in_project_with_session_id(tmp_path):
    executor = FakeExecutor(results=[(0, "all tests passed", "")])
    manager, project = build_manager(tmp_path, executor)
    session = await manager.start(project="proj")

    output = await manager.send(session.session_id, "run the tests")

    assert output == "all tests passed"
    call = executor.calls[0]
    assert call["cwd"] == str(project)
    assert call["timeout"] == 60.0
    argv = call["argv"]
    assert argv[0] == "opencode"
    assert argv[-1] == "run the tests"
    assert session.harness_session_id in argv
    assert "--session" in argv


@pytest.mark.asyncio
async def test_send_resumes_with_resume_args_after_first_turn(tmp_path):
    executor = FakeExecutor(results=[(0, "ok", ""), (0, "second", "")])
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj", harness="claude")
    await manager.send(session.session_id, "first")
    await manager.send(session.session_id, "second")

    assert "--resume" in executor.calls[1]["argv"]
    assert "--session-id" in executor.calls[0]["argv"]


@pytest.mark.asyncio
async def test_send_truncates_output_to_configured_limit(tmp_path):
    executor = FakeExecutor(results=[(0, "x" * 500, "")])
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj")

    output = await manager.send(session.session_id, "go")

    assert len(output) == 200
    assert session.last_output == output


@pytest.mark.asyncio
async def test_send_surfaces_failure_with_bounded_stderr(tmp_path):
    executor = FakeExecutor(results=[(3, "", "boom" * 200)])
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj")

    with pytest.raises(CodingAgentError, match="boom"):
        await manager.send(session.session_id, "go")


@pytest.mark.asyncio
async def test_send_converts_timeout_to_agent_error(tmp_path):
    executor = FakeExecutor(fail=TimeoutError())
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj")

    with pytest.raises(CodingAgentError, match="timed out"):
        await manager.send(session.session_id, "go")


@pytest.mark.asyncio
async def test_send_rejects_unknown_session(tmp_path):
    manager, _ = build_manager(tmp_path, FakeExecutor())

    with pytest.raises(CodingAgentError, match="unknown session"):
        await manager.send("nope", "hi")


@pytest.mark.asyncio
async def test_send_rejects_stopped_session(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj")
    await manager.stop(session.session_id)

    with pytest.raises(CodingAgentError, match="stopped"):
        await manager.send(session.session_id, "hi")


@pytest.mark.asyncio
async def test_session_ids_use_readable_session_prefix(tmp_path):
    manager, _ = build_manager(tmp_path, FakeExecutor())
    session = await manager.start(project="proj")

    assert session.session_id.startswith("session-")
    assert len(session.session_id) == len("session-") + 8


@pytest.mark.asyncio
async def test_tmux_start_uses_detached_named_session(tmp_path):
    executor = FakeExecutor()
    manager, project = build_manager(tmp_path, executor)

    session = await manager.start(project="proj", tmux=True)

    assert session.state is CodingSessionState.READY
    assert session.mode == "tmux"
    assert session.tmux_name == session.session_id
    launch = executor.calls[0]
    assert launch["argv"] == [
        "tmux",
        "new-session",
        "-d",
        "-s",
        session.session_id,
        "-c",
        str(project),
        "opencode",
    ]


@pytest.mark.asyncio
async def test_tmux_start_failure_marks_session_failed(tmp_path):
    executor = FakeExecutor(results=[(1, "", "no server")])
    manager, _ = build_manager(tmp_path, executor)

    session = await manager.start(project="proj", tmux=True)

    assert session.state is CodingSessionState.FAILED
    assert "no server" in session.error


@pytest.mark.asyncio
async def test_tmux_send_types_prompt_and_enter(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj", tmux=True)
    executor.calls.clear()

    await manager.send(session.session_id, "fix the bug")

    literal, enter = executor.calls
    assert literal["argv"] == [
        "tmux",
        "send-keys",
        "-l",
        "-t",
        session.session_id,
        "fix the bug",
    ]
    assert enter["argv"] == [
        "tmux",
        "send-keys",
        "-t",
        session.session_id,
        "Enter",
    ]


@pytest.mark.asyncio
async def test_tmux_read_captures_pane(tmp_path):
    executor = FakeExecutor(results=[(0, "", ""), (0, "pane text", "")])
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj", tmux=True)

    output = await manager.read(session.session_id)

    assert output == "pane text"
    capture = executor.calls[-1]
    assert capture["argv"][:2] == ["tmux", "capture-pane"]
    assert session.session_id in capture["argv"]


@pytest.mark.asyncio
async def test_headless_read_returns_last_output(tmp_path):
    executor = FakeExecutor(results=[(0, "turn one", "")])
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj")
    await manager.send(session.session_id, "hi")

    assert await manager.read(session.session_id) == "turn one"


@pytest.mark.asyncio
async def test_read_without_output_is_explicit(tmp_path):
    manager, _ = build_manager(tmp_path, FakeExecutor())
    session = await manager.start(project="proj")

    with pytest.raises(CodingAgentError, match="no output"):
        await manager.read(session.session_id)


@pytest.mark.asyncio
async def test_stop_kills_tmux_session_and_marks_stopped(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj", tmux=True)
    executor.calls.clear()

    await manager.stop(session.session_id)

    assert executor.calls[0]["argv"][:2] == ["tmux", "kill-session"]
    assert session.state is CodingSessionState.STOPPED


@pytest.mark.asyncio
async def test_stop_headless_session_needs_no_process(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj")

    await manager.stop(session.session_id)

    assert session.state is CodingSessionState.STOPPED
    assert executor.calls == []


@pytest.mark.asyncio
async def test_stop_is_fail_closed_for_unknown_or_stopped_sessions(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj")

    with pytest.raises(CodingAgentError, match="unknown session"):
        await manager.stop("ghost")
    await manager.stop(session.session_id)
    with pytest.raises(CodingAgentError, match="already stopped"):
        await manager.stop(session.session_id)


@pytest.mark.asyncio
async def test_list_sessions_is_sorted_and_summarizes_state(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(tmp_path, executor)
    first = await manager.start(project="proj")
    second = await manager.start(project="proj", harness="claude", tmux=True)
    await manager.stop(second.session_id)

    rows = manager.list_sessions()

    assert [row["session_id"] for row in rows] == sorted(
        [first.session_id, second.session_id]
    )
    by_id = {row["session_id"]: row for row in rows}
    assert by_id[first.session_id]["state"] == "ready"
    assert by_id[second.session_id]["state"] == "stopped"
    assert by_id[second.session_id]["mode"] == "tmux"


@pytest.mark.asyncio
async def test_configured_harness_override_is_used(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(
        tmp_path,
        executor,
        harnesses={
            "opencode": {
                "interactive": ["oc"],
                "headless_prefix": ["oc", "ask"],
                "new_session_args": ["-s", "{session}"],
                "resume_args": ["-s", "{session}"],
            }
        },
    )
    session = await manager.start(project="proj")
    await manager.send(session.session_id, "hi")

    assert executor.calls[0]["argv"][:2] == ["oc", "ask"]


@pytest.mark.asyncio
async def test_real_executor_runs_prompt_as_final_argv(tmp_path):
    from zara.coding.sessions import _run_subprocess

    manager, _ = build_manager(tmp_path, None)
    manager._executor = _run_subprocess
    script = tmp_path / "fakeharness"
    script.write_text("#!/bin/sh\necho \"turn: $3\"\n")
    script.chmod(0o755)
    manager._harnesses = {
        "fake": {
            "interactive": ["true"],
            "headless_prefix": [str(script)],
            "new_session_args": ["--sid", "{session}"],
            "resume_args": ["--cont", "{session}"],
        }
    }

    session = await manager.start(project="proj", harness="fake")
    first = await manager.send(session.session_id, "hello over argv")
    second = await manager.send(session.session_id, "second turn")

    assert "turn: hello over argv" in first
    assert "turn: second turn" in second


@pytest.mark.asyncio
async def test_prompts_reach_the_process_as_data_not_shell(tmp_path):
    from zara.coding.sessions import _run_subprocess

    manager, project = build_manager(tmp_path, None)
    manager._executor = _run_subprocess
    script = tmp_path / "fakeharness"
    script.write_text("#!/bin/sh\necho \"$3\"\n")
    script.chmod(0o755)
    manager._harnesses = {
        "fake": {
            "interactive": ["true"],
            "headless_prefix": [str(script)],
            "new_session_args": ["--sid", "{session}"],
            "resume_args": ["--cont", "{session}"],
        }
    }
    session = await manager.start(project="proj", harness="fake")

    output = await manager.send(
        session.session_id, "$(touch pwned); rm -rf ~"
    )

    assert not (tmp_path / "proj" / "pwned").exists()
    assert "$(touch pwned); rm -rf ~" in output


@pytest.mark.asyncio
async def test_tmux_read_command_failure_raises(tmp_path):
    executor = FakeExecutor(results=[(0, "", ""), (1, "", "no such session")])
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj", tmux=True)

    with pytest.raises(CodingAgentError, match="tmux command failed"):
        await manager.read(session.session_id)


@pytest.mark.asyncio
async def test_tmux_read_timeout_raises(tmp_path):
    class TimeoutOnCapture(FakeExecutor):
        async def run(self, argv, cwd, timeout):
            if argv[1] == "capture-pane":
                raise TimeoutError()
            return await super().run(argv, cwd, timeout)

    manager, _ = build_manager(tmp_path, TimeoutOnCapture())
    session = await manager.start(project="proj", tmux=True)

    with pytest.raises(CodingAgentError, match="timed out"):
        await manager.read(session.session_id)


@pytest.mark.asyncio
async def test_tmux_kill_failure_records_error_but_stops(tmp_path):
    executor = FakeExecutor(results=[(0, "", ""), (1, "", "no server running")])
    manager, _ = build_manager(tmp_path, executor)
    session = await manager.start(project="proj", tmux=True)

    await manager.stop(session.session_id)

    assert session.state is CodingSessionState.STOPPED
    assert "no server running" in session.error


@pytest.mark.asyncio
async def test_tmux_start_timeout_marks_failed(tmp_path):
    class TimeoutExecutor(FakeExecutor):
        async def run(self, argv, cwd, timeout):
            raise TimeoutError()

    manager, _ = build_manager(tmp_path, TimeoutExecutor())

    session = await manager.start(project="proj", tmux=True)

    assert session.state is CodingSessionState.FAILED
    assert "timed out" in session.error


@pytest.mark.asyncio
async def test_tmux_kill_timeout_raises(tmp_path):
    class TimeoutOnKill(FakeExecutor):
        async def run(self, argv, cwd, timeout):
            if argv[1] == "kill-session":
                raise TimeoutError()
            return await super().run(argv, cwd, timeout)

    manager, _ = build_manager(tmp_path, TimeoutOnKill())
    session = await manager.start(project="proj", tmux=True)

    with pytest.raises(CodingAgentError, match="tmux kill timed out"):
        await manager.stop(session.session_id)


@pytest.mark.asyncio
async def test_stop_project_stops_only_that_project(tmp_path):
    executor = FakeExecutor()
    manager, project = build_manager(tmp_path, executor)
    other_dir = tmp_path / "other"
    other_dir.mkdir()
    manager._projects["other"] = str(other_dir)
    first = await manager.start(project="proj")
    second = await manager.start(project="other")

    stopped = await manager.stop_project("proj")

    assert stopped == [first.session_id]
    assert second.state is CodingSessionState.READY


@pytest.mark.asyncio
async def test_stop_project_without_sessions_fails_closed(tmp_path):
    manager, _ = build_manager(tmp_path, FakeExecutor())

    with pytest.raises(CodingAgentError, match="no active coding session"):
        await manager.stop_project("proj")


@pytest.mark.asyncio
async def test_custom_harness_new_and_resume_args_both_apply(tmp_path):
    executor = FakeExecutor(results=[(0, "one", ""), (0, "two", "")])
    manager, _ = build_manager(tmp_path, executor)
    manager._harnesses = {
        "resumeonly": {
            "interactive": ["re"],
            "headless_prefix": ["re", "ask"],
            "new_session_args": ["--new", "{session}"],
            "resume_args": ["--cont", "{session}"],
        }
    }
    session = await manager.start(project="proj", harness="resumeonly")
    await manager.send(session.session_id, "first")
    await manager.send(session.session_id, "second")

    assert "--new" in executor.calls[0]["argv"]
    assert "--cont" in executor.calls[1]["argv"]


@pytest.mark.asyncio
async def test_harness_without_headless_rejects_send(tmp_path):
    executor = FakeExecutor()
    manager, _ = build_manager(
        tmp_path, executor, harnesses={"interactive_only": {"interactive": ["ied"]}}
    )
    session = await manager.start(project="proj", harness="interactive_only")

    with pytest.raises(CodingAgentError, match="headless"):
        await manager.send(session.session_id, "hi")
