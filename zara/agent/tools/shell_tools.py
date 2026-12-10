"""Bounded bash command execution behind the tool-approval boundary.

The ``bash`` tool is Zara's command-execution surface. It runs arbitrary
commands with the Zara process's privileges, so the control is the existing
single approval boundary, not an allowlist pretense: every invocation
carries ``zara_requires_approval`` metadata and always pauses for operator
approval, and composed (non-interactive) invocation is denied. Commands run
behind a fixed ``/bin/bash -c`` argv with stdin closed, in their own
process session, so timeout, cancellation, and output overflow can SIGKILL
the whole process group without orphans.

Everything is bounded: the command line is length-capped by the argument
schema, the timeout is bounded (default 60s, hard cap 600s), and stdout and
stderr are capped separately at ``max_output_bytes`` (the same budget as the
file tools; the graph's model-history bound is the final net). Exceeding the
output cap terminates the process and marks the truncation. The environment
is inherited from the Zara process; ``cwd`` defaults to the configured base
directory (or the process cwd) and an explicit ``cwd`` must already exist.
"""

from __future__ import annotations

import asyncio
import os
import signal
from pathlib import Path
from typing import List, Optional

from langchain_core.tools import StructuredTool, tool
from pydantic import BaseModel, Field

from ..tool_cancellation import current_tool_cancellation

BASH_PATH = "/bin/bash"
DEFAULT_TIMEOUT_SECONDS = 60.0
MAX_TIMEOUT_SECONDS = 600
DEFAULT_MAX_OUTPUT_BYTES = 20000
_EXIT_GRACE_SECONDS = 5.0
_EMPTY_SECTION = "(empty)"


class BashArgs(BaseModel):
    command: str = Field(
        ...,
        min_length=1,
        max_length=20000,
        description="The bash command line to run.",
    )
    timeout: Optional[float] = Field(
        None,
        ge=1,
        le=MAX_TIMEOUT_SECONDS,
        description=(
            "Seconds before the command's process group is killed. "
            "Defaults to 60 seconds; bounded at 600 seconds."
        ),
    )
    cwd: Optional[str] = Field(
        None,
        description=(
            "Working directory for the command; must already exist. "
            "Defaults to the tool's configured base directory."
        ),
    )


def _kill_process_group(process: asyncio.subprocess.Process) -> None:
    if process.returncode is not None:
        return
    try:
        os.killpg(os.getpgid(process.pid), signal.SIGKILL)
    except (ProcessLookupError, PermissionError):
        pass


def _resolve_cwd(base_dir: Optional[Path], cwd: Optional[str]) -> str:
    if cwd is not None:
        resolved = Path(cwd).expanduser()
        if not resolved.is_dir():
            raise ValueError(
                f"Invalid cwd: {cwd} does not exist or is not a directory."
            )
        return str(resolved)
    if base_dir is not None:
        return str(base_dir)
    return os.getcwd()


def _format_result(
    exit_code: int,
    stdout_data: bytes,
    stderr_data: bytes,
    stdout_overflow: bool,
    stderr_overflow: bool,
    notice: Optional[str],
) -> str:
    def section(label: str, data: bytes, overflow: bool) -> str:
        header = f"--- {label} ---"
        if overflow:
            header = (
                f"--- {label} (truncated at {len(data)} bytes; "
                "process terminated to bound output) ---"
            )
        text = data.decode("utf-8", errors="replace").rstrip("\n")
        return f"{header}\n{text or _EMPTY_SECTION}"

    lines = []
    if notice:
        lines.append(notice)
    lines.append(f"exit code: {exit_code}")
    lines.append(section("stdout", stdout_data, stdout_overflow))
    lines.append(section("stderr", stderr_data, stderr_overflow))
    return "\n".join(lines)


async def _run_command(
    command: str,
    timeout_seconds: float,
    max_bytes: int,
    cwd: str,
    shell_path: str,
) -> str:
    try:
        process = await asyncio.create_subprocess_exec(
            shell_path,
            "-c",
            command,
            stdout=asyncio.subprocess.PIPE,
            stderr=asyncio.subprocess.PIPE,
            stdin=asyncio.subprocess.DEVNULL,
            start_new_session=True,
            cwd=cwd,
        )
    except (FileNotFoundError, NotADirectoryError, PermissionError) as error:
        return f"bash tool failed: shell is unavailable: {error}"

    cap = max(int(max_bytes), 1)
    overflow = {"stdout": False, "stderr": False}
    overflow_event = asyncio.Event()

    async def read_bounded(stream: asyncio.StreamReader, label: str) -> bytes:
        data = await stream.read(cap + 1)
        if len(data) > cap:
            overflow[label] = True
            overflow_event.set()
        return data

    async def collect_reads() -> tuple[bytes, bytes]:
        return await asyncio.gather(
            read_bounded(process.stdout, "stdout"),
            read_bounded(process.stderr, "stderr"),
        )

    timed_out = False
    reads_task = asyncio.ensure_future(collect_reads())
    overflow_task = asyncio.ensure_future(overflow_event.wait())
    try:
        done, _pending = await asyncio.wait(
            {reads_task, overflow_task},
            timeout=timeout_seconds,
            return_when=asyncio.FIRST_COMPLETED,
        )
    except asyncio.CancelledError:
        reads_task.cancel()
        overflow_task.cancel()
        _kill_process_group(process)
        raise

    timed_out = reads_task not in done
    if timed_out or overflow_event.is_set():
        _kill_process_group(process)
    overflow_task.cancel()

    try:
        stdout_data, stderr_data = await asyncio.wait_for(
            reads_task, timeout=_EXIT_GRACE_SECONDS
        )
    except TimeoutError:
        reads_task.cancel()
        stdout_data, stderr_data = b"", b""
    except asyncio.CancelledError:
        reads_task.cancel()
        _kill_process_group(process)
        raise

    try:
        exit_code = await asyncio.wait_for(
            process.wait(), timeout=_EXIT_GRACE_SECONDS
        )
    except TimeoutError:
        _kill_process_group(process)
        exit_code = await process.wait()
    except asyncio.CancelledError:
        _kill_process_group(process)
        raise

    notice = None
    if timed_out:
        notice = (
            f"bash command timed out after {timeout_seconds:g}s; "
            "the process group was killed."
        )
    return _format_result(
        exit_code,
        stdout_data,
        stderr_data,
        overflow["stdout"],
        overflow["stderr"],
        notice,
    )


def build_shell_tools(
    base_dir: Optional[Path] = None,
    default_timeout_seconds: float = DEFAULT_TIMEOUT_SECONDS,
    max_output_bytes: int = DEFAULT_MAX_OUTPUT_BYTES,
) -> List[StructuredTool]:
    """Build the approval-gated bash tool for one working-directory base."""

    @tool(
        "bash",
        args_schema=BashArgs,
    )
    async def bash(
        command: str,
        timeout: Optional[float] = None,
        cwd: Optional[str] = None,
    ) -> str:
        """Run one bash command and return its bounded stdout, stderr, and exit code."""

        try:
            resolved_cwd = _resolve_cwd(base_dir, cwd)
        except ValueError as error:
            return str(error)
        if not command.strip():
            return "Invalid command: the command line is empty."

        try:
            cancellation = current_tool_cancellation()
        except RuntimeError:
            cancellation = None
        if cancellation is not None and cancellation.cancelled:
            raise RuntimeError("bash start was cancelled")

        effective_timeout = (
            float(timeout)
            if timeout is not None
            else float(default_timeout_seconds)
        )
        return await _run_command(
            command,
            effective_timeout,
            max_output_bytes,
            resolved_cwd,
            BASH_PATH,
        )

    bash.metadata = {
        "zara_requires_approval": True,
        "zara_supports_cancellation": True,
    }
    return [bash]
