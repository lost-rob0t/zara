"""Coding harness specifications.

A harness describes how to drive one external coding agent CLI. Zara never
hardcodes a vendor: built-in specs cover the agents shipped by default and
`[coding_agents.harnesses.<name>]` config entries override or add harnesses.

Argv contract: `headless_prefix` flags come first, optional session args
(`{session}` placeholder) follow, and the prompt is always the final argv
element. Every command runs with the project directory as its cwd, so
harnesses never need a `{project}` placeholder.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Any, Dict, Mapping, Optional, Tuple

SESSION_PLACEHOLDER = "{session}"

_ALLOWED_CONFIG_KEYS = frozenset(
    {
        "interactive",
        "headless_prefix",
        "new_session_args",
        "resume_args",
    }
)


class HarnessConfigError(ValueError):
    """Raised when a harness definition is unusable."""


@dataclass(frozen=True)
class HarnessSpec:
    """One external coding agent CLI, drivable headless and interactively."""

    name: str
    interactive: Tuple[str, ...]
    headless_prefix: Tuple[str, ...]
    new_session_args: Optional[Tuple[str, ...]]
    resume_args: Optional[Tuple[str, ...]]

    def supports_headless(self) -> bool:
        return bool(self.headless_prefix)

    def supports_resume(self) -> bool:
        return bool(self.resume_args)


BUILTIN_HARNESSES: Dict[str, HarnessSpec] = {
    "opencode": HarnessSpec(
        name="opencode",
        interactive=("opencode",),
        headless_prefix=("opencode", "run", "--format", "json"),
        new_session_args=("--session", SESSION_PLACEHOLDER),
        resume_args=("--session", SESSION_PLACEHOLDER),
    ),
    "claude": HarnessSpec(
        name="claude",
        interactive=("claude",),
        headless_prefix=("claude", "--print", "--output-format", "json"),
        new_session_args=("--session-id", SESSION_PLACEHOLDER),
        resume_args=("--resume", SESSION_PLACEHOLDER),
    ),
}


def _command_list(spec_name: str, key: str, value: Any) -> Tuple[str, ...]:
    if not isinstance(value, list) or not all(isinstance(item, str) for item in value):
        raise HarnessConfigError(
            f"harness '{spec_name}' {key} must be a list of strings"
        )
    if not value:
        raise HarnessConfigError(f"harness '{spec_name}' {key} must not be empty")
    return tuple(value)


def _session_args(spec_name: str, key: str, value: Any) -> Optional[Tuple[str, ...]]:
    args = _command_list(spec_name, key, value)
    placeholders = [item for item in args if SESSION_PLACEHOLDER in item]
    if len(placeholders) != 1:
        raise HarnessConfigError(
            f"harness '{spec_name}' {key} must contain {SESSION_PLACEHOLDER} exactly once"
        )
    for item in args:
        if "{" in item and item not in placeholders:
            raise HarnessConfigError(
                f"harness '{spec_name}' {key} has an unknown placeholder in {item!r}"
            )
    return args


def harness_spec_from_config(name: str, mapping: Mapping[str, Any]) -> HarnessSpec:
    if not isinstance(mapping, Mapping):
        raise HarnessConfigError(f"harness '{name}' must be a table of command lists")
    unknown = sorted(set(mapping) - _ALLOWED_CONFIG_KEYS)
    if unknown:
        raise HarnessConfigError(
            f"harness '{name}' has unknown keys: {', '.join(unknown)}"
        )
    if "interactive" not in mapping:
        raise HarnessConfigError(f"harness '{name}' requires an interactive command")

    headless_prefix = mapping.get("headless_prefix")
    new_session_args = mapping.get("new_session_args")
    resume_args = mapping.get("resume_args")
    return HarnessSpec(
        name=name,
        interactive=_command_list(name, "interactive", mapping["interactive"]),
        headless_prefix=(
            _command_list(name, "headless_prefix", headless_prefix)
            if headless_prefix is not None
            else ()
        ),
        new_session_args=(
            _session_args(name, "new_session_args", new_session_args)
            if new_session_args is not None
            else None
        ),
        resume_args=(
            _session_args(name, "resume_args", resume_args)
            if resume_args is not None
            else None
        ),
    )


def resolve_harness(
    name: str, config_harnesses: Optional[Mapping[str, Mapping[str, Any]]]
) -> HarnessSpec:
    """Resolve one harness by name; config definitions win over built-ins."""

    if config_harnesses and name in config_harnesses:
        return harness_spec_from_config(name, config_harnesses[name])
    if name in BUILTIN_HARNESSES:
        return BUILTIN_HARNESSES[name]
    raise HarnessConfigError(f"unknown harness '{name}'")


def build_headless_argv(
    spec: HarnessSpec,
    prompt: str,
    session_id: Optional[str] = None,
    resume: bool = False,
) -> list:
    if not spec.supports_headless():
        raise HarnessConfigError(
            f"harness '{spec.name}' has no headless_prefix and cannot run prompts"
        )
    argv = list(spec.headless_prefix)
    if session_id is None:
        if resume:
            raise HarnessConfigError(
                f"harness '{spec.name}' cannot resume without a session id"
            )
    elif resume:
        if not spec.supports_resume():
            raise HarnessConfigError(f"harness '{spec.name}' cannot resume sessions")
        argv.extend(_substitute(spec, "resume_args", spec.resume_args, session_id))
    else:
        if not spec.new_session_args:
            raise HarnessConfigError(
                f"harness '{spec.name}' cannot start explicit sessions"
            )
        argv.extend(
            _substitute(spec, "new_session_args", spec.new_session_args, session_id)
        )
    argv.append(prompt)
    return argv


def _substitute(
    spec: HarnessSpec, key: str, args: Tuple[str, ...], session_id: str
) -> Tuple[str, ...]:
    substituted = tuple(item.replace(SESSION_PLACEHOLDER, session_id) for item in args)
    for item in substituted:
        if "{" in item:
            raise HarnessConfigError(
                f"harness '{spec.name}' {key} left an unknown placeholder in {item!r}"
            )
    return substituted


def build_interactive_argv(spec: HarnessSpec) -> list:
    return list(spec.interactive)
