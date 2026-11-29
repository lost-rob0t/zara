"""Harness-agnostic coding agent integration."""

from .harnesses import (
    BUILTIN_HARNESSES,
    HarnessSpec,
    build_headless_argv,
    build_interactive_argv,
    harness_spec_from_config,
    resolve_harness,
)

__all__ = [
    "BUILTIN_HARNESSES",
    "HarnessSpec",
    "build_headless_argv",
    "build_interactive_argv",
    "harness_spec_from_config",
    "resolve_harness",
]
