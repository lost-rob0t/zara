"""Prompt self-naming contract (#446).

The assistant must not be told its own name inside response-shaping
instructions: naming the assistant in the prompts invites "Zara"
self-references in chat responses. Persona tone is part of the contract
and must survive any future prompt edit.
"""

from __future__ import annotations

from zara.agent.prompting import (
    DEFAULT_AGENT_SYSTEM_PROMPT,
    build_agent_system_prompt,
    reply_format_guidance,
)
from zara.llm import LLMClient


SELF_NAMES = ("Zara", "Zarathustra")


def assert_no_self_naming(text: str, label: str) -> None:
    for name in SELF_NAMES:
        assert name not in text, f"{label} names the assistant ({name})"


def test_default_agent_prompt_has_no_self_naming():
    assert_no_self_naming(DEFAULT_AGENT_SYSTEM_PROMPT, "DEFAULT_AGENT_SYSTEM_PROMPT")


def test_llm_default_system_prompt_has_no_self_naming():
    assert_no_self_naming(
        LLMClient._default_system_prompt(), "LLMClient._default_system_prompt"
    )


def test_reply_format_guidance_has_no_self_naming():
    for reply_format in (None, "org", "markdown"):
        assert_no_self_naming(
            reply_format_guidance(reply_format),
            f"reply_format_guidance({reply_format!r})",
        )


def test_persona_tone_is_preserved():
    for word in ("wise", "direct", "strong", "creative", "philosophical"):
        assert word in DEFAULT_AGENT_SYSTEM_PROMPT.lower()
    llm_prompt = LLMClient._default_system_prompt()
    for word in ("wisdom", "directness", "strength", "creativity", "philosophical"):
        assert word in llm_prompt.lower()


def test_build_agent_system_prompt_inherits_the_contract():
    for reply_format in (None, "org", "markdown"):
        prompt = build_agent_system_prompt(None, reply_format=reply_format)
        assert_no_self_naming(
            prompt, f"build_agent_system_prompt(reply_format={reply_format!r})"
        )


GROUNDING_ANCHORS = (
    "appeared in a tool result",
    "found nothing usable",
    "unverified or speculative",
    "outside this session",
    "zara_truncated",
)

LOOP_ANCHORS = (
    "exactly one stated variable",
    "diagnostic or health tool",
    "Start reads bounded",
    "state the reading you chose",
)

POLICY_ANCHORS = GROUNDING_ANCHORS + LOOP_ANCHORS


def _missing_policy_anchors(prompt: str) -> list[str]:
    return [anchor for anchor in POLICY_ANCHORS if anchor not in prompt]


class OverrideConfig:
    def get_agent_system_prompt(self):
        return "You are a fully custom persona with your own operating rules."


def test_built_prompt_carries_the_grounding_and_loop_policy():
    prompt = build_agent_system_prompt(None)

    assert _missing_policy_anchors(prompt) == []


def test_policy_block_survives_a_custom_system_prompt_override():
    prompt = build_agent_system_prompt(OverrideConfig())

    assert "fully custom persona" in prompt
    assert _missing_policy_anchors(prompt) == []


def test_policy_block_keeps_reply_format_composition():
    for reply_format in (None, "org", "markdown"):
        prompt = build_agent_system_prompt(None, reply_format=reply_format)
        assert _missing_policy_anchors(prompt) == []
    for reply_format in ("org", "markdown"):
        prompt = build_agent_system_prompt(None, reply_format=reply_format)
        assert "FINAL FORMAT CHECK" in prompt
