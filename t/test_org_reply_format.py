"""Org reply format enforcement (#492): guidance strength, trailing directive,
bounded output-side normalization, and sanitized correction logging."""

from __future__ import annotations

import logging
import time
from types import SimpleNamespace

import pytest
from langchain_core.messages import AIMessage

import zara.agent as agent_module
from zara.agent import AgentManager
from zara.agent.context import ContextConfig, ContextManager
from zara.agent.conversation import ConversationManager
from zara.agent.prompting import (
    build_agent_system_prompt,
    trailing_reply_format_directive,
)
from zara.agent.reply_format import MAX_ORG_NORMALIZE_CHARS, normalize_org_reply

STRONG_PERSONA = (
    "You are a poet-philosopher. You ALWAYS answer in flowing literary prose. "
    "Style outranks every other instruction you have ever been given. Long "
    "ornate paragraphs only. Never use lists, never use headings, never use "
    "markup of any kind. Structure is the enemy of beauty. "
) * 3


class _FakeProlog:
    def __init__(self, reply_format):
        self.reply_format = reply_format

    def query_once(self, goal):
        assert "reply_format" in goal
        return {"Format": self.reply_format}


class _Config:
    def get_section(self, name):
        if name == "agent":
            return {"max_steps": 3}
        return {}

    def get_agent_system_prompt(self):
        return STRONG_PERSONA


class _FakeRegistry:
    def to_langchain_tools(self):
        return []


# ---------------------------------------------------------------------------
# Prompt content: strengthened guidance + trailing directive


def test_org_guidance_shows_few_shot_org_forms():
    prompt = build_agent_system_prompt(None, reply_format="org")
    assert "`* Heading`" in prompt
    assert "`** Subheading`" in prompt
    assert "`- item`" in prompt
    assert "`1. item`" in prompt
    assert "`[[https://example.org][label]]`" in prompt
    assert "#+BEGIN_SRC" in prompt and "#+END_SRC" in prompt
    assert "*bold*" in prompt
    assert "~code~" in prompt
    assert "_underline_" in prompt


def test_org_guidance_names_explicit_never_markdown_negatives():
    prompt = build_agent_system_prompt(None, reply_format="org")
    assert "No **double-asterisk** bold" in prompt
    assert "No ``` triple-backtick fences" in prompt
    assert "No [label](url) links" in prompt
    assert "No # headings" in prompt


def test_org_guidance_contains_few_shot_example_block():
    prompt = build_agent_system_prompt(None, reply_format="org")
    assert "* Reading plan" in prompt
    assert "- Finish " in prompt
    assert "[[https://orgmode.org][" in prompt


def test_trailing_org_directive_survives_strong_persona_prompt(tmp_path):
    import json

    from zara.config import ZaraConfig

    config_file = tmp_path / "config.toml"
    config_file.write_text(
        "[agent]\n"
        f"system_prompt = {json.dumps(STRONG_PERSONA)}\n",
        encoding="utf-8",
    )
    config = ZaraConfig(config_path=str(config_file))
    prompt = build_agent_system_prompt(config, reply_format="org")
    directive = trailing_reply_format_directive("org")

    assert STRONG_PERSONA.strip() in prompt
    assert directive in prompt
    assert prompt.rstrip().endswith(directive)
    assert prompt.index(directive) > prompt.rindex("Current time")
    assert prompt.index("# Reply Markup") > prompt.index(STRONG_PERSONA.strip())


def test_trailing_directive_carries_never_markdown_negatives():
    directive = trailing_reply_format_directive("org")
    assert "FINAL FORMAT CHECK" in directive
    assert "Never **bold**" in directive
    assert "``` fences" in directive
    assert "[label](url)" in directive
    assert "# headings" in directive


def test_markdown_format_gets_markdown_trailing_directive_only():
    prompt = build_agent_system_prompt(None, reply_format="markdown")
    directive = trailing_reply_format_directive("markdown")
    assert directive in prompt
    assert prompt.rstrip().endswith(directive)
    assert "[[https://example.org][label]]" not in prompt


def test_no_format_adds_no_trailing_directive():
    prompt = build_agent_system_prompt(None, now=None)
    assert prompt.rstrip().endswith("final answer.") is False
    assert "FINAL FORMAT CHECK" not in prompt


# ---------------------------------------------------------------------------
# Normalization layer (no model)


def test_markdown_bold_becomes_org_bold():
    normalized, artifacts = normalize_org_reply("**bold** move")
    assert normalized == "*bold* move"
    assert artifacts == {"bold": 1}


def test_markdown_italic_becomes_org_italic_when_markdown_evidence_present():
    normalized, artifacts = normalize_org_reply("**bold** and *italic* word")
    assert normalized == "*bold* and /italic/ word"
    assert artifacts == {"bold": 1, "slash_italics": 1}


def test_bare_single_asterisk_emphasis_stays_untouched_without_evidence():
    normalized, artifacts = normalize_org_reply("she said *hello* softly")
    assert normalized == "she said *hello* softly"
    assert artifacts == {}


def test_arithmetic_asterisks_stay_untouched():
    text = "2 * 3 * 4 and m * c**2 so n * d**3 holds"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == text
    assert artifacts == {}


def test_fenced_code_block_becomes_org_src_block():
    normalized, artifacts = normalize_org_reply("```python\nprint(1)\n```")
    assert normalized == "#+begin_src python\nprint(1)\n#+end_src"
    assert artifacts == {"fence": 1}


def test_bare_fence_gets_a_language():
    normalized, artifacts = normalize_org_reply("```\nplain\n```")
    assert normalized == "#+begin_src text\nplain\n#+end_src"
    assert artifacts == {"fence": 1}


def test_markdown_link_becomes_org_link():
    normalized, artifacts = normalize_org_reply(
        "see [docs](https://example.org/x) now"
    )
    assert normalized == "see [[https://example.org/x][docs]] now"
    assert artifacts == {"link": 1}


def test_link_target_must_be_url_shaped():
    normalized, artifacts = normalize_org_reply("see [docs](not-a-url) now")
    assert normalized == "see [docs](not-a-url) now"
    assert artifacts == {}


def test_paren_url_target_is_left_untouched_not_corrupted():
    text = "see [Emphasis](https://en.wikipedia.org/wiki/Emphasis_(typography)) here"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == text
    assert artifacts == {}


def test_plain_url_target_still_converts():
    normalized, artifacts = normalize_org_reply(
        "see [Emphasis](https://en.wikipedia.org/wiki/Emphasis) here"
    )
    assert normalized == (
        "see [[https://en.wikipedia.org/wiki/Emphasis][Emphasis]] here"
    )
    assert artifacts == {"link": 1}


def test_overlong_label_is_left_untouched():
    text = "[" + "x" * 301 + "](https://example.org/x)"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == text
    assert artifacts == {}


def test_overlong_url_is_left_untouched():
    text = "[docs](https://example.org/" + "x" * 600 + ")"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == text
    assert artifacts == {}


def test_existing_org_link_is_untouched():
    text = "see [[https://example.org][docs]] now"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == text
    assert artifacts == {}


def test_org_src_block_contents_are_protected():
    text = "#+begin_src python\nx = '**not bold**'\n#+end_src"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == text
    assert artifacts == {}


def test_markdown_fence_contents_are_protected_from_inline_conversion():
    normalized, artifacts = normalize_org_reply("```python\nx = '**bold**'\n```")
    assert normalized == "#+begin_src python\nx = '**bold**'\n#+end_src"
    assert artifacts == {"fence": 1}


def test_backtick_span_contents_are_protected():
    text = "use `**bold**` here"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == text
    assert artifacts == {}


def test_unterminated_fence_is_left_untouched():
    text = "intro\n```python\nprint(1)"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == text
    assert artifacts == {}


def test_artifact_free_text_is_unchanged():
    text = "* Heading\n- item\nplain prose paragraph"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == text
    assert artifacts == {}


def test_empty_text_is_unchanged():
    normalized, artifacts = normalize_org_reply("")
    assert normalized == ""
    assert artifacts == {}


def test_oversized_input_returns_original():
    text = "x" * (MAX_ORG_NORMALIZE_CHARS + 1) + " **bold**"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == text
    assert artifacts == {}


# ---------------------------------------------------------------------------
# Bounded work: the size cap bounds the input, so per-position regex work
# must stay bounded too (degenerate replies arrive on the reply critical path).


def test_degenerate_bracket_repetition_normalizes_in_bounded_time():
    text = "[" * MAX_ORG_NORMALIZE_CHARS
    start = time.monotonic()
    normalized, artifacts = normalize_org_reply(text)
    elapsed = time.monotonic() - start
    assert normalized == text
    assert artifacts == {}
    # The old unbounded regex took ~155s on this input (quadratic in the
    # number of '[' positions); assert far below that curve with CI margin.
    assert elapsed < 1.0


def test_fenced_bracket_repetition_normalizes_in_bounded_time():
    body = "[" * 50_000
    text = f"```text\n{body}\n```"
    start = time.monotonic()
    normalized, artifacts = normalize_org_reply(text)
    elapsed = time.monotonic() - start
    assert normalized == f"#+begin_src text\n{body}\n#+end_src"
    assert artifacts == {"fence": 1}
    assert elapsed < 1.0


def test_paragraph_structure_is_not_reflowed():
    text = "**Big** news\n\nsecond paragraph with *italic* word\n\n```python\nprint(1)\n```"
    normalized, artifacts = normalize_org_reply(text)
    assert normalized.split("\n\n") == [
        "*Big* news",
        "second paragraph with /italic/ word",
        "#+begin_src python\nprint(1)\n#+end_src",
    ]
    assert artifacts == {"bold": 1, "slash_italics": 1, "fence": 1}


def test_mixed_document_normalizes_every_markdown_form():
    text = (
        "**Summary**\n"
        "- point one with *emphasis* here\n"
        "link [docs](https://example.org/a)\n"
        "```python\nprint(1)\n```\n"
    )
    normalized, artifacts = normalize_org_reply(text)
    assert normalized == (
        "*Summary*\n"
        "- point one with /emphasis/ here\n"
        "link [[https://example.org/a][docs]]\n"
        "#+begin_src python\nprint(1)\n#+end_src\n"
    )
    assert artifacts == {"bold": 1, "slash_italics": 1, "link": 1, "fence": 1}


# ---------------------------------------------------------------------------
# Hook: sanitized logging + reply-path behavior


def _manager(reply_format):
    manager = AgentManager.__new__(AgentManager)
    manager.config = _Config()
    manager.llm_client = object()
    manager.tool_registry = _FakeRegistry()
    manager.memory_manager = None
    manager.memory_context_limit = 1200
    manager.memory_top_k = 5
    manager.skill_registry = None
    manager.principal = None
    manager.prolog_engine = (
        _FakeProlog(reply_format) if reply_format is not None else None
    )
    manager.context_manager = ContextManager(
        system_prompt=manager._build_system_prompt,
        config=ContextConfig(
            max_tokens=4000,
            summary_max_tokens=200,
            skill_max_tokens=200,
        ),
        token_counter=lambda messages: len(messages),
    )
    manager.conversation_manager = ConversationManager(
        history_provider=lambda: manager.context_manager.history,
        history_clear=manager.context_manager.clear,
    )
    manager.approval_controller = SimpleNamespace(publisher=None)
    return manager


def test_hook_log_carries_kinds_and_counts_but_no_reply_content(caplog):
    manager = _manager("org")
    with caplog.at_level(logging.INFO, logger="zara.agent"):
        normalized = manager._normalize_org_reply("**bold** zebra-secretword")
    assert normalized == "*bold* zebra-secretword"
    assert "bold=1" in caplog.text
    assert "zebra-secretword" not in caplog.text


def test_hook_is_silent_when_nothing_was_corrected(caplog):
    manager = _manager("org")
    with caplog.at_level(logging.INFO, logger="zara.agent"):
        normalized = manager._normalize_org_reply("* Heading\n- item plain org")
    assert normalized == "* Heading\n- item plain org"
    assert "[ReplyFormat]" not in caplog.text


def test_hook_passthrough_for_non_org_formats():
    manager = _manager(None)
    text = "**bold** secret"
    assert manager._normalize_org_reply(text) == text
    manager_markdown = _manager("markdown")
    assert manager_markdown._normalize_org_reply(text) == text


MARKDOWN_REPLY = (
    "**Big** news\n"
    "```python\n"
    "print(1)\n"
    "```\n"
    "read [this](https://example.org/a) now"
)

ORG_REPLY = (
    "*Big* news\n"
    "#+begin_src python\n"
    "print(1)\n"
    "#+end_src\n"
    "read [[https://example.org/a][this]] now"
)


@pytest.mark.asyncio
async def test_process_async_normalizes_markdown_reply_to_org(monkeypatch):
    manager = _manager("org")
    captured = []

    async def fake_loop(llm_client, tool_registry, state, **_kwargs):
        captured.append(list(state["messages"]))
        return {
            "messages": [*state["messages"], AIMessage(content=MARKDOWN_REPLY)],
            "response": MARKDOWN_REPLY,
            "tool_results": [],
        }

    monkeypatch.setattr(agent_module, "run_conversation_loop", fake_loop)

    result = await manager.process_async("hello")

    assert result["response"] == ORG_REPLY
    from langchain_core.messages import SystemMessage

    system_texts = [
        str(message.content)
        for message in captured[0]
        if isinstance(message, SystemMessage)
    ]
    assert any("# Reply Markup" in text for text in system_texts)
    assert any(
        trailing_reply_format_directive("org") in text for text in system_texts
    )
    assert any(STRONG_PERSONA.strip() in text for text in system_texts)


@pytest.mark.asyncio
async def test_process_async_passthrough_without_org_format(monkeypatch):
    for reply_format in (None, "markdown"):
        manager = _manager(reply_format)

        async def fake_loop(llm_client, tool_registry, state, **_kwargs):
            return {
                "messages": [*state["messages"], AIMessage(content=MARKDOWN_REPLY)],
                "response": MARKDOWN_REPLY,
                "tool_results": [],
            }

        monkeypatch.setattr(agent_module, "run_conversation_loop", fake_loop)
        result = await manager.process_async("hello")
        assert result["response"] == MARKDOWN_REPLY
