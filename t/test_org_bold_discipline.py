"""Org formatting discipline (#657): guidance in the org instruction path and
the bounded emphasis sanitizer that demotes gratuitous bold abuse without
ever touching code blocks, literal regions, or real headings."""

from __future__ import annotations

from types import SimpleNamespace

from zara.agent.prompting import reply_format_guidance
from zara.agent.reply_format import (
    MAX_ORG_NORMALIZE_CHARS,
    sanitize_org_emphasis,
)


# -- Guidance ------------------------------------------------------------


def test_org_guidance_carries_bold_discipline():
    guidance = reply_format_guidance("org")
    lowered = guidance.lower()
    assert "sparingly" in lowered
    assert "plain" in lowered
    assert "heading" in lowered


# -- Sanitizer: inline ** demotion ---------------------------------------


def test_double_star_emphasis_is_demoted_to_single_star():
    text = "This is **important** context."
    sanitized, artifacts = sanitize_org_emphasis(text)
    assert "This is *important* context." == sanitized
    assert artifacts.get("demote_double_star") == 1


def test_spared_emphasis_leaves_single_star_untouched_when_scarce():
    text = "One *emphasis* is fine."
    sanitized, artifacts = sanitize_org_emphasis(text)
    assert sanitized == text
    assert not artifacts


# -- Sanitizer: abuse demotion -------------------------------------------


def overused_bold_reply() -> str:
    lines = []
    for index in range(1, 13):
        lines.append(f"Point {index}: *bold claim {index}* follows plain support text.")
    return "\n".join(lines)


def test_bold_abuse_beyond_the_kept_budget_is_demoted():
    text = overused_bold_reply()
    sanitized, artifacts = sanitize_org_emphasis(text)
    assert sanitized.count("*bold claim") <= 3
    assert "bold claim 1*" in sanitized
    assert "*bold claim 12*" not in sanitized
    assert "bold claim 12" in sanitized, "demotion keeps the words, drops the markers"
    assert artifacts.get("demote_abuse", 0) >= 9


def test_abuse_budget_keeps_the_first_spans_in_order():
    text = overused_bold_reply()
    sanitized, _ = sanitize_org_emphasis(text)
    kept = [line for line in sanitized.split("\n") if "*" in line]
    assert [line.split(":")[0] for line in kept] == ["Point 1", "Point 2", "Point 3"]


# -- Sanitizer: protected regions ----------------------------------------


def test_src_blocks_keep_their_double_star_content():
    text = (
        "Normal line with **loud** text.\n"
        "#+BEGIN_SRC python\n"
        'pattern = "**not emphasis**"\n'
        "#+END_SRC\n"
        "Tail line with **also loud** text.\n"
    )
    sanitized, _ = sanitize_org_emphasis(text)
    assert 'pattern = "**not emphasis**"' in sanitized
    assert "Normal line with *loud* text." in sanitized
    assert "Tail line with *also loud* text." in sanitized


def test_example_blocks_are_never_touched():
    text = (
        "#+BEGIN_EXAMPLE\n"
        "** Heading inside example\n"
        "**bold** inside example\n"
        "#+END_EXAMPLE\n"
        "**demoted** outside\n"
    )
    sanitized, _ = sanitize_org_emphasis(text)
    example = sanitized.split("#+BEGIN_EXAMPLE", 1)[1].split("#+END_EXAMPLE", 1)[0]
    assert "**bold** inside example" in example
    assert "** Heading inside example" in example
    assert "*demoted* outside" in sanitized


def test_indented_literal_lines_are_protected():
    text = (
        "Summary with **emphasis**.\n"
        ": :literal**kept**line\n"
        "Closing **loud** line.\n"
    )
    sanitized, _ = sanitize_org_emphasis(text)
    assert ":literal**kept**line" in sanitized
    assert "Summary with *emphasis*." in sanitized


def test_org_headings_survive_sanitizing():
    text = (
        "* Main heading\n"
        "** Subheading stays\n"
        "Body with **real** emphasis.\n"
    )
    sanitized, _ = sanitize_org_emphasis(text)
    assert "* Main heading" in sanitized
    assert "** Subheading stays" in sanitized
    assert "Body with *real* emphasis." in sanitized


def test_heading_line_emphasis_is_exempt_from_abuse_budget():
    lines = [f"* Heading {index} *marker*" for index in range(1, 15)]
    text = "\n".join(lines)
    sanitized, artifacts = sanitize_org_emphasis(text)
    assert sanitized == text
    assert not artifacts


# -- Sanitizer: bounded work ---------------------------------------------


def test_oversized_replies_are_returned_untouched():
    text = ("**loud** line\n" * (MAX_ORG_NORMALIZE_CHARS // 12 + 10))
    sanitized, artifacts = sanitize_org_emphasis(text)
    assert sanitized == text
    assert not artifacts


def test_non_string_input_is_returned_unchanged():
    assert sanitize_org_emphasis(None) == (None, {})
    assert sanitize_org_emphasis("") == ("", {})


# -- Before/after real sample --------------------------------------------


def test_formatting_heavy_sample_is_calmed_without_losing_words():
    before = (
        "* Sprint status\n\n"
        "** Bold intro sentence that should stay loud once.**\n\n"
        "- **Backend:** *migrated* the ingest path\n"
        "- **Frontend:** *rewired* the composer\n"
        "- **Tests:** *added* coverage for gaps\n"
        "- **Docs:** *updated* the wiki\n"
        "- **CI:** *fixed* the flake\n\n"
        "** Next steps are bold too **\n"
        "Plain closing paragraph.\n"
        "#+BEGIN_SRC org\n"
        "** literal bold in code **\n"
        "#+END_SRC\n"
    )
    sanitized, artifacts = sanitize_org_emphasis(before)

    for phrase in (
        "migrated",
        "rewired",
        "added",
        "updated",
        "fixed",
        "Bold intro sentence",
        "Next steps are bold too",
        "literal bold in code",
    ):
        assert phrase in sanitized, f"sanitizer must keep content: {phrase}"
    assert "literal bold in code" in sanitized.split("#+BEGIN_SRC", 1)[1]
    assert artifacts.get("demote_abuse", 0) + artifacts.get("demote_double_star", 0) > 0


# -- Runtime wiring -------------------------------------------------------


class _OrgFormatEngine:
    def query_once(self, goal):
        if "reply_format" in goal:
            return {"Format": "org"}
        return None


class _Config:
    def __init__(self, sanitizer=True) -> None:
        self._sanitizer = sanitizer

    def get_section(self, name):
        if name == "agent":
            return {"org_bold_sanitizer": self._sanitizer}
        return {}

    def get_agent_system_prompt(self):
        return None


def make_org_manager(config=None):
    from zara.agent import AgentManager

    manager = AgentManager.__new__(AgentManager)
    manager.config = config or _Config()
    manager.prolog_engine = _OrgFormatEngine()
    return manager


def test_org_reply_path_applies_the_sanitizer():
    manager = make_org_manager()
    result = manager._normalize_org_reply("Reply with **loud** text.")
    assert "*loud*" in result
    assert "**loud**" not in result


def test_sanitizer_can_be_disabled_by_config():
    manager = make_org_manager(_Config(sanitizer=False))
    abused = "\n".join(
        f"Point {index}: *bold claim {index}* follows plain support text."
        for index in range(1, 13)
    )
    result = manager._normalize_org_reply(abused)
    assert "*bold claim 12*" in result


def test_sanitizer_demotes_abuse_when_enabled():
    manager = make_org_manager(_Config(sanitizer=True))
    abused = "\n".join(
        f"Point {index}: *bold claim {index}* follows plain support text."
        for index in range(1, 13)
    )
    result = manager._normalize_org_reply(abused)
    assert sanitized_bold_spans(result) <= 3


def sanitized_bold_spans(text: str) -> int:
    import re

    return len(re.findall(r"\*bold claim \d+\*", text))


def test_non_org_format_never_sanitizes():
    manager = make_org_manager()
    manager.prolog_engine = SimpleNamespace(
        query_once=lambda goal: {"Format": "markdown"} if "reply_format" in goal else None
    )
    result = manager._normalize_org_reply("Reply with **bold** text.")
    assert result == "Reply with **bold** text."
