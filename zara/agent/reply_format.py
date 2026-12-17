"""Bounded Org-mode reply normalization for the org reply format.

The prompt guidance asks for Org markup, but a strong configured persona can
still push the model into Markdown. This module applies a deterministic,
bounded cleanup to the final reply. The normalized text is what reaches
memory persistence, the CLI, and task results; the desktop conversation view
renders the raw streamed deltas untouched (renderer-side Org support is
#441). Corrections are reported as sanitized counts by kind; reply content
never reaches logs.

Conversions (conservative, never reflowing paragraphs):
- markdown ``**bold**`` -> org ``*bold*``
- markdown ``*italic*`` -> org ``/italic/`` (only when the reply carries other
  clear Markdown evidence, because a lone ``*text*`` is indistinguishable from
  org bold)
- markdown fenced code blocks -> org ``#+begin_src`` blocks
- markdown ``[text](url)`` links -> org ``[[url][text]]`` (URL-shaped targets
  only; parenthesised targets and overlong labels/URLs stay Markdown rather
  than being corrupted)
Content inside existing org src blocks and backtick code spans is never
touched.
"""

from __future__ import annotations

import re
from typing import Dict, List, Tuple

# Bounded work: replies above this size are returned untouched, and the link
# regex below uses bounded possessive quantifiers plus a literal anchor check
# so scan work stays linear in the input size.
MAX_ORG_NORMALIZE_CHARS = 100_000

_MD_BOLD_RE = re.compile(r"\*\*(\S(?:[^*\n]*\S)?)\*\*")
_MD_FENCE_OPEN_RE = re.compile(r"^```([A-Za-z0-9_+-]*)\s*$")
_MD_SPAN_RE = re.compile(r"(`[^`\n]+`)")
# Possessive, length-capped quantifiers keep the scan linear on degenerate
# input (e.g. thousands of '['). The target class excludes parentheses, so
# parenthesised URLs stay Markdown instead of being truncated at the ')'.
_MD_LINK_RE = re.compile(
    r"(?<!\!)\[([^\]\n]{1,300}+)\]\("
    r"(https?://[^\s()]{1,600}+|www\.[^\s()]{1,600}+|mailto:[^\s()]{1,600}+)\)"
)
# Every link match contains the literal '](', so texts without it skip the
# link regex entirely.
_MD_LINK_ANCHOR = "]("
_ORG_SRC_OPEN_RE = re.compile(r"^\s*#\+BEGIN_SRC\b", re.IGNORECASE)
_ORG_SRC_CLOSE_RE = re.compile(r"^\s*#\+END_SRC\s*$", re.IGNORECASE)

_EMPHASIS_RE = re.compile(
    r"\*\*(\S(?:[^*\n]*\S)?)\*\*|\*(?!\s)([^*\n]+?)(?<!\s)\*"
)
_BOLD_ONLY_RE = re.compile(r"\*\*(\S(?:[^*\n]*\S)?)\*\*")

# Org emphasis-abuse sanitizer (#657): how many emphasis spans a reply may
# keep before the rest are demoted to plain text, and how many non-empty
# non-heading lines may carry emphasis before abuse is detected.
MAX_ORG_KEEP_EMPHASIS = 3
_MAX_ORG_ABUSE_LINE_SHARE = 0.5
_MIN_LINES_FOR_ABUSE = 4

_ORG_EXAMPLE_OPEN_RE = re.compile(r"^\s*#\+BEGIN_EXAMPLE\b", re.IGNORECASE)
_ORG_EXAMPLE_CLOSE_RE = re.compile(r"^\s*#\+END_EXAMPLE\s*$", re.IGNORECASE)
_ORG_HEADING_RE = re.compile(r"^\s*\*{1,6}\s+\S")
_ORG_LITERAL_RE = re.compile(r"^\s*:\s")
_ORG_EMPHASIS_RE = re.compile(r"\*{2,3}(\S(?:[^*\n]*\S)?)\*{2,3}|\*(?!\s)([^*\n]+?)(?<!\s)\*")
_ORG_DOUBLE_RE = re.compile(r"\*{2,3}(\S(?:[^*\n]*\S)?)\*{2,3}")


def _has_markdown_evidence(text: str) -> bool:
    """True when the reply carries unambiguous Markdown markers."""

    if _MD_BOLD_RE.search(text) or (
        _MD_LINK_ANCHOR in text and _MD_LINK_RE.search(text)
    ):
        return True
    in_fence = False
    for line in text.split("\n"):
        if in_fence:
            if line.strip() == "```":
                return True
        elif _MD_FENCE_OPEN_RE.match(line):
            in_fence = True
    return False


def _protected_segments(text: str) -> List[Tuple[bool, str]]:
    """Split into line chunks; existing org src blocks come back protected."""

    segments: List[Tuple[bool, str]] = []
    current: List[str] = []
    protected = False
    for line in text.split("\n"):
        if not protected and _ORG_SRC_OPEN_RE.match(line):
            if current:
                segments.append((False, "\n".join(current)))
                current = []
            protected = True
        current.append(line)
        if protected and _ORG_SRC_CLOSE_RE.match(line):
            segments.append((True, "\n".join(current)))
            current = []
            protected = False
    if current:
        segments.append((protected, "\n".join(current)))
    return segments


def _convert_fences(chunk: str, bump) -> str:
    lines = chunk.split("\n")
    out: List[str] = []
    open_language: str | None = None
    body: List[str] = []
    for line in lines:
        if open_language is None:
            match = _MD_FENCE_OPEN_RE.match(line)
            if match:
                open_language = match.group(1) or "text"
                body = []
                continue
            out.append(line)
            continue
        if line.strip() == "```":
            bump("fence")
            out.append(f"#+begin_src {open_language}")
            out.extend(body)
            out.append("#+end_src")
            open_language = None
            body = []
            continue
        body.append(line)
    if open_language is not None:
        # Unterminated markdown fence: leave the whole chunk as it was.
        return chunk
    return "\n".join(out)


def _convert_inline(chunk: str, italic_enabled: bool, bump) -> str:
    parts = _MD_SPAN_RE.split(chunk)

    def link_replace(match: re.Match) -> str:
        bump("link")
        return f"[[{match.group(2)}][{match.group(1)}]]"

    def emphasis_replace(match: re.Match) -> str:
        bold = match.group(1)
        if bold is not None:
            bump("bold")
            return f"*{bold}*"
        bump("slash_italics")
        return f"/{match.group(2)}/"

    converted = []
    for index, part in enumerate(parts):
        if index % 2 == 1:
            converted.append(part)
            continue
        if _MD_LINK_ANCHOR in part:
            part = _MD_LINK_RE.sub(link_replace, part)
        pattern = _EMPHASIS_RE if italic_enabled else _BOLD_ONLY_RE
        converted.append(pattern.sub(emphasis_replace, part))
    return "".join(converted)


def _convert_chunk(chunk: str, italic_enabled: bool, bump) -> str:
    chunk = _convert_fences(chunk, bump)
    converted = []
    for protected, part in _protected_segments(chunk):
        if protected:
            converted.append(part)
            continue
        converted.append(_convert_inline(part, italic_enabled, bump))
    return "\n".join(converted)


def normalize_org_reply(text: str) -> Tuple[str, Dict[str, int]]:
    """Normalize one reply toward Org markup.

    Returns the text unchanged (with an empty artifact dict) when nothing
    Markdown-shaped is found; otherwise returns the converted text plus a
    sanitized count-per-kind artifact dict for logging.
    """

    if not isinstance(text, str) or not text:
        return text, {}
    if len(text) > MAX_ORG_NORMALIZE_CHARS:
        return text, {}

    artifacts: Dict[str, int] = {}

    def bump(kind: str) -> None:
        artifacts[kind] = artifacts.get(kind, 0) + 1

    italic_enabled = _has_markdown_evidence(text)
    rebuilt = []
    for protected, chunk in _protected_segments(text):
        if protected:
            rebuilt.append(chunk)
            continue
        rebuilt.append(_convert_chunk(chunk, italic_enabled, bump))
    if not artifacts:
        return text, {}
    return "\n".join(rebuilt), artifacts


# ----------------------------------------------------------------------
# Org emphasis-abuse sanitizer (#657)


def _org_emphasis_regions(text: str) -> List[Tuple[bool, str]]:
    """Split into lines; src/example blocks and colon-literal lines come
    back protected. Headings stay unprotected (they are never emphasis) so
    the caller can exempt them explicitly."""

    regions: List[Tuple[bool, str]] = []
    open_kind: str | None = None
    for line in text.split("\n"):
        if open_kind is None:
            if _ORG_SRC_OPEN_RE.match(line):
                open_kind = "src"
            elif _ORG_EXAMPLE_OPEN_RE.match(line):
                open_kind = "example"
            elif _ORG_LITERAL_RE.match(line):
                regions.append((True, line))
                continue
            regions.append((False, line))
            if open_kind == "src" and _ORG_SRC_CLOSE_RE.match(line):
                open_kind = None
            elif open_kind == "example" and _ORG_EXAMPLE_CLOSE_RE.match(line):
                open_kind = None
            continue
        regions.append((True, line))
        if open_kind == "src" and _ORG_SRC_CLOSE_RE.match(line):
            open_kind = None
        elif open_kind == "example" and _ORG_EXAMPLE_CLOSE_RE.match(line):
            open_kind = None
    return regions


def _org_line_emphasis_count(line: str) -> int:
    return len(_ORG_EMPHASIS_RE.findall(line))


def sanitize_org_emphasis(text: str) -> Tuple[str, Dict[str, int]]:
    """Calm gratuitous bold emphasis in an org reply (#657).

    Bounded, deterministic transform that demotes markdown-style ``**bold**``
    to single-star org emphasis and, when emphasis is abused (more than
    MAX_ORG_KEEP_EMPHASIS spans and over half of the prose lines carry
    emphasis), strips the markers from every span beyond the first few in
    document order. Src/example blocks, colon-literal lines, and real org
    headings are never touched; only the markers move, never the words.
    """

    if not isinstance(text, str) or not text:
        return text, {}
    if len(text) > MAX_ORG_NORMALIZE_CHARS:
        return text, {}

    artifacts: Dict[str, int] = {}
    regions = _org_emphasis_regions(text)

    demoted_lines: List[str] = []
    for protected, line in regions:
        if protected or _ORG_HEADING_RE.match(line):
            demoted_lines.append(line)
            continue
        new_line, count = _ORG_DOUBLE_RE.subn(lambda match: f"*{match.group(1)}*", line)
        if count:
            artifacts["demote_double_star"] = (
                artifacts.get("demote_double_star", 0) + count
            )
        demoted_lines.append(new_line)

    prose_lines = [
        (index, line)
        for index, line in enumerate(demoted_lines)
        if line.strip()
        and not (regions[index][0] or _ORG_HEADING_RE.match(line))
    ]
    spans_total = sum(_org_line_emphasis_count(line) for _, line in prose_lines)
    lines_with_emphasis = sum(
        1 for _, line in prose_lines if _org_line_emphasis_count(line) > 0
    )
    abusive = (
        spans_total > MAX_ORG_KEEP_EMPHASIS
        and prose_lines
        and lines_with_emphasis / len(prose_lines) > _MAX_ORG_ABUSE_LINE_SHARE
    )
    if abusive:
        remaining = MAX_ORG_KEEP_EMPHASIS
        for index, line in prose_lines:
            if _org_line_emphasis_count(line) == 0:
                continue

            def strip_emphasis(match: "re.Match[str]") -> str:
                nonlocal remaining
                inner = match.group(1)
                if inner is None:
                    inner = match.group(2) or ""
                if remaining <= 0:
                    return inner
                remaining -= 1
                return f"*{inner}*"

            stripped = _ORG_EMPHASIS_RE.sub(strip_emphasis, line)
            removed = _org_line_emphasis_count(line) - _org_line_emphasis_count(stripped)
            if removed:
                artifacts["demote_abuse"] = artifacts.get("demote_abuse", 0) + removed
                demoted_lines[index] = stripped

    if not artifacts:
        return text, {}
    return "\n".join(demoted_lines), artifacts


__all__ = [
    "MAX_ORG_KEEP_EMPHASIS",
    "MAX_ORG_NORMALIZE_CHARS",
    "normalize_org_reply",
    "sanitize_org_emphasis",
]
