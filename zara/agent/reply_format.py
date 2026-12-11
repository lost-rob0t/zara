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


__all__ = ["MAX_ORG_NORMALIZE_CHARS", "normalize_org_reply"]
