"""Detect and render assistant reply markup: Org mode (default) and Markdown.

The reply format is controlled by the ``reply_format/1`` Prolog fact in
``kb/config.pl``; the prompt tells the agent which markup to emit, and the
desktop renderer accepts both so historical conversations stay readable.
Rendering is deterministic, dependency-free, and escapes HTML first.
"""

from __future__ import annotations

import html
import re
from typing import Optional

_ORG_HEADING_RE = re.compile(r"^\*{1,6}\s+\S")
_MD_HEADING_RE = re.compile(r"^#{1,6}\s+\S")
_ORG_BLOCK_RE = re.compile(r"^\s*#\+", re.IGNORECASE)
_ORG_LINK_RE = re.compile(r"\[\[([^\]\n]+)\]\[([^\]\n]+)\]\]")
_SRC_OPEN_RE = re.compile(r"^\s*#\+BEGIN_SRC\s+(\S*)", re.IGNORECASE)
_SRC_CLOSE_RE = re.compile(r"^\s*#\+END_SRC\s*$", re.IGNORECASE)

_BOLD_RE = re.compile(r"(?<![\w*])\*([^*\n]+)\*(?![\w*])")
_ITALIC_RE = re.compile(r"(?<![\w/])/([^/\n]+)/(?![\w/])")
_UNDERLINE_RE = re.compile(r"(?<![\w_])_([^_\n]+)_(?![\w_])")
_CODE_TILDE_RE = re.compile(r"(?<![\w~])~([^~\n]+)~(?![\w~])")
_CODE_EQUALS_RE = re.compile(r"(?<![\w=])=([^=\n]+)=(?![\w=])")


def detect_markup(text: str) -> str:
    """Return "org" when the text carries Org markers, else "markdown"."""

    if not isinstance(text, str):
        return "markdown"
    for line in text.splitlines():
        if _ORG_BLOCK_RE.match(line):
            return "org"
        if _ORG_HEADING_RE.match(line):
            return "org"
        if _ORG_LINK_RE.search(line):
            return "org"
        if _MD_HEADING_RE.match(line):
            return "markdown"
    return "markdown"


def split_org_blocks(text: str) -> list[tuple[str, str, str]]:
    """Split Org text into ("text", body, "") and ("code", body, lang) segments."""

    segments: list[tuple[str, str, str]] = []
    paragraph: list[str] = []
    language: Optional[str] = None
    code_lines: list[str] = []

    def flush_text() -> None:
        if paragraph:
            segments.append(("text", "\n".join(paragraph), ""))
            paragraph.clear()

    for line in text.splitlines():
        if language is None:
            match = _SRC_OPEN_RE.match(line)
            if match:
                flush_text()
                language = match.group(1) or "code"
                code_lines = []
                continue
            paragraph.append(line)
            continue
        if _SRC_CLOSE_RE.match(line):
            segments.append(("code", "\n".join(code_lines), language))
            language = None
            code_lines = []
            continue
        code_lines.append(line)

    if language is not None:
        segments.append(("code", "\n".join(code_lines), language))
    flush_text()
    return segments


def _inline(text: str) -> str:
    escaped = html.escape(text, quote=False)
    escaped = _ORG_LINK_RE.sub(r'<a href="\1">\2</a>', escaped)
    escaped = _BOLD_RE.sub(r"<strong>\1</strong>", escaped)
    escaped = _ITALIC_RE.sub(r"<em>\1</em>", escaped)
    escaped = _UNDERLINE_RE.sub(r"<u>\1</u>", escaped)
    escaped = _CODE_TILDE_RE.sub(r"<code>\1</code>", escaped)
    escaped = _CODE_EQUALS_RE.sub(r"<code>\1</code>", escaped)
    return escaped


def org_to_html(text: str) -> str:
    """Render Org text (including SRC blocks) to safe HTML."""

    parts: list[str] = []
    for kind, payload, language in split_org_blocks(text):
        if kind == "code":
            parts.append(f"<pre>{html.escape(payload, quote=True)}</pre>")
        else:
            parts.append(_render_text_segment(payload))
    return "\n".join(parts)


def _render_text_segment(text: str) -> str:
    out: list[str] = []
    list_open: Optional[str] = None
    table_rows: list[str] = []
    paragraph: list[str] = []

    def close_list() -> None:
        nonlocal list_open
        if list_open:
            out.append(f"</{list_open}>")
            list_open = None

    def close_table() -> None:
        if table_rows:
            out.append("<table>" + "".join(table_rows) + "</table>")
            table_rows.clear()

    def close_paragraph() -> None:
        if paragraph:
            out.append(f"<p>{'<br>'.join(paragraph)}</p>")
            paragraph.clear()

    for line in text.splitlines():
        stripped = line.strip()
        if not stripped:
            close_list()
            close_table()
            close_paragraph()
            continue

        table_match = re.match(r"^\|(.*)\|$", stripped)
        if table_match:
            close_list()
            close_paragraph()
            cells = [cell.strip() for cell in table_match.group(1).split("|")]
            row = "".join(f"<td>{_inline(cell)}</td>" for cell in cells)
            table_rows.append(f"<tr>{row}</tr>")
            continue

        heading_match = re.match(r"^(\*{1,6})\s+(.*)$", line)
        if heading_match:
            close_list()
            close_table()
            close_paragraph()
            level = min(len(heading_match.group(1)), 6)
            out.append(f"<h{level}>{_inline(heading_match.group(2).strip())}</h{level}>")
            continue

        bullet_match = re.match(r"^[-+]\s+(.*)$", stripped)
        if bullet_match:
            close_table()
            close_paragraph()
            if list_open != "ul":
                close_list()
                out.append("<ul>")
                list_open = "ul"
            out.append(f"<li>{_inline(bullet_match.group(1))}</li>")
            continue

        ordered_match = re.match(r"^(\d+)\.\s+(.*)$", stripped)
        if ordered_match:
            close_table()
            close_paragraph()
            if list_open != "ol":
                close_list()
                out.append("<ol>")
                list_open = "ol"
            out.append(f"<li>{_inline(ordered_match.group(2))}</li>")
            continue

        close_list()
        close_table()
        paragraph.append(_inline(line.strip()))

    close_list()
    close_table()
    close_paragraph()
    return "\n".join(out)


__all__ = [
    "detect_markup",
    "org_to_html",
    "split_org_blocks",
]
