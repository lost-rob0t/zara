"""Detect and render assistant reply markup: Org mode (default) and Markdown.

The reply format is controlled by the ``reply_format/1`` Prolog fact in
``kb/config.pl``; the prompt tells the agent which markup to emit, and the
desktop renderer accepts both so historical conversations stay readable.
Rendering is deterministic and escapes HTML first. Code highlighting uses
Pygments when importable and falls back to a plain escaped ``<pre>``.
"""

from __future__ import annotations

import html
import re
from collections.abc import Mapping
from functools import lru_cache
from typing import Optional

try:
    from pygments import highlight as _pygments_highlight
    from pygments.formatters import HtmlFormatter
    from pygments.lexers import get_lexer_by_name
    from pygments.style import Style
    from pygments.token import Token
except ImportError:
    _pygments_highlight = None

from zara.desktop.theme import resolve_theme

_ORG_HEADING_RE = re.compile(r"^\*{1,6}\s+\S")
_MD_HEADING_RE = re.compile(r"^#{1,6}\s+\S")
_ORG_BLOCK_RE = re.compile(r"^\s*#\+", re.IGNORECASE)
_ORG_LINK_RE = re.compile(r"\[\[([^\]\n]+)\]\[([^\]\n]+)\]\]")
_ORG_TABLE_RE = re.compile(r"^\s*\|.+\|\s*$")
_SRC_OPEN_RE = re.compile(r"^\s*#\+BEGIN_SRC\s+(\S*)", re.IGNORECASE)
_SRC_CLOSE_RE = re.compile(r"^\s*#\+END_SRC\s*$", re.IGNORECASE)
_EXAMPLE_OPEN_RE = re.compile(r"^\s*#\+BEGIN_EXAMPLE\s*$", re.IGNORECASE)
_EXAMPLE_CLOSE_RE = re.compile(r"^\s*#\+END_EXAMPLE\s*$", re.IGNORECASE)
_RESULTS_RE = re.compile(r"^\s*#\+RESULTS:?\s*(.*)$", re.IGNORECASE)
_DRAWER_OPEN_RE = re.compile(r"^:\w+:$")
_DRAWER_CLOSE_RE = re.compile(r"^:END:$", re.IGNORECASE)
_SEPARATOR_CELL_RE = re.compile(r"^[-+ :]*$")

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
        if _ORG_TABLE_RE.match(line):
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


_DIFF_LINE_ROLES = (
    ("+++", "text_muted"),
    ("---", "text_muted"),
    ("@@", "primary"),
    ("+", "active"),
    ("-", "danger"),
)


def highlight_diff(diff_text: str, theme_key: str = "outrun") -> str:
    """Render a unified diff as themed HTML with +/- line coloring (#643).

    Line colors reuse the same resolved theme roles the code-token machinery
    uses: added lines take the ``active`` role, removed lines ``danger``,
    hunk markers ``primary``, file headers stay muted, and context lines
    keep the plain text color.
    """

    colors = resolve_theme(theme_key).colors
    rendered = []
    for line in (diff_text or "").splitlines() or [""]:
        color = colors["text"]
        for prefix, role in _DIFF_LINE_ROLES:
            if line.startswith(prefix):
                color = colors[role]
                break
        rendered.append(
            f'<span style="color:{color};">{html.escape(line, quote=True)}</span>'
        )
    return "<pre>" + "<br>".join(rendered) + "</pre>"


def highlight_code(code: str, language: str, theme_key: str = "outrun") -> str:
    """Render code as Pygments HTML tinted for one desktop theme.

    Token colors derive from ``resolve_theme(theme_key)`` following the
    ``PrologHighlighter`` role mapping; the formatter paints no background
    so the themed ``zaraCodeEditor`` stylesheet shows through. Falls back
    to a plain escaped ``<pre>`` without pygments, on unknown languages,
    and on highlighting errors.
    """

    plain = f"<pre>{html.escape(code or '', quote=True)}</pre>"
    if _pygments_highlight is None or not code:
        return plain
    try:
        lexer = get_lexer_by_name(language or "")
    except Exception:
        return plain
    try:
        formatter = HtmlFormatter(noclasses=True, style=_theme_style(theme_key))
        return _pygments_highlight(code, lexer, formatter)
    except Exception:
        return plain


# Pygments token roots mapped to semantic role names, mirroring the
# PrologHighlighter convention on dark themes.
_TOKEN_ROLES = (
    (Token.Keyword, "keyword"),
    (Token.Operator, "operator"),
    (Token.String, "string"),
    (Token.Number, "number"),
    (Token.Comment, "comment"),
    (Token.Name.Function, "callable"),
    (Token.Name.Class, "callable"),
    (Token.Error, "error"),
    (Token.Name, "name"),
    (Token.Text, "name"),
)

# Fixed readable palette for light grounds; strings/numbers/names keep
# PrologHighlighter's light-branch colors, comments stay theme-muted.
_LIGHT_TOKEN_COLORS = {
    "keyword": "#0969DA",
    "operator": "#0969DA",
    "string": "#8A5A00",
    "number": "#8250DF",
    "callable": "#116329",
    "error": "#C2410C",
}


def _is_light_ground(color: str) -> bool:
    value = color.lstrip("#")
    if len(value) != 6:
        return False
    try:
        red, green, blue = (int(value[i : i + 2], 16) for i in (0, 2, 4))
    except ValueError:
        return False
    return (0.2126 * red + 0.7152 * green + 0.0722 * blue) / 255 > 0.5


def _token_colors(colors: Mapping[str, str]) -> dict[str, str]:
    if _is_light_ground(colors["ground"]):
        palette = dict(_LIGHT_TOKEN_COLORS)
        palette["comment"] = colors["text_muted"]
        palette["name"] = colors["text"]
        return palette
    return {
        "keyword": colors["primary"],
        "operator": colors["primary"],
        "string": colors["active"],
        "number": colors["primary_hover"],
        "comment": colors["text_muted"],
        "callable": colors["primary"],
        "error": colors["danger"],
        "name": colors["text"],
    }


@lru_cache(maxsize=None)
def _theme_style(theme_key: str):
    """Build one transparent-background Pygments style per resolved theme."""

    theme = resolve_theme(theme_key)
    token_styles = _token_colors(theme.colors)
    return type(
        "ZaraThemeCodeStyle",
        (Style,),
        {
            "styles": {token: token_styles[role] for token, role in _TOKEN_ROLES},
            "background_color": None,
            "highlight_color": None,
            "name": f"zara-theme-{theme.key}",
        },
    )


def _render_text_segment(text: str) -> str:
    out: list[str] = []
    list_open: Optional[str] = None
    table_rows: list[str] = []
    table_header_done = False
    paragraph: list[str] = []
    pre_lines: list[str] = []
    pre_mode: Optional[str] = None
    drawer_open = False

    def close_list() -> None:
        nonlocal list_open
        if list_open:
            out.append(f"</{list_open}>")
            list_open = None

    def close_table() -> None:
        nonlocal table_header_done
        if table_rows:
            out.append("<table>" + "".join(table_rows) + "</table>")
            table_rows.clear()
            table_header_done = False

    def close_paragraph() -> None:
        if paragraph:
            out.append(f"<p>{'<br>'.join(paragraph)}</p>")
            paragraph.clear()

    def flush_pre() -> None:
        nonlocal pre_mode, pre_lines
        close_list()
        close_table()
        close_paragraph()
        if pre_lines:
            content = "\n".join(pre_lines)
            out.append(f"<pre>{html.escape(content, quote=True)}</pre>")
        pre_lines = []
        pre_mode = None

    for line in text.splitlines():
        stripped = line.strip()

        if drawer_open:
            if _DRAWER_CLOSE_RE.match(stripped) or not stripped:
                drawer_open = False
            continue

        if pre_mode == "example":
            if _EXAMPLE_CLOSE_RE.match(line):
                flush_pre()
            else:
                pre_lines.append(line.rstrip())
            continue

        if pre_mode == "results":
            if not stripped:
                flush_pre()
                continue
            if (
                _ORG_HEADING_RE.match(line)
                or _ORG_BLOCK_RE.match(line)
                or _DRAWER_OPEN_RE.match(stripped)
            ):
                flush_pre()
            else:
                content = stripped[2:] if stripped.startswith(": ") else stripped
                pre_lines.append(content)
                continue

        if not stripped:
            close_list()
            close_table()
            close_paragraph()
            continue

        if _DRAWER_CLOSE_RE.match(stripped):
            continue

        if _DRAWER_OPEN_RE.match(stripped):
            close_list()
            close_table()
            close_paragraph()
            drawer_open = True
            continue

        if _EXAMPLE_OPEN_RE.match(line):
            flush_pre()
            pre_mode = "example"
            continue

        if _EXAMPLE_CLOSE_RE.match(line):
            continue

        results_match = _RESULTS_RE.match(line)
        if results_match:
            flush_pre()
            pre_mode = "results"
            seed = results_match.group(1).strip()
            if seed:
                pre_lines.append(seed)
            continue

        table_match = re.match(r"^\|(.*)\|$", stripped)
        if table_match:
            close_list()
            close_paragraph()
            cells = [cell.strip() for cell in table_match.group(1).split("|")]
            if all(_SEPARATOR_CELL_RE.match(cell) for cell in cells):
                continue
            tag = "th" if not table_header_done else "td"
            row = "".join(f"<{tag}>{_inline(cell)}</{tag}>" for cell in cells)
            table_rows.append(f"<tr>{row}</tr>")
            table_header_done = True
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

    flush_pre()
    return "\n".join(out)


__all__ = [
    "detect_markup",
    "highlight_code",
    "org_to_html",
    "split_org_blocks",
]
