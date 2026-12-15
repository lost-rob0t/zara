"""Desktop chat Org rendering: tables, drawers, results, and highlighted src blocks."""

from __future__ import annotations

import os
import re

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtCore import Qt
from PySide6.QtWidgets import QApplication

from zara.desktop.chat_widgets import MessageWidget
from zara.desktop.conversation import MessageRecord, MessageRole, MessageStatus
from zara.desktop.org_markup import detect_markup, highlight_code, org_to_html, split_org_blocks


TABLE_ONLY = "| Name | Count |\n|------+-------|\n| alpha | 2 |"


def make_record(**overrides):
    fields = dict(
        id="m1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.ASSISTANT,
        content=TABLE_ONLY,
        status=MessageStatus.COMPLETE,
        created_at="now",
        updated_at="now",
    )
    fields.update(overrides)
    return MessageRecord(**fields)


def test_detect_markup_table_only_reply_is_org():
    assert detect_markup(TABLE_ONLY) == "org"
    assert detect_markup("| a | b |") == "org"


def test_org_to_html_table_separator_rows_skipped_and_header_cells():
    html = org_to_html(TABLE_ONLY)
    assert "<table>" in html
    assert "<th>Name</th>" in html and "<th>Count</th>" in html
    assert "<td>alpha</td>" in html and "<td>2</td>" in html
    assert "<tr><th>" in html
    assert "-+-" not in html
    assert "<td></td>" not in html
    assert html.count("<tr>") == 2


def test_org_to_html_table_leading_separator_row_skipped():
    html = org_to_html("|---+---|\n| a | b |\n| 1 | 2 |")
    assert "<th>a</th>" in html
    assert "<td>1</td>" in html
    assert html.count("<tr>") == 2


def test_org_to_html_table_inline_markup_in_cells():
    org = "| *bold* | /em/ |\n|---+---|\n| =code= | plain |"
    html = org_to_html(org)
    assert "<th><strong>bold</strong></th>" in html
    assert "<th><em>em</em></th>" in html
    assert "<td><code>code</code></td>" in html


def test_org_to_html_drawer_blocks_hidden():
    org = (
        ":PROPERTIES:\n"
        ":header-args: :tangle yes\n"
        ":END:\n"
        "* Result\n"
        "content here\n"
    )
    html = org_to_html(org)
    assert "PROPERTIES" not in html
    assert "header-args" not in html
    assert "<h1>Result</h1>" in html
    assert "content here" in html


def test_org_to_html_unterminated_drawer_ends_at_blank_line():
    org = ":PROPERTIES:\n:custom: value\n\nvisible after\n"
    html = org_to_html(org)
    assert "visible after" in html
    assert "custom" not in html


def test_org_to_html_stray_end_marker_skipped_without_hiding_content():
    org = "* Head\n:END:\nvisible content\n"
    html = org_to_html(org)
    assert "<h1>Head</h1>" in html
    assert "visible content" in html


def test_org_to_html_results_block_preformatted():
    org = "* Output\n#+RESULTS:\n: 2 < 3\n"
    html = org_to_html(org)
    assert "<pre>" in html
    assert "2 &lt; 3" in html
    assert "<b>" not in html
    assert "+RESULTS" not in html
    assert "<h1>Output</h1>" in html


def test_org_to_html_results_block_spans_multiple_lines_until_blank():
    org = "#+RESULTS:\n: line one\n: line two\n\nafter"
    html = org_to_html(org)
    assert "<pre>line one\nline two</pre>" in html
    assert "<pre>after" not in html
    assert "after" in html


def test_org_to_html_example_block_preformatted():
    org = "#+BEGIN_EXAMPLE\necho \"<hello>\"\n#+END_EXAMPLE\n"
    html = org_to_html(org)
    assert "<pre>" in html
    assert "&lt;hello&gt;" in html
    assert "<hello>" not in html
    assert "+BEGIN_EXAMPLE" not in html


def test_org_to_html_escapes_html_in_plain_text():
    html = org_to_html("* Title\n<script>alert(1)</script>")
    assert "<script>" not in html
    assert "&lt;script&gt;" in html


def test_highlight_code_python_produces_colored_spans():
    html = highlight_code("def f():\n    return 1", "python")
    assert "style=" in html
    assert "<span" in html
    plain = re.sub(r"<[^>]+>", "", html)
    assert "def f():" in plain
    assert "return 1" in plain


def test_highlight_code_unknown_language_falls_back_to_escaped_pre():
    html = highlight_code("<script>alert(1)</script>", "definitely-not-a-language")
    assert html.startswith("<pre>")
    assert html.endswith("</pre>")
    assert "&lt;script&gt;" in html
    assert "<script>" not in html
    assert 'class="highlight"' not in html


def test_highlight_code_empty_language_falls_back():
    html = highlight_code("print(1)", "")
    assert html.startswith("<pre>")
    assert html.endswith("</pre>")


def test_highlight_code_escapes_html_in_code():
    html = highlight_code('print("<b>&amp;")', "python")
    assert "<b>" not in html
    assert "&lt;b&gt;" in html


def test_highlight_code_empty_code_returns_plain_pre():
    assert highlight_code("", "python") == "<pre></pre>"


def test_highlight_code_without_pygments_falls_back(monkeypatch):
    from zara.desktop import org_markup

    monkeypatch.setattr(org_markup, "_pygments_highlight", None)
    html = org_markup.highlight_code("print(1)", "python")
    assert html == "<pre>print(1)</pre>"


def test_highlight_code_highlighter_failure_falls_back(monkeypatch):
    from zara.desktop import org_markup

    def boom(code, lexer, formatter):
        raise RuntimeError("pygments exploded")

    monkeypatch.setattr(org_markup, "_pygments_highlight", boom)
    html = org_markup.highlight_code("print(1)", "python")
    assert html == "<pre>print(1)</pre>"


def test_highlight_code_dark_theme_maps_tokens_to_theme_roles():
    html = highlight_code(
        'def f():\n    # trailing note\n    return "payload"', "python", "outrun"
    )
    assert "color: #E21CF2" in html  # keyword -> primary
    assert "color: #FFD166" in html  # string -> active
    assert "color: #EAF2FF" in html  # name -> text
    assert "color: #8D9DBA" in html  # comment -> text_muted


def test_highlight_code_numbers_use_primary_hover():
    html = highlight_code("x = 42", "python", "outrun")
    assert "color: #B56DFF" in html


def test_highlight_code_paints_no_builtin_background():
    html = highlight_code('x = "y"', "python", "outrun")
    assert "background" not in html
    assert "#f8f8f8" not in html


def test_highlight_code_light_theme_uses_fixed_readable_palette():
    html = highlight_code(
        'def f():\n    # note\n    value = 1\n    return "hi"', "python", "light"
    )
    assert "color: #0969DA" in html  # keyword
    assert "color: #8A5A00" in html  # string
    assert "color: #8250DF" in html  # number
    assert "color: #116329" in html  # function name
    assert "color: #555C70" in html  # comment -> light text_muted
    assert "background" not in html


def test_highlight_code_white_ground_theme_stays_readable():
    html = highlight_code('print("hi")  # note', "python", "chatgpt-neutral")
    assert "color: #8A5A00" in html
    assert "color: #5F6368" in html  # comment -> chatgpt-neutral text_muted
    assert "background" not in html


def test_highlight_code_unknown_theme_falls_back_to_outrun():
    default = highlight_code('x = "hi"', "python")
    themed = highlight_code('x = "hi"', "python", "not-a-theme")
    assert themed == default
    assert "color: #FFD166" in themed


def test_org_to_html_ordered_lists_render():
    html = org_to_html("1. first\n2. second")
    assert "<ol>" in html
    assert "<li>first</li>" in html and "<li>second</li>" in html


def test_org_to_html_blank_lines_split_paragraphs():
    html = org_to_html("para one\n\npara two")
    assert "<p>para one</p>" in html
    assert "<p>para two</p>" in html


def test_detect_markup_non_string_returns_markdown():
    assert detect_markup(None) == "markdown"
    assert detect_markup(42) == "markdown"


def test_split_org_blocks_keeps_unterminated_src_block():
    segments = split_org_blocks("#+BEGIN_SRC python\nprint(1)")
    assert segments == [("code", "print(1)", "python")]


def test_org_to_html_results_with_inline_seed():
    html = org_to_html("#+RESULTS: 42\n\nnext")
    assert "<pre>42</pre>" in html
    assert "next" in html


def test_org_to_html_results_terminated_by_heading():
    html = org_to_html("#+RESULTS:\n: 1\n* Next\nbody")
    assert "<pre>1</pre>" in html
    assert "<h1>Next</h1>" in html
    assert "body" in html


def test_org_to_html_stray_example_close_skipped():
    html = org_to_html("text\n#+END_EXAMPLE\nmore")
    assert "text" in html and "more" in html


def test_message_widget_table_only_org_reply_renders_table():
    qt_app = QApplication.instance() or QApplication([])
    widget = MessageWidget(make_record(content=TABLE_ONLY))
    try:
        bodies = [
            widget.content_layout.itemAt(i).widget()
            for i in range(widget.content_layout.count())
        ]
        htmls = " ".join(
            view.toHtml() for view in bodies if hasattr(view, "toHtml")
        )
        assert "Name" in htmls and "alpha" in htmls
        assert "<table" in htmls.lower()
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_message_widget_src_block_renders_highlighted_code_body():
    qt_app = QApplication.instance() or QApplication([])
    org = "#+BEGIN_SRC python\ndef f():\n    return 1\n#+END_SRC"
    widget = MessageWidget(make_record(content=org))
    try:
        assert len(widget.code_bodies) == 1
        body = widget.code_bodies[0]
        assert "def f():" in body.toPlainText()
        assert "return 1" in body.toPlainText()
        body_html = body.toHtml()
        assert "<span" in body_html or "color:" in body_html
        assert len(widget.code_blocks) == 1
        assert widget.code_blocks[0] == "def f():\n    return 1"
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_message_widget_code_body_has_no_scrollbars_and_is_read_only():
    qt_app = QApplication.instance() or QApplication([])
    org = "#+BEGIN_SRC python\nprint(1)\n#+END_SRC"
    widget = MessageWidget(make_record(content=org))
    try:
        body = widget.code_bodies[0]
        assert body.isReadOnly()
        assert body.verticalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
        assert body.horizontalScrollBarPolicy() == Qt.ScrollBarPolicy.ScrollBarAlwaysOff
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_message_widget_tracks_code_block_languages():
    qt_app = QApplication.instance() or QApplication([])
    org = "#+BEGIN_SRC python\nprint(1)\n#+END_SRC"
    widget = MessageWidget(make_record(content=org))
    try:
        assert widget.code_languages == ["python"]
        assert len(widget.code_blocks) == len(widget.code_languages)
        assert len(widget.code_bodies) == len(widget.code_languages)
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_message_widget_code_body_uses_active_app_theme():
    qt_app = QApplication.instance() or QApplication([])
    previous_theme = qt_app.property("zaraTheme")
    qt_app.setProperty("zaraTheme", "light")
    markdown = 'Example:\n\n```python\nx = "hi"\n```\n'
    widget = MessageWidget(make_record(content=markdown))
    try:
        assert len(widget.code_bodies) == 1
        body_html = widget.code_bodies[0].toHtml().lower()
        assert "#8a5a00" in body_html
        assert "#ffd166" not in body_html
    finally:
        widget.deleteLater()
        qt_app.setProperty("zaraTheme", previous_theme)
        qt_app.processEvents()


def test_refresh_code_theme_replaces_block_html_in_place():
    qt_app = QApplication.instance() or QApplication([])
    org = "#+BEGIN_SRC python\nx = 'hi'\n#+END_SRC"
    widget = MessageWidget(make_record(content=org))
    try:
        dark_html = widget.code_bodies[0].toHtml().lower()
        assert "#ffd166" in dark_html

        widget.refresh_code_theme("light")
        qt_app.processEvents()

        assert len(widget.code_bodies) == 1
        light_html = widget.code_bodies[0].toHtml().lower()
        assert "#8a5a00" in light_html
        assert "#ffd166" not in light_html
        assert widget.code_blocks == ["x = 'hi'"]
        assert widget.code_languages == ["python"]
    finally:
        widget.deleteLater()
        qt_app.processEvents()
