"""Reply-format control: Prolog kb fact, prompt injection, and org rendering."""

from __future__ import annotations

import os
from dataclasses import replace

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from PySide6.QtWidgets import QApplication

from zara.agent.prompting import (
    DEFAULT_AGENT_SYSTEM_PROMPT,
    build_agent_system_prompt,
)
from zara.desktop.chat_widgets import MessageWidget
from zara.desktop.conversation import MessageRecord, MessageRole, MessageStatus
from zara.desktop.org_markup import detect_markup, org_to_html


def test_reply_format_defaults_to_org():
    assert detect_markup("* Heading\n- item") == "org"
    assert detect_markup("# Heading\n- item") == "markdown"
    assert detect_markup("plain sentence without markup") == "markdown"


def test_org_block_markers_and_links_detect_as_org():
    assert detect_markup("#+BEGIN_SRC python\nprint(1)\n#+END_SRC") == "org"
    assert detect_markup("see [[https://zara.local][the dashboard]]") == "org"


def test_org_to_html_renders_heading_bold_italic_and_lists():
    org = (
        "* Plan\n"
        "** Steps\n"
        "- *first* item\n"
        "- /second/ item\n"
        "| a | b |\n"
        "| 1 | 2 |\n"
    )
    html = org_to_html(org)
    assert "<h1>" in html and "Plan" in html
    assert "<h2>" in html and "Steps" in html
    assert "<strong>first</strong>" in html
    assert "<em>second</em>" in html
    assert "<li>" in html
    assert "<table>" in html and "<td>1</td>" in html


def test_org_to_html_escapes_html_in_plain_text():
    html = org_to_html("* Title\n<script>alert(1)</script>")
    assert "<script>" not in html
    assert "&lt;script&gt;" in html


def test_org_to_html_renders_src_blocks_as_code():
    org = "#+BEGIN_SRC python\nprint(\"hi\")\n#+END_SRC"
    html = org_to_html(org)
    assert "<pre>" in html
    assert "print(&quot;hi&quot;)" in html or "print(\"hi\")" in html


def test_prompt_injection_names_org_when_format_is_org():
    prompt = build_agent_system_prompt(None, reply_format="org")
    assert "org" in prompt.lower()
    assert "Org mode" in prompt or "Org-mode" in prompt or "org-mode" in prompt
    assert "headings" in prompt.lower()


def test_prompt_injection_supports_markdown_choice():
    prompt = build_agent_system_prompt(None, reply_format="markdown")
    assert "Markdown" in prompt
    assert "Org mode" not in prompt


def test_build_without_explicit_format_keeps_base_prompt_intact():
    prompt = build_agent_system_prompt(None, now=None)
    assert DEFAULT_AGENT_SYSTEM_PROMPT in prompt


def test_agent_reply_format_consults_prolog_defensively():
    from zara.agent import AgentManager

    manager = AgentManager.__new__(AgentManager)

    class FakeEngine:
        def query_once(self, goal):
            assert "reply_format" in goal
            return {"Format": "org"}

    manager.prolog_engine = FakeEngine()
    assert manager._reply_format() == "org"

    manager.prolog_engine = None
    assert manager._reply_format() is None

    class BrokenEngine:
        def query_once(self, goal):
            raise RuntimeError("prolog down")

    manager.prolog_engine = BrokenEngine()
    assert manager._reply_format() is None


def test_build_system_prompt_embeds_format_block(monkeypatch):
    from zara.agent import AgentManager

    manager = AgentManager.__new__(AgentManager)
    manager.config = None
    monkeypatch.setattr(AgentManager, "_reply_format", lambda self: "markdown")
    prompt = manager._build_system_prompt()
    assert DEFAULT_AGENT_SYSTEM_PROMPT in prompt
    assert "Markdown" in prompt


def make_record(**overrides):
    fields = dict(
        id="m1",
        conversation_id="c1",
        sequence=0,
        role=MessageRole.ASSISTANT,
        content="* Plan\n- do it",
        status=MessageStatus.COMPLETE,
        created_at="now",
        updated_at="now",
    )
    fields.update(overrides)
    return MessageRecord(**fields)


def test_message_widget_renders_org_content_as_html():
    qt_app = QApplication.instance() or QApplication([])
    widget = MessageWidget(make_record(content="* Plan\n- do it"))
    try:
        bodies = [
            widget.content_layout.itemAt(i).widget()
            for i in range(widget.content_layout.count())
        ]
        texts = " ".join(
            view.toPlainText() for view in bodies if hasattr(view, "toPlainText")
        )
        assert "Plan" in texts
        assert "do it" in texts
    finally:
        widget.deleteLater()
        qt_app.processEvents()


def test_message_widget_org_rebuild_updates_content():
    qt_app = QApplication.instance() or QApplication([])
    widget = MessageWidget(make_record(content="* Plan"))
    try:
        widget.set_message(replace(widget.message, content="* New plan\n- more"))
        qt_app.processEvents()
        rendered = [
            widget.content_layout.itemAt(i).widget()
            for i in range(widget.content_layout.count())
        ]
        texts = " ".join(
            view.toPlainText() for view in rendered if hasattr(view, "toPlainText")
        )
        assert "New plan" in texts
    finally:
        widget.deleteLater()
        qt_app.processEvents()
