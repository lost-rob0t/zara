"""Migration contract: the desktop architecture doc targets one adaptive Copilot (#359)."""

from __future__ import annotations

from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent

DOC = REPO_ROOT / "docs" / "desktop-copilot-design.md"


def test_architecture_doc_no_longer_targets_the_two_window_design():
    text = DOC.read_text(encoding="utf-8")

    assert "Full Chat" not in text, (
        "docs/desktop-copilot-design.md still advertises the retired "
        "separate Full Chat window as part of the target design"
    )

    lowered = text.lower()
    assert "adaptive" in lowered and "copilot" in lowered, (
        "the architecture doc must describe the one adaptive Copilot surface"
    )
    assert "compact" in lowered and "expanded" in lowered, (
        "the architecture doc must name the compact/expanded presentation modes"
    )


def test_architecture_doc_names_the_canonical_renderer():
    text = DOC.read_text(encoding="utf-8")

    assert "windows/copilot.py" in text, (
        "the architecture doc must point at the canonical Copilot renderer"
    )
    assert "DesktopController" in text, (
        "the architecture doc must keep the process-level ownership boundary"
    )
