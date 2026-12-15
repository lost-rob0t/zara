"""Bounded, secret-redacted error text contract.

Wire-facing failure reasons (AgentFailed reasons, tool summaries) must be
single-line, secret-free, and length-bounded so provider error payloads
cannot leak credentials or flood the desktop wire.
"""

from __future__ import annotations

from zara.error_text import ERROR_TEXT_LIMIT, bounded_error_text, redact_secrets


def test_short_text_passes_through():
    assert bounded_error_text("provider exploded") == "provider exploded"


def test_whitespace_is_collapsed_to_one_line():
    assert bounded_error_text("line one\nline two\ttabbed") == "line one line two tabbed"


def test_key_valued_secrets_are_redacted():
    assert bounded_error_text("auth failed api_key=sk-live-abcdef123456") == (
        "auth failed api_key=<redacted>"
    )


def test_bare_provider_tokens_are_redacted():
    assert bounded_error_text("bad key sk-zaratest12345678 in request") == (
        "bad key <redacted> in request"
    )


def test_long_text_is_bounded_at_the_shared_limit():
    text = "boom " + ("x" * 2000)
    result = bounded_error_text(text)
    assert len(result) == ERROR_TEXT_LIMIT
    assert result.endswith("...")


def test_redaction_happens_before_bounding():
    # The secret is redacted before the clamp, so no raw secret survives
    # even when it sits inside the bound; text past the bound is truncated.
    text = ("y" * 300) + " token=sk-zaratest12345678 " + ("y" * 200)
    result = bounded_error_text(text)
    assert len(result) <= ERROR_TEXT_LIMIT
    assert "sk-zaratest12345678" not in result
    assert "<redacted>" in result


def test_redact_secrets_leaves_clean_text_alone():
    assert redact_secrets("just a normal message") == "just a normal message"
