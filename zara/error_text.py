"""Bounded, secret-redacted error text for user- and wire-facing reasons.

Shared low-level helper: both zara.agent.graph and zara.runtime.host need
it, and the agent package imports the runtime, so it lives below both to
keep the import acyclic.
"""

from __future__ import annotations

import re
from typing import Any

ERROR_TEXT_LIMIT = 400
_SECRET_PATTERN = re.compile(
    r"(?i)\b(bearer|api[_-]?key|apikey|access[_-]?token|auth[_-]?token|token|secret|password|passwd|authorization)\b(\s*[=:]\s*|\s+)\S+"
)
_BARE_TOKEN_PATTERN = re.compile(r"\b(?:sk|pk|rk)-[A-Za-z0-9_-]{8,}\b")


def redact_secrets(text: str) -> str:
    redacted = _SECRET_PATTERN.sub(
        lambda match: f"{match.group(1)}{match.group(2)}<redacted>", text
    )
    return _BARE_TOKEN_PATTERN.sub("<redacted>", redacted)


def bounded_error_text(text: Any) -> str:
    collapsed = " ".join(str(text).split())
    redacted = redact_secrets(collapsed)
    if len(redacted) > ERROR_TEXT_LIMIT:
        redacted = redacted[: ERROR_TEXT_LIMIT - 3] + "..."
    return redacted


def reason_text_for(error: BaseException) -> str:
    """A specific, non-empty reason for one turn-death error (#656).

    ``str(error)`` alone can be empty or whitespace, which surfaces to
    clients as the generic failure text; the exception type is always a
    specific floor.
    """
    message = str(error).strip()
    if message:
        return bounded_error_text(message)
    return type(error).__name__
