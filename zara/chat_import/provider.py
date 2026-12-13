"""ChatProvider — the seam every chat-history format adapter implements.

A provider knows one export family (ChatGPT 2024 monolithic, ChatGPT 2026
sharded, Discord, Claude, ...). ``path`` arguments are opaque strings: a
filesystem path on desktop, or a content URI such as an Android SAF
``content://`` URI on mobile. Providers interpret the path themselves and
may require a prior local-materialization step for URIs they cannot open
directly.
"""

from __future__ import annotations

from typing import Iterator, Protocol, runtime_checkable

from zara.chat_import.record import ChatRecord


@runtime_checkable
class ChatProvider(Protocol):
    """Structural interface for chat-history import providers."""

    provider_id: str
    export_format_version: str

    def detect(self, path: str) -> float:
        """Return 0.0-1.0 confidence that ``path`` holds this export format.

        0.0 means "not this format"; providers must not read the whole
        archive to decide.
        """
        ...

    def parse(self, path: str) -> Iterator[ChatRecord]:
        """Yield ChatRecords lazily from the export at ``path``.

        Records carry real conversation timestamps (never fabricated ones),
        damped confidence for undated conversations, and an export_sha
        provenance entry.
        """
        ...
