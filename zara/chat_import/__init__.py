"""Chat history import seam: provider protocol, normalized records, digests.

This package is the provider-independent contract for importing external
chat histories (ChatGPT exports first; Discord/Claude/OpenCode later).
Format adapters implement zara.chat_import.provider.ChatProvider; consumers
only see zara.chat_import.record.ChatRecord.
"""

from zara.chat_import.digest import (
    DEFAULT_GIST_MAX_CHARS,
    EXPORT_SHA_CHUNK_BYTES,
    GIST_MAX_TURNS,
    GIST_TURN_MAX_CHARS,
    GistTurn,
    distill_gist,
    export_sha,
)
from zara.chat_import.provider import ChatProvider
from zara.chat_import.record import (
    UNDATED_RECORD_CONFIDENCE_DAMPING,
    ChatRecord,
)

__all__ = [
    "ChatProvider",
    "ChatRecord",
    "DEFAULT_GIST_MAX_CHARS",
    "EXPORT_SHA_CHUNK_BYTES",
    "GIST_MAX_TURNS",
    "GIST_TURN_MAX_CHARS",
    "GistTurn",
    "UNDATED_RECORD_CONFIDENCE_DAMPING",
    "distill_gist",
    "export_sha",
]
