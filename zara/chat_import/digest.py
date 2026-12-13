"""Deterministic digests and gist distillation for chat-import archives.

export_sha is the canonical provenance fingerprint: a streamed blake2b
hexdigest over the archive bytes, chunked so multi-gigabyte exports never
have to fit in memory. distill_gist is the canonical bounded conversation
summary: pure, deterministic, and byte-identical for identical inputs.
"""

from __future__ import annotations

import hashlib
from dataclasses import dataclass
from typing import Iterable, List

EXPORT_SHA_CHUNK_BYTES = 1024 * 1024

DEFAULT_GIST_MAX_CHARS = 512
GIST_MAX_TURNS = 6
GIST_TURN_MAX_CHARS = 160
_GIST_ELLIPSIS = "..."


@dataclass(frozen=True)
class GistTurn:
    """One normalized conversation turn feeding distill_gist."""

    role: str
    text: str


def export_sha(path: str, chunk_size: int = EXPORT_SHA_CHUNK_BYTES) -> str:
    """Stream the bytes at ``path`` through blake2b and return the hexdigest.

    ``path`` is opaque, mirroring ChatProvider.detect/parse: a filesystem
    path or any open-able path-like string. Unreadable paths raise OSError.
    """
    digest = hashlib.blake2b()
    with open(path, "rb") as handle:
        while chunk := handle.read(chunk_size):
            digest.update(chunk)
    return digest.hexdigest()


def _collapse_whitespace(text: str) -> str:
    return " ".join(text.split())


def distill_gist(
    title: str,
    turns: Iterable[GistTurn],
    max_chars: int = DEFAULT_GIST_MAX_CHARS,
) -> str:
    """Distill a deterministic bounded gist from a title and turns.

    Selection: the title line (when non-empty), then the first user turn
    and up to GIST_MAX_TURNS subsequent turns in conversation order. Each
    turn is whitespace-collapsed and capped at GIST_TURN_MAX_CHARS before
    the assembled text is hard-truncated to ``max_chars``. Conversations
    without usable turns degrade to the title alone.
    """
    selected: List[str] = []
    normalized_title = _collapse_whitespace(title)
    if normalized_title:
        selected.append(normalized_title)

    usable = [
        GistTurn(role=turn.role, text=_collapse_whitespace(turn.text))
        for turn in turns
    ]
    usable = [turn for turn in usable if turn.text]
    first_user_index = next(
        (index for index, turn in enumerate(usable) if turn.role == "user"), None
    )
    start = first_user_index if first_user_index is not None else 0
    for turn in usable[start : start + GIST_MAX_TURNS]:
        text = turn.text
        if len(text) > GIST_TURN_MAX_CHARS:
            text = text[:GIST_TURN_MAX_CHARS] + _GIST_ELLIPSIS
        selected.append(f"{turn.role}: {text}")

    gist = "\n".join(selected)
    if len(gist) > max_chars:
        gist = gist[:max_chars]
    return gist
