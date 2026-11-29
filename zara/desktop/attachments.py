"""Bounded file attachment reading and turn-text composition.

The desktop composer can attach small text files to a turn. Attachment
content is composed into the submitted turn text explicitly, so the
runtime contract stays text-only: no side channel, no unstated context.
"""

from __future__ import annotations

from pathlib import Path
from typing import Callable, Sequence

MAX_ATTACHMENT_FILES = 8
MAX_ATTACHMENT_BYTES = 20000

_READER = Callable[[str], str]


def _bounded_reader(max_bytes: int) -> _READER:
    def read(path: str) -> str:
        resolved = Path(path)
        size = resolved.stat().st_size
        if size > max_bytes:
            raise ValueError(
                f"Attachment {resolved.name} is too large "
                f"({size} bytes, limit {max_bytes})"
            )
        return resolved.read_bytes().decode("utf-8", errors="replace")

    return read


def compose_turn_text(
    text: str,
    paths: Sequence[str],
    *,
    max_files: int = MAX_ATTACHMENT_FILES,
    max_bytes: int = MAX_ATTACHMENT_BYTES,
    reader: _READER | None = None,
) -> str:
    """Compose one turn text with each attachment embedded and named.

    Raises ValueError when the attachment set exceeds the file or size
    bounds or any file cannot be read; callers surface that message
    without submitting a partial turn.
    """

    if len(paths) > max_files:
        raise ValueError(f"attachment limit is {max_files} files")
    read = reader or _bounded_reader(max_bytes)
    blocks: list[str] = []
    for path in paths:
        name = Path(path).name
        try:
            content = read(path)
        except OSError as error:
            raise ValueError(f"Attachment {name} cannot be read: {error}") from error
        blocks.append(f"[Attached file: {name}]\n{content}\n[/Attached file: {name}]")
    if not blocks:
        return text
    prefix = text.strip()
    return "\n\n".join(([prefix] if prefix else []) + blocks)


__all__ = [
    "MAX_ATTACHMENT_BYTES",
    "MAX_ATTACHMENT_FILES",
    "compose_turn_text",
]
