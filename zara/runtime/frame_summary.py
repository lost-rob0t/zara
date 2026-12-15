"""Canonical zara-interpret frame-summary formatting.

Pure display contract shared by the pure-symbolic runtime surface and mirrored
byte-for-byte by the Android frame resolver: one line per IntentFrame, plain
ASCII structure with ``=`` joins and ``, `` field separators, no locale or
clock dependence.
"""

from __future__ import annotations

from typing import Sequence

from .frames import (
    BoolValue,
    DateTimeValue,
    DurationValue,
    FrameStatus,
    IntentFrame,
    NumberValue,
    RefValue,
    SlotValue,
    TextValue,
)

_LIST_SEPARATOR = ";"


def _format_frame_value(value: SlotValue) -> str:
    if isinstance(value, TextValue):
        return value.text
    if isinstance(value, DurationValue):
        return f"{value.seconds}s"
    if isinstance(value, NumberValue):
        return str(value.value)
    if isinstance(value, BoolValue):
        return "true" if value.value else "false"
    if isinstance(value, RefValue):
        return f"{value.kind}:{value.id}"
    if isinstance(value, DateTimeValue):
        return (
            f"{value.year:04d}-{value.month:02d}-{value.day:02d}"
            f"T{value.hour:02d}:{value.minute:02d}:{value.second:02d}"
        )
    raise ValueError(f"unsupported slot value type: {type(value).__name__}")


def _format_frame_line(frame: IntentFrame) -> str:
    fields = [frame.status.value, f"{frame.intent_ns}:{frame.intent_name}"]
    fields.extend(
        f"{slot.name}={_format_frame_value(slot.value)}" for slot in frame.slots
    )
    if frame.status is FrameStatus.MISSING:
        fields.append("missing=" + _LIST_SEPARATOR.join(frame.missing))
    elif frame.status is FrameStatus.AMBIGUOUS:
        fields.append("alternatives=" + _LIST_SEPARATOR.join(frame.alternatives))
    elif frame.status is FrameStatus.INVALID:
        fields.append(f"invalid={frame.invalid_slot}:{frame.invalid_reason}")
    return ", ".join(fields)


def format_frame_summary(frames: Sequence[IntentFrame]) -> str:
    """Render frames as the canonical zara-interpret summary.

    One line per frame; lines join with newlines and an empty frame sequence
    renders as the empty string.
    """
    return "\n".join(_format_frame_line(frame) for frame in frames)


__all__ = ["format_frame_summary"]
