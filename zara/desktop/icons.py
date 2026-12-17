"""Vector icon factory for the desktop chrome.

Calm-console C9 discipline: glyphs are painted at runtime from small
path programs using ONLY the active theme's existing semantic roles —
no new color tokens, no image assets. Icon buttons keep their tooltip
and accessible name; the glyph replaces the text label, never the
meaning.
"""

from __future__ import annotations

import math
from typing import Optional

from PySide6.QtCore import QObject, QPointF, QRectF, QSize, Qt, QTimer, Signal
from PySide6.QtGui import QColor, QIcon, QPainter, QPainterPath, QPen, QPixmap

from zara.desktop.theme import resolve_theme

ICON_SIZE = 16

_REQUIRED = (
    "mic",
    "send",
    "stop",
    "copy",
    "regenerate",
    "fork",
    "chevron-down",
    "chevron-up",
    "close",
    "inspector",
    "new-chat",
    "history",
    "settings",
    "rename",
    "alert",
    "spark",
    "question",
    "plug",
    "permissions",
    "compact",
)


def _pen(painter: QPainter, color, width: float) -> None:
    pen = QPen(QColor(color), width)
    pen.setCapStyle(Qt.PenCapStyle.RoundCap)
    pen.setJoinStyle(Qt.PenJoinStyle.RoundJoin)
    painter.setPen(pen)
    painter.setBrush(Qt.BrushStyle.NoBrush)


def _path(painter: QPainter, color, builder, width: float = 1.6) -> None:
    _pen(painter, color, width)
    path = QPainterPath()
    builder(path)
    painter.drawPath(path)


def _draw_mic(painter, rect, color):
    _path(painter, color, lambda p: p.addRoundedRect(
        rect.left() + 5, rect.top() + 2, 6, 8, 3, 3))
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 4, rect.top() + 8),
        p.cubicTo(rect.left() + 4, rect.top() + 13,
                  rect.right() - 4, rect.top() + 13,
                  rect.right() - 4, rect.top() + 8)))
    _path(painter, color, lambda p: (
        p.moveTo(rect.center().x(), rect.top() + 13),
        p.lineTo(rect.center().x(), rect.bottom() - 2)))


def _draw_send(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.center().x(), rect.top() + 3),
        p.lineTo(rect.left() + 4, rect.bottom() - 4),
        p.moveTo(rect.center().x(), rect.top() + 3),
        p.lineTo(rect.right() - 4, rect.bottom() - 4),
        p.moveTo(rect.center().x(), rect.top() + 3),
        p.lineTo(rect.center().x(), rect.bottom() - 3)))


def _draw_stop(painter, rect, color):
    _pen(painter, color, 1.6)
    painter.drawRect(QRectF(rect.left() + 4, rect.top() + 4, 8, 8))


def _draw_copy(painter, rect, color):
    _pen(painter, color, 1.4)
    painter.drawRect(QRectF(rect.left() + 5, rect.top() + 5, 8, 8))
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 3, rect.top() + 11),
        p.lineTo(rect.left() + 3, rect.top() + 3),
        p.lineTo(rect.left() + 11, rect.top() + 3)))


def _draw_regenerate(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.right() - 3, rect.top() + 8),
        p.arcTo(QRectF(rect.left() + 3, rect.top() + 3, 10, 10), 0, -270)))


def _draw_fork(painter, rect, color):
    """Branch glyph: trunk line splitting into an upper branch."""
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 5, rect.top() + 3),
        p.lineTo(rect.left() + 5, rect.bottom() - 3)))
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 5, rect.top() + 10),
        p.cubicTo(rect.left() + 5, rect.top() + 6,
                  rect.right() - 6, rect.top() + 8,
                  rect.right() - 6, rect.top() + 4)))
    _pen(painter, color, 1.4)
    painter.drawEllipse(QRectF(rect.right() - 7, rect.top() + 2, 4, 4))


def _draw_chevron_down(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 4, rect.top() + 6),
        p.lineTo(rect.center().x(), rect.top() + 11),
        p.lineTo(rect.right() - 4, rect.top() + 6)))


def _draw_chevron_up(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 4, rect.top() + 10),
        p.lineTo(rect.center().x(), rect.top() + 5),
        p.lineTo(rect.right() - 4, rect.top() + 10)))


def _draw_close(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 4, rect.top() + 4),
        p.lineTo(rect.right() - 4, rect.bottom() - 4),
        p.moveTo(rect.right() - 4, rect.top() + 4),
        p.lineTo(rect.left() + 4, rect.bottom() - 4)))


def _draw_inspector(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 3, rect.top() + 4),
        p.lineTo(rect.left() + 9, rect.top() + 8),
        p.lineTo(rect.left() + 3, rect.top() + 12)))
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 11, rect.bottom() - 4),
        p.lineTo(rect.right() - 3, rect.bottom() - 4)))


def _draw_recycle(painter, rect, color):
    """Recycle glyph: chasing-arrow triangle for context compaction."""
    top = QPointF(rect.center().x(), rect.top() + 2)
    left = QPointF(rect.left() + 2, rect.bottom() - 3)
    right = QPointF(rect.right() - 2, rect.bottom() - 3)
    _path(painter, color, lambda p: (
        p.moveTo(top),
        p.lineTo(right),
        p.lineTo(left),
        p.closeSubpath()))
    for start, end in ((left, top), (top, right), (right, left)):
        middle = QPointF((start.x() + end.x()) / 2, (start.y() + end.y()) / 2)
        angle = math.atan2(end.y() - start.y(), end.x() - start.x())
        _path(painter, color, lambda p, middle=middle, angle=angle: (
            p.moveTo(
                middle.x() + 2.4 * math.cos(angle + 2.5),
                middle.y() + 2.4 * math.sin(angle + 2.5)),
            p.lineTo(middle.x(), middle.y()),
            p.lineTo(
                middle.x() + 2.4 * math.cos(angle - 2.5),
                middle.y() + 2.4 * math.sin(angle - 2.5))))


def _draw_new_chat(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.center().x(), rect.top() + 4),
        p.lineTo(rect.center().x(), rect.bottom() - 4),
        p.moveTo(rect.left() + 4, rect.center().y()),
        p.lineTo(rect.right() - 4, rect.center().y())))


def _draw_history(painter, rect, color):
    _path(painter, color, lambda p: p.addEllipse(QRectF(
        rect.left() + 3, rect.top() + 3, 10, 10)))
    _path(painter, color, lambda p: (
        p.moveTo(rect.center().x(), rect.top() + 6),
        p.lineTo(rect.center().x(), rect.center().y()),
        p.lineTo(rect.center().x() + 3, rect.center().y() + 2)))


def _draw_settings(painter, rect, color):
    """Cog: outer ring, eight teeth, hub hole — reads as a gear at 16px."""
    center = rect.center()
    radius = min(rect.width(), rect.height()) / 2 - 1
    _pen(painter, color, 1.8)
    painter.drawEllipse(center, radius - 0.6, radius - 0.6)
    tooth_inner = radius - 0.9
    tooth_outer = radius + 0.9
    for step in range(8):
        angle = math.radians(step * 45)
        painter.drawLine(
            QPointF(
                center.x() + tooth_inner * math.cos(angle),
                center.y() + tooth_inner * math.sin(angle),
            ),
            QPointF(
                center.x() + tooth_outer * math.cos(angle),
                center.y() + tooth_outer * math.sin(angle),
            ),
        )
    painter.drawEllipse(center, 1.5, 1.5)


def _draw_rename(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 4, rect.bottom() - 4),
        p.lineTo(rect.left() + 12, rect.top() + 4),
        p.lineTo(rect.right() - 3, rect.top() + 7),
        p.lineTo(rect.left() + 7, rect.bottom() - 7),
        p.lineTo(rect.left() + 4, rect.bottom() - 4)))


def _draw_alert(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.center().x(), rect.top() + 3),
        p.lineTo(rect.right() - 2, rect.bottom() - 3),
        p.lineTo(rect.left() + 2, rect.bottom() - 3),
        p.lineTo(rect.center().x(), rect.top() + 3)))
    _path(painter, color, lambda p: (
        p.moveTo(rect.center().x(), rect.top() + 7),
        p.lineTo(rect.center().x(), rect.top() + 10)))
    _pen(painter, color, 1.2)
    painter.drawPoint(rect.center().x(), rect.bottom() - 5)


def _draw_spark(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.center().x(), rect.top() + 2),
        p.cubicTo(rect.center().x() + 1, rect.top() + 8,
                  rect.center().x() + 3, rect.top() + 9,
                  rect.right() - 3, rect.center().y()),
        p.cubicTo(rect.center().x() + 3, rect.top() + 10,
                  rect.center().x() + 1, rect.top() + 11,
                  rect.center().x(), rect.bottom() - 2),
        p.cubicTo(rect.center().x() - 1, rect.top() + 11,
                  rect.center().x() - 3, rect.top() + 10,
                  rect.left() + 3, rect.center().y()),
        p.cubicTo(rect.center().x() - 3, rect.top() + 9,
                  rect.center().x() - 1, rect.top() + 8,
                  rect.center().x(), rect.top() + 2)))


def _draw_question(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 5, rect.top() + 6),
        p.cubicTo(rect.left() + 5, rect.top() + 2,
                  rect.right() - 5, rect.top() + 2,
                  rect.right() - 5, rect.top() + 6),
        p.cubicTo(rect.right() - 5, rect.top() + 9,
                  rect.center().x(), rect.top() + 8,
                  rect.center().x(), rect.top() + 11)))
    _pen(painter, color, 1.2)
    painter.drawPoint(rect.center().x(), rect.bottom() - 4)


def _draw_plug(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 5, rect.top() + 3),
        p.lineTo(rect.left() + 5, rect.top() + 7),
        p.moveTo(rect.right() - 5, rect.top() + 3),
        p.lineTo(rect.right() - 5, rect.top() + 7)))
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 4, rect.top() + 7),
        p.lineTo(rect.right() - 4, rect.top() + 7),
        p.lineTo(rect.right() - 4, rect.top() + 10),
        p.cubicTo(rect.right() - 4, rect.top() + 13,
                  rect.left() + 4, rect.top() + 13,
                  rect.left() + 4, rect.top() + 10),
        p.lineTo(rect.left() + 4, rect.top() + 7)))
    _path(painter, color, lambda p: (
        p.moveTo(rect.center().x(), rect.bottom() - 2),
        p.lineTo(rect.center().x(), rect.top() + 11)))


def _draw_permissions(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 4.5, rect.top() + 6),
        p.lineTo(rect.left() + 4.5, rect.top() + 4.5),
        p.cubicTo(rect.left() + 4.5, rect.top() + 2.5,
                  rect.left() + 8.5, rect.top() + 2.5,
                  rect.left() + 8.5, rect.top() + 4.5),
        p.lineTo(rect.left() + 8.5, rect.top() + 6)))
    _path(painter, color, lambda p: p.addRoundedRect(
        rect.left() + 3, rect.top() + 6, 7, 5.5, 1.5, 1.5))
    _path(painter, color, lambda p: p.addEllipse(
        rect.left() + 10.5, rect.top() + 6.5, 3.4, 3.4))
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 10, rect.top() + 13.5),
        p.cubicTo(rect.left() + 10, rect.top() + 10.5,
                  rect.right() - 1.5, rect.top() + 10.5,
                  rect.right() - 1.5, rect.top() + 13.5)))


def _draw_shield_check(painter, rect, color):
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 8.5, rect.top() + 1.5),
        p.lineTo(rect.left() + 14, rect.top() + 3.5),
        p.lineTo(rect.left() + 14, rect.top() + 8),
        p.cubicTo(rect.left() + 14, rect.top() + 11.5,
                  rect.left() + 11, rect.top() + 13.5,
                  rect.left() + 8.5, rect.top() + 15),
        p.cubicTo(rect.left() + 6, rect.top() + 13.5,
                  rect.left() + 3, rect.top() + 11.5,
                  rect.left() + 3, rect.top() + 8),
        p.lineTo(rect.left() + 3, rect.top() + 3.5),
        p.closeSubpath()))
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 6, rect.top() + 8),
        p.lineTo(rect.left() + 7.8, rect.top() + 9.8),
        p.lineTo(rect.left() + 11.2, rect.top() + 6)))


def _draw_provider(painter, rect, color):
    mid_y = rect.top() + 8
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 3, mid_y),
        p.cubicTo(rect.left() + 3, rect.top() + 4.5,
                  rect.left() + 6.5, rect.top() + 2,
                  rect.left() + 8.5, rect.top() + 4.5),
        p.cubicTo(rect.left() + 10.5, rect.top() + 2,
                  rect.left() + 14, rect.top() + 4.5,
                  rect.left() + 14, mid_y)))
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 3, mid_y),
        p.lineTo(rect.left() + 8.5, mid_y),
        p.lineTo(rect.left() + 8.5, rect.bottom() - 1.5)))
    _path(painter, color, lambda p: (
        p.moveTo(rect.left() + 6.5, rect.bottom() - 1.5),
        p.lineTo(rect.left() + 10.5, rect.bottom() - 1.5)))


_GLYPHS = {
    "mic": _draw_mic,
    "send": _draw_send,
    "stop": _draw_stop,
    "copy": _draw_copy,
    "regenerate": _draw_regenerate,
    "fork": _draw_fork,
    "chevron-down": _draw_chevron_down,
    "chevron-up": _draw_chevron_up,
    "inspector": _draw_inspector,
    "new-chat": _draw_new_chat,
    "close": _draw_close,
    "history": _draw_history,
    "settings": _draw_settings,
    "rename": _draw_rename,
    "alert": _draw_alert,
    "spark": _draw_spark,
    "question": _draw_question,
    "plug": _draw_plug,
    "permissions": _draw_permissions,
    "provider": _draw_provider,
    "shield-check": _draw_shield_check,
    "compact": _draw_recycle,
}

_STATE_GLYPHS = {
    "starting": "spark",
    "idle": "chevron-up",
    "ready": "chevron-up",
    "listening": "mic",
    "thinking": "spark",
    "tool-running": "settings",
    "needs-input": "question",
    "disconnected": "plug",
    "error": "alert",
}

_STATE_ROLES = {
    "starting": "text_muted",
    "idle": "text_muted",
    "ready": "primary",
    "listening": "active",
    "thinking": "active",
    "tool-running": "active",
    "needs-input": "active",
    "disconnected": "text_muted",
    "error": "danger",
}

_STATE_ANNOUNCEMENTS = {
    "starting": "Zara is starting",
    "idle": "Zara is idle",
    "ready": "Zara is ready",
    "listening": "Zara is listening",
    "thinking": "Zara is thinking",
    "tool-running": "Zara is running a tool",
    "needs-input": "Zara needs your input",
    "disconnected": "Zara is disconnected",
    "error": "Zara hit an error",
}


def required_icon_names() -> tuple[str, ...]:
    return _REQUIRED


def glyph_for_state(state: str) -> str:
    return _STATE_GLYPHS[state]


def role_for_state(state: str) -> str:
    return _STATE_ROLES[state]


def announcement_for_state(state: str) -> str:
    """Screen-reader announcement for one runtime state glyph."""
    return _STATE_ANNOUNCEMENTS[state]


def paint_glyph(name: str, color, size: int = ICON_SIZE,
                phase: float = 0.0) -> QPixmap:
    """Paint one glyph into a transparent pixmap; deterministic bytes."""
    if name not in _GLYPHS:
        raise KeyError(f"unknown desktop icon: {name}")
    pixmap = QPixmap(QSize(size, size))
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    painter.setRenderHint(QPainter.RenderHint.Antialiasing, True)
    rect = QRectF(1, 1, size - 2, size - 2)
    if phase and name in ("settings", "spark"):
        painter.translate(rect.center())
        painter.rotate(phase * 360.0)
        painter.translate(-rect.center().x(), -rect.center().y())
    _GLYPHS[name](painter, rect, color)
    painter.end()
    return pixmap


def _current_theme_key(explicit: str | None = None) -> str | None:
    if explicit:
        return explicit
    from PySide6.QtWidgets import QApplication

    app = QApplication.instance()
    if app is not None:
        value = app.property("zaraTheme")
        if value:
            return str(value)
    return None


def icon(name: str, role: str = "text", size: int = ICON_SIZE,
         theme_key: str | None = None, phase: float = 0.0) -> QIcon:
    color = resolve_theme(_current_theme_key(theme_key)).colors.get(role)
    if color is None:
        raise KeyError(f"unknown semantic role: {role}")
    return QIcon(paint_glyph(name, color, size, phase))


def make_icon_button(button, name: str, *, role: str = "text",
                     size: int = ICON_SIZE, theme_key: str | None = None) -> None:
    """Convert a text button into an icon button in place.

    The caller sets tooltip and accessible name BEFORE or AFTER this
    call; this helper only clears the visible text and installs the
    glyph. objectName and all connections are untouched.
    """
    button.setText("")
    button.setProperty("iconButton", True)
    button.setIcon(icon(name, role, size, theme_key))
    button.setIconSize(QSize(size, size))
    button.setToolTip(button.toolTip() or button.accessibleName() or name)
    button.style().unpolish(button)
    button.style().polish(button)


class SpinnerIcon(QObject):
    """Animated in-progress icon for one target button or label.

    Deterministic: the phase advances on a fixed timer and the painted
    pixmap rotates by phase*360 degrees; tests can drive tick() by hand.
    """

    phase_changed = Signal(float)

    def __init__(self, target, *, glyph: str = "settings",
                 role: str = "active", interval_ms: int = 90,
                 size: int = ICON_SIZE, theme_key: str | None = None,
                 parent: Optional[QObject] = None) -> None:
        super().__init__(parent)
        self._target = target
        self._glyph = glyph
        self._role = role
        self._size = size
        self._theme_key = theme_key
        self._phase = 0.0
        self._timer = QTimer(self)
        self._timer.setInterval(interval_ms)
        self._timer.timeout.connect(self.tick)

    @property
    def running(self) -> bool:
        return self._timer.isActive()

    def set_running(self, running: bool) -> None:
        if running == self._timer.isActive():
            return
        if running:
            self._timer.start()
            self._apply()
        else:
            self._timer.stop()
            self._phase = 0.0
            self._apply()

    def tick(self) -> None:
        self._phase = (self._phase + 0.25) % 1.0
        self._apply()
        self.phase_changed.emit(self._phase)

    def _apply(self) -> None:
        color = resolve_theme(_current_theme_key(self._theme_key)).colors.get(self._role)
        if color is None:
            return
        pixmap = paint_glyph(self._glyph, color, self._size, self._phase)
        setter = getattr(self._target, "setIcon", None)
        if setter is not None:
            setter(QIcon(pixmap))
        else:
            self._target.setPixmap(pixmap)
