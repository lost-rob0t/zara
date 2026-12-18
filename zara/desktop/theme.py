"""Zara Desktop theme system derived from the Android design authority."""

from __future__ import annotations

from collections.abc import Iterable
from dataclasses import dataclass
from types import MappingProxyType
from typing import Mapping

from PySide6.QtGui import QColor, QPalette
from PySide6.QtWidgets import QApplication

MIN_TEXT_CONTRAST = 4.5
ANDROID_THEME_SOURCE = "android/shared-ui/src/main/java/ai/zara/ui/theme/ZaraTheme.kt"


@dataclass(frozen=True)
class ThemeDefinition:
    key: str
    label: str
    description: str
    colors: Mapping[str, str]


@dataclass(frozen=True)
class RoleDerivation:
    operation: str
    source_tokens: tuple[str, ...]
    weight: float | None = None


ANDROID_THEME_TOKENS: Mapping[str, Mapping[str, str]] = MappingProxyType(
    {
        "outrun": MappingProxyType(
            {
                "background": "#02040B",
                "surface": "#07101B",
                "surfaceElevated": "#0A1324",
                "surfaceInput": "#080F1E",
                "border": "#1A2A49",
                "borderActive": "#775CFF",
                "primary": "#E21CF2",
                "secondary": "#16D9FF",
                "accentMagenta": "#F000FF",
                "accentCyan": "#00D7FF",
                "text": "#EAF2FF",
                "textMuted": "#8D9DBA",
                "success": "#6CE7A6",
                "warning": "#FFD166",
                "error": "#FF6B8B",
                "focus": "#B56DFF",
                "ambientGlow": "#3A0D5E",
            }
        ),
        "starintel": MappingProxyType(
            {
                "background": "#080807",
                "surface": "#14130F",
                "surfaceElevated": "#201D15",
                "surfaceInput": "#10100D",
                "border": "#4C4329",
                "borderActive": "#E8C56A",
                "primary": "#E8C56A",
                "secondary": "#F1DA9A",
                "accentMagenta": "#D4AF37",
                "accentCyan": "#F1DA9A",
                "text": "#F8F3E6",
                "textMuted": "#BEB5A1",
                "success": "#6CE7A6",
                "warning": "#FFD166",
                "error": "#FF6B8B",
                "focus": "#FFD971",
                "ambientGlow": "#342A10",
            }
        ),
        "midnight": MappingProxyType(
            {
                "background": "#080919",
                "surface": "#11132A",
                "surfaceElevated": "#1B1D3C",
                "surfaceInput": "#0D1024",
                "border": "#343B68",
                "borderActive": "#9C92FF",
                "primary": "#B3A4FF",
                "secondary": "#8ABFFF",
                "accentMagenta": "#B3A4FF",
                "accentCyan": "#8ABFFF",
                "text": "#EAF2FF",
                "textMuted": "#8D9DBA",
                "success": "#6CE7A6",
                "warning": "#FFD166",
                "error": "#FF6B8B",
                "focus": "#CEC4FF",
                "ambientGlow": "#24204E",
            }
        ),
        "terminal": MappingProxyType(
            {
                "background": "#030805",
                "surface": "#08120C",
                "surfaceElevated": "#102117",
                "surfaceInput": "#050D08",
                "border": "#294E36",
                "borderActive": "#8EF0A8",
                "primary": "#8EF0A8",
                "secondary": "#ADEBC0",
                "accentMagenta": "#8EF0A8",
                "accentCyan": "#ADEBC0",
                "text": "#E3F8E9",
                "textMuted": "#9CBBA6",
                "success": "#6CE7A6",
                "warning": "#FFD166",
                "error": "#FF6B8B",
                "focus": "#BFFFCC",
                "ambientGlow": "#12321D",
            }
        ),
        "light": MappingProxyType(
            {
                "background": "#F7F7FA",
                "surface": "#FFFFFF",
                "surfaceElevated": "#ECECF3",
                "surfaceInput": "#F2F2F7",
                "border": "#B8BAC8",
                "borderActive": "#6450A8",
                "primary": "#7A247D",
                "secondary": "#006478",
                "accentMagenta": "#88258C",
                "accentCyan": "#006478",
                "text": "#1C2030",
                "textMuted": "#555C70",
                "success": "#17623B",
                "warning": "#765100",
                "error": "#AC2044",
                "focus": "#6034A0",
                "ambientGlow": "#EAE1F3",
            }
        ),
    }
)

ANDROID_ROLE_DERIVATIONS: Mapping[str, RoleDerivation] = MappingProxyType(
    {
        "ground": RoleDerivation("direct", ("background",)),
        "panel_deep": RoleDerivation("direct", ("surfaceInput",)),
        "panel": RoleDerivation("direct", ("surface",)),
        "panel_lift": RoleDerivation("direct", ("surfaceElevated",)),
        "line": RoleDerivation("direct", ("border",)),
        "line_strong": RoleDerivation("direct", ("borderActive",)),
        "text": RoleDerivation("direct", ("text",)),
        "text_muted": RoleDerivation("direct", ("textMuted",)),
        "primary": RoleDerivation("direct", ("primary",)),
        "primary_hover": RoleDerivation("direct", ("focus",)),
        "primary_deep": RoleDerivation("direct", ("ambientGlow",)),
        "on_primary": RoleDerivation("contrast_text", ("primary",)),
        "active": RoleDerivation("direct", ("warning",)),
        "danger": RoleDerivation("direct", ("error",)),
        "danger_deep": RoleDerivation("mix", ("surfaceInput", "error"), 0.18),
    }
)


def _hex_rgb(value: str) -> tuple[int, int, int]:
    return tuple(int(value[index : index + 2], 16) for index in (1, 3, 5))


def _hex_luminance(value: str) -> float:
    channels = []
    for channel in _hex_rgb(value):
        normalized = channel / 255.0
        channels.append(
            normalized / 12.92
            if normalized <= 0.04045
            else ((normalized + 0.055) / 1.055) ** 2.4
        )
    return 0.2126 * channels[0] + 0.7152 * channels[1] + 0.0722 * channels[2]


def _contrast_text_hex(background: str) -> str:
    background_luminance = _hex_luminance(background)
    black_ratio = (background_luminance + 0.05) / 0.05
    white_ratio = 1.05 / (background_luminance + 0.05)
    if black_ratio >= white_ratio:
        return "#000000"
    return "#FFFFFF"


def _mix_hex(base: str, overlay: str, weight: float) -> str:
    base_rgb = _hex_rgb(base)
    overlay_rgb = _hex_rgb(overlay)
    channels = tuple(
        round(base_channel * (1.0 - weight) + overlay_channel * weight)
        for base_channel, overlay_channel in zip(base_rgb, overlay_rgb)
    )
    return "#" + "".join(f"{channel:02X}" for channel in channels)


def _derive_role(tokens: Mapping[str, str], derivation: RoleDerivation) -> str:
    if derivation.operation == "direct":
        return tokens[derivation.source_tokens[0]]
    if derivation.operation == "contrast_text":
        return _contrast_text_hex(tokens[derivation.source_tokens[0]])
    if derivation.operation == "mix" and derivation.weight is not None:
        return _mix_hex(
            tokens[derivation.source_tokens[0]],
            tokens[derivation.source_tokens[1]],
            derivation.weight,
        )
    raise ValueError(f"Unsupported desktop theme derivation: {derivation.operation}")


def _android_theme(key: str, label: str, description: str) -> ThemeDefinition:
    tokens = ANDROID_THEME_TOKENS[key]
    colors = {
        role: _derive_role(tokens, derivation)
        for role, derivation in ANDROID_ROLE_DERIVATIONS.items()
    }
    return ThemeDefinition(key, label, description, MappingProxyType(colors))


def _theme(
    key: str,
    label: str,
    description: str,
    *,
    ground: str,
    panel_deep: str,
    panel: str,
    panel_lift: str,
    line: str,
    line_strong: str,
    text: str,
    text_muted: str,
    primary: str,
    primary_hover: str,
    primary_deep: str,
    on_primary: str,
    active: str,
    danger: str,
    danger_deep: str,
) -> ThemeDefinition:
    colors = {
        "ground": ground,
        "panel_deep": panel_deep,
        "panel": panel,
        "panel_lift": panel_lift,
        "line": line,
        "line_strong": line_strong,
        "text": text,
        "text_muted": text_muted,
        "primary": primary,
        "primary_hover": primary_hover,
        "primary_deep": primary_deep,
        "on_primary": on_primary,
        "active": active,
        "danger": danger,
        "danger_deep": danger_deep,
    }
    return ThemeDefinition(key, label, description, MappingProxyType(colors))


THEME_REGISTRY: Mapping[str, ThemeDefinition] = MappingProxyType(
    {
        "outrun": _android_theme(
            "outrun",
            "Outrun",
            "Zara's neon magenta and cyan Android design language.",
        ),
        "starintel": _android_theme(
            "starintel",
            "StarIntel",
            "Warm black and gold surfaces for StarIntel workflows.",
        ),
        "midnight": _android_theme(
            "midnight",
            "Midnight",
            "Indigo night surfaces with cool violet controls.",
        ),
        "terminal": _android_theme(
            "terminal",
            "Terminal",
            "Deep green terminal surfaces with quiet phosphor accents.",
        ),
        "light": _android_theme(
            "light",
            "Light",
            "The Android light palette for bright desktop environments.",
        ),
        "signal-cabin": _theme(
            "signal-cabin",
            "Signal Cabin",
            "Charcoal enamel with warm ivory and precise route signals.",
            ground="#0A1012",
            panel_deep="#0D1518",
            panel="#111A1E",
            panel_lift="#172226",
            line="#2A393E",
            line_strong="#3C5358",
            text="#F2E9D8",
            text_muted="#A8B7B3",
            primary="#61D095",
            primary_hover="#7ADDA8",
            primary_deep="#17382B",
            on_primary="#0A1012",
            active="#E7B84B",
            danger="#E6544D",
            danger_deep="#562727",
        ),
        "dotfiles-outrun": _theme(
            "dotfiles-outrun",
            "Dotfiles Outrun",
            "The Doom Electric Outrun palette from the user's Qtile desktop.",
            ground="#170C32",
            panel_deep="#1B153A",
            panel="#202146",
            panel_lift="#2A2056",
            line="#56325F",
            line_strong="#92406E",
            text="#F3F4F5",
            text_muted="#D7B9D0",
            primary="#2DE2E6",
            primary_hover="#72F5F7",
            primary_deep="#173F51",
            on_primary="#170C32",
            active="#FBA922",
            danger="#DD546E",
            danger_deep="#4D1F3C",
        ),
        "nord": _theme(
            "nord",
            "Nord",
            "Polar-night surfaces with frost-blue controls.",
            ground="#2E3440",
            panel_deep="#282E39",
            panel="#3B4252",
            panel_lift="#434C5E",
            line="#4C566A",
            line_strong="#5E81AC",
            text="#ECEFF4",
            text_muted="#D8DEE9",
            primary="#88C0D0",
            primary_hover="#8FBCBB",
            primary_deep="#3B5368",
            on_primary="#20242C",
            active="#EBCB8B",
            danger="#BF616A",
            danger_deep="#4C3038",
        ),
        "dracula": _theme(
            "dracula",
            "Dracula",
            "Ink-dark violet surfaces with bright terminal accents.",
            ground="#282A36",
            panel_deep="#21222C",
            panel="#343746",
            panel_lift="#44475A",
            line="#525568",
            line_strong="#6272A4",
            text="#F8F8F2",
            text_muted="#C8C8D0",
            primary="#50FA7B",
            primary_hover="#69FF94",
            primary_deep="#24452E",
            on_primary="#20222B",
            active="#F1FA8C",
            danger="#FF5555",
            danger_deep="#5A2A34",
        ),
        "chatgpt-neutral": _theme(
            "chatgpt-neutral",
            "ChatGPT Neutral",
            "A calm neutral workspace inspired by modern conversational tools.",
            ground="#FFFFFF",
            panel_deep="#F7F7F8",
            panel="#ECECF1",
            panel_lift="#FFFFFF",
            line="#D9D9E3",
            line_strong="#B4B4C0",
            text="#202123",
            text_muted="#5F6368",
            primary="#10A37F",
            primary_hover="#0E8F70",
            primary_deep="#D1F4EA",
            on_primary="#0D0D0D",
            active="#9A6700",
            danger="#C92A2A",
            danger_deep="#FDE8E8",
        ),
    }
)

SIGNAL_CABIN_COLORS = {
    **THEME_REGISTRY["signal-cabin"].colors,
    "ready": THEME_REGISTRY["signal-cabin"].colors["primary"],
    "ready_hover": THEME_REGISTRY["signal-cabin"].colors["primary_hover"],
    "ready_deep": THEME_REGISTRY["signal-cabin"].colors["primary_deep"],
}

_FOREGROUND_BACKGROUND_ROLES: tuple[tuple[QPalette.ColorRole, QPalette.ColorRole], ...] = (
    (QPalette.ColorRole.WindowText, QPalette.ColorRole.Window),
    (QPalette.ColorRole.Text, QPalette.ColorRole.Base),
    (QPalette.ColorRole.ButtonText, QPalette.ColorRole.Button),
    (QPalette.ColorRole.PlaceholderText, QPalette.ColorRole.Base),
    (QPalette.ColorRole.HighlightedText, QPalette.ColorRole.Highlight),
    (QPalette.ColorRole.ToolTipText, QPalette.ColorRole.ToolTipBase),
)

_COLOR_GROUPS: tuple[QPalette.ColorGroup, ...] = (
    QPalette.ColorGroup.Active,
    QPalette.ColorGroup.Inactive,
    QPalette.ColorGroup.Disabled,
)


def _linear_channel(value: float) -> float:
    if value <= 0.04045:
        return value / 12.92
    return ((value + 0.055) / 1.055) ** 2.4


def _opaque_rgb(color: QColor, background: QColor | None = None) -> tuple[float, float, float]:
    red = color.redF()
    green = color.greenF()
    blue = color.blueF()
    alpha = color.alphaF()
    if alpha >= 1.0:
        return red, green, blue

    if background is None:
        background = QColor("white")
    bg_red, bg_green, bg_blue = _opaque_rgb(background)
    return (
        red * alpha + bg_red * (1.0 - alpha),
        green * alpha + bg_green * (1.0 - alpha),
        blue * alpha + bg_blue * (1.0 - alpha),
    )


def relative_luminance(color: QColor, *, background: QColor | None = None) -> float:
    """Return WCAG relative luminance for a Qt color."""
    red, green, blue = _opaque_rgb(color, background)
    return (
        0.2126 * _linear_channel(red)
        + 0.7152 * _linear_channel(green)
        + 0.0722 * _linear_channel(blue)
    )


def contrast_ratio(foreground: QColor, background: QColor) -> float:
    """Return the WCAG contrast ratio for a foreground/background pair."""
    background_luminance = relative_luminance(background)
    foreground_luminance = relative_luminance(foreground, background=background)
    lighter = max(foreground_luminance, background_luminance)
    darker = min(foreground_luminance, background_luminance)
    return (lighter + 0.05) / (darker + 0.05)


def _best_text_color(background: QColor) -> QColor:
    black = QColor("black")
    white = QColor("white")
    if contrast_ratio(black, background) >= contrast_ratio(white, background):
        return black
    return white


def _repair_group(
    palette: QPalette,
    group: QPalette.ColorGroup,
    pairs: Iterable[tuple[QPalette.ColorRole, QPalette.ColorRole]],
    minimum_contrast: float,
) -> None:
    for foreground_role, background_role in pairs:
        foreground = palette.color(group, foreground_role)
        background = palette.color(group, background_role)
        if contrast_ratio(foreground, background) >= minimum_contrast:
            continue
        palette.setColor(group, foreground_role, _best_text_color(background))


def repair_palette(
    source: QPalette,
    *,
    minimum_contrast: float = MIN_TEXT_CONTRAST,
) -> QPalette:
    """Copy a system palette and repair only unreadable foreground roles."""
    palette = QPalette(source)
    for group in _COLOR_GROUPS:
        _repair_group(
            palette,
            group,
            _FOREGROUND_BACKGROUND_ROLES,
            minimum_contrast,
        )
    return palette


def apply_readable_palette(
    app: QApplication,
    *,
    minimum_contrast: float = MIN_TEXT_CONTRAST,
) -> QPalette:
    """Repair the host palette and install it as Zara Desktop's app palette."""
    palette = repair_palette(app.palette(), minimum_contrast=minimum_contrast)
    app.setPalette(palette)
    return palette


def resolve_theme(theme_key: str | None) -> ThemeDefinition:
    """Return a known theme, falling back to the durable default."""
    return THEME_REGISTRY.get(theme_key or "", THEME_REGISTRY["outrun"])


def build_theme_palette(theme_key: str = "outrun") -> QPalette:
    """Build one accessible palette from the semantic desktop registry."""
    colors = resolve_theme(theme_key).colors
    palette = QPalette()
    for group in _COLOR_GROUPS:
        palette.setColor(group, QPalette.ColorRole.Window, QColor(colors["ground"]))
        palette.setColor(group, QPalette.ColorRole.WindowText, QColor(colors["text"]))
        palette.setColor(group, QPalette.ColorRole.Base, QColor(colors["panel_deep"]))
        palette.setColor(group, QPalette.ColorRole.AlternateBase, QColor(colors["panel"]))
        palette.setColor(group, QPalette.ColorRole.Text, QColor(colors["text"]))
        palette.setColor(group, QPalette.ColorRole.Button, QColor(colors["panel_lift"]))
        palette.setColor(group, QPalette.ColorRole.ButtonText, QColor(colors["text"]))
        palette.setColor(group, QPalette.ColorRole.PlaceholderText, QColor(colors["text_muted"]))
        palette.setColor(group, QPalette.ColorRole.Highlight, QColor(colors["primary"]))
        palette.setColor(group, QPalette.ColorRole.HighlightedText, QColor(colors["on_primary"]))
        palette.setColor(group, QPalette.ColorRole.ToolTipBase, QColor(colors["panel_lift"]))
        palette.setColor(group, QPalette.ColorRole.ToolTipText, QColor(colors["text"]))
        palette.setColor(group, QPalette.ColorRole.Link, QColor(colors["primary"]))
        palette.setColor(group, QPalette.ColorRole.LinkVisited, QColor(colors["active"]))
    return repair_palette(palette)


def build_signal_cabin_palette() -> QPalette:
    """Retain the original public helper for compatibility."""
    return build_theme_palette("signal-cabin")


def desktop_stylesheet(theme_key: str = "outrun") -> str:
    """Return Zara Desktop's complete stylesheet for one theme."""
    colors = resolve_theme(theme_key).colors
    return f"""
QWidget {{
    background: {colors["ground"]};
    color: {colors["text"]};
    font-family: "Adwaita Sans";
    font-size: 14px;
    selection-background-color: {colors["primary"]};
    selection-color: {colors["on_primary"]};
}}

QWidget#zaraQuickCopilot,
QWidget#zaraCopilot,
QWidget#zaraFullChat,
QWidget#zaraSettings,
QWidget#zaraStatusWindow {{
    background: {colors["ground"]};
}}

QLabel {{ background: transparent; }}

QFrame#zaraQuickHeader,
QFrame#zaraConversationHeader {{
    background: transparent;
    border: none;
}}

QLabel#zaraBrandName {{
    color: {colors["text"]};
    font-family: "Nimbus Sans Narrow";
    font-size: 19px;
    font-weight: 700;
    letter-spacing: 3px;
}}

QLabel#zaraSurfaceName,
QLabel#zaraProviderStatus,
QLabel#zaraQuickProvider,
QLabel#zaraRuntimeDetail,
QLabel#zaraQuickRuntimeDetail {{
    color: {colors["text_muted"]};
}}

QLabel#zaraConversationTitle,
QLabel#zaraQuickTitle,
QLabel#zaraTitle {{
    color: {colors["text"]};
    font-family: "Adwaita Sans";
    font-size: 20px;
    font-weight: 700;
}}

QFrame#zaraRuntimeRail {{
    background: {colors["panel"]};
    border: 1px solid {colors["line"]};
    border-radius: 12px;
}}

QFrame#zaraStatusLamp {{
    background: {colors["primary"]};
    border: none;
    border-radius: 4px;
}}

QFrame#zaraStatusLamp[runtimeState="starting"],
QFrame#zaraStatusLamp[runtimeState="thinking"],
QFrame#zaraStatusLamp[runtimeState="tool-running"] {{ background: {colors["active"]}; }}
QFrame#zaraStatusLamp[runtimeState="error"],
QFrame#zaraStatusLamp[runtimeState="disconnected"] {{ background: {colors["danger"]}; }}

QLabel#zaraRuntimeStatus,
QLabel#zaraQuickRuntimeStatus {{
    color: {colors["primary"]};
    font-family: "Hack Nerd Font Mono";
    font-size: 11px;
    font-weight: 700;
    letter-spacing: 1px;
}}

QLabel#zaraRuntimeStatus[runtimeState="starting"],
QLabel#zaraQuickRuntimeStatus[runtimeState="starting"] {{ color: {colors["active"]}; }}
QLabel#zaraRuntimeStatus[runtimeState="error"],
QLabel#zaraQuickRuntimeStatus[runtimeState="error"] {{ color: {colors["danger"]}; }}

QLabel#zaraCommandError,
QLabel#zaraQuickCommandError,
QLabel#zaraMessageError {{
    background: {colors["danger_deep"]};
    color: {colors["text"]};
    border: 1px solid {colors["danger"]};
    border-radius: 9px;
    padding: 9px 11px;
}}

QWidget#zaraConversationSidebar {{
    background: {colors["panel_deep"]};
    border: none;
}}

QWidget#zaraConversationHistoryPanel {{
    background: {colors["panel"]};
    border: 1px solid {colors["line"]};
    border-radius: 20px;
}}

QWidget#zaraPrologInspector {{
    background: {colors["panel_deep"]};
    border: 1px solid {colors["line"]};
    border-radius: 20px;
}}

QLabel#zaraInspectorHint,
QLabel#zaraInspectorQueryStatus,
QLabel#zaraInspectorSavedFactsLabel {{ color: {colors["text_muted"]}; }}

QLineEdit,
QPlainTextEdit,
QTextBrowser,
QListWidget {{
    color: {colors["text"]};
    background: {colors["panel_deep"]};
    border: 1px solid {colors["line"]};
    border-radius: 10px;
    padding: 9px 11px;
}}

QLineEdit:focus,
QPlainTextEdit:focus,
QTextBrowser:focus,
QListWidget:focus {{
    border-color: {colors["primary"]};
}}

QListWidget#zaraConversationHistory {{
    background: transparent;
    border: none;
    border-radius: 0;
    padding: 4px 0;
    outline: none;
}}

QListWidget#zaraConversationHistory::item {{
    color: {colors["text_muted"]};
    border-radius: 9px;
    margin: 2px 0;
    padding: 10px 12px;
}}

QListWidget#zaraConversationHistory::item:hover {{
    color: {colors["text"]};
    background: {colors["panel"]};
}}

QListWidget#zaraConversationHistory::item:selected {{
    color: {colors["text"]};
    background: {colors["primary_deep"]};
}}

QListWidget#zaraSettingsCategories,
QListWidget#zaraFactList {{
    background: transparent;
    border: none;
    border-radius: 0;
    padding: 4px 0;
    outline: none;
}}

QListWidget#zaraSettingsCategories::item,
QListWidget#zaraFactList::item {{
    color: {colors["text_muted"]};
    border-radius: 9px;
    margin: 2px 0;
    padding: 10px 12px;
}}

QListWidget#zaraSettingsCategories::item:hover,
QListWidget#zaraFactList::item:hover {{
    color: {colors["text"]};
    background: {colors["panel"]};
}}

QListWidget#zaraSettingsCategories::item:selected,
QListWidget#zaraFactList::item:selected {{
    color: {colors["text"]};
    background: {colors["primary_deep"]};
}}

QScrollArea#zaraConversationViewport,
QScrollArea#zaraThemeStrip,
QScrollArea#zaraConversationViewport > QWidget > QWidget {{
    background: transparent;
    border: none;
}}

QWidget#zaraMessageContainer {{
    background: transparent;
    border: none;
}}

QFrame#zaraMessage {{
    background: transparent;
    border: none;
}}

QFrame#zaraMessageBubble {{
    background: {colors["panel"]};
    border: none;
    border-radius: 16px;
}}

QFrame#zaraMessageBubble[messageRole="user"] {{
    background: {colors["primary_deep"]};
    border-bottom-right-radius: 6px;
}}

QFrame#zaraMessageBubble[messageRole="assistant"] {{
    background: {colors["panel_lift"]};
    border-bottom-left-radius: 6px;
}}

QFrame#zaraMessageBubble[messageRole="system"] {{
    background: {colors["danger_deep"]};
}}

QFrame#zaraMessageBubble[messageKind="activity"] {{
    background: {colors["panel_deep"]};
    border: 1px solid {colors["line"]};
    border-left: 3px solid {colors["primary"]};
    border-radius: 12px;
}}

QFrame#zaraMessageBubble[bubblePolicy="column"] {{
    background: transparent;
    border: none;
    border-radius: 0px;
}}

QLabel#zaraMessageRole,
QPushButton#zaraMessageAction {{
    background: transparent;
    border: none;
    border-radius: 4px;
    padding: 2px;
}}

QWidget#zaraReplyActions {{
    background: transparent;
    border: none;
}}

QPushButton#zaraMessageAction:hover {{ background: {colors["panel_lift"]}; }}

QPushButton#zaraMessageAction:pressed {{ background: {colors["panel_deep"]}; }}

QPushButton#zaraInspectorHintDismiss,
QPushButton#zaraExpandActivity {{
    background: transparent;
    border: none;
    padding: 0px;
}}

QPushButton#zaraActivitySummary {{
    background: transparent;
    border: none;
    border-radius: 4px;
    color: {colors["text_muted"]};
    padding: 2px 6px;
    text-align: left;
    min-height: 0;
}}

QPushButton#zaraActivitySummary:hover {{
    background: {colors["panel_lift"]};
    color: {colors["text"]};
}}

QLabel#zaraMessageStatus {{
    color: {colors["text_muted"]};
    font-family: "Hack Nerd Font Mono";
    font-size: 11px;
    font-weight: 700;
    letter-spacing: 0.5px;
}}

QLabel#zaraMessageStatus[messageStatus="streaming"],
QLabel#zaraMessageStatus[messageStatus="pending"] {{ color: {colors["active"]}; }}
QLabel#zaraMessageStatus[messageStatus="error"] {{ color: {colors["danger"]}; }}
QLabel#zaraMessageStatus[messageStatus="complete"] {{ color: {colors["primary"]}; }}

QFrame#zaraMessageBubble[messageRole="user"] QLabel#zaraMessageRole {{ color: {colors["primary"]}; }}

QTextBrowser#zaraMessageBody,
QTextBrowser#zaraMessageBody QWidget {{
    background: transparent;
    border: none;
    border-radius: 0;
    padding: 0;
}}

QWidget#zaraMessageContent,
QWidget#zaraMessageContent QWidget {{
    background: transparent;
    border: none;
}}

QFrame#zaraCodeBlock {{
    background: {colors["panel_deep"]};
    border: 1px solid {colors["line_strong"]};
    border-radius: 10px;
}}

QPlainTextEdit#zaraCodeEditor, QPlainTextEdit#zaraToolInputs {{
    background: {colors["ground"]};
    border: none;
    border-radius: 7px;
    color: {colors["text"]};
    font-family: "Hack Nerd Font Mono";
}}

QLabel#zaraToolSection {{
    color: {colors["text_muted"]};
    font-size: 11px;
    font-weight: 700;
    letter-spacing: 0.5px;
}}

QFrame#zaraComposerShell {{
    background: {colors["panel_deep"]};
    border: 1px solid {colors["line"]};
    border-radius: 20px;
}}

QFrame#zaraComposerShell:focus-within {{ border-color: {colors["primary"]}; }}

QFrame#zaraComposerShell QPlainTextEdit {{
    background: transparent;
    border: none;
    border-radius: 0;
    padding: 7px 8px;
}}

QFrame#zaraSteeringQueue {{
    background: {colors["panel_lift"]};
    border: 1px solid {colors["line"]};
    border-radius: 12px;
}}

QLabel#zaraSteeringQueueLabel {{
    color: {colors["text_muted"]};
    font-family: "Adwaita Sans";
    font-size: 11px;
    font-weight: 600;
}}

QLabel#zaraSteeringQueueText {{ color: {colors["text"]}; }}

QPushButton#zaraSteeringRemove {{
    background: transparent;
    border: none;
    border-radius: 8px;
    color: {colors["text_muted"]};
    font-size: 13px;
    min-width: 20px;
    max-width: 20px;
    min-height: 20px;
    max-height: 20px;
}}

QPushButton#zaraSteeringRemove:hover {{
    background: {colors["panel_deep"]};
    color: {colors["danger"]};
}}

QPushButton#zaraSteeringSendNow {{
    background: transparent;
    border: none;
    border-radius: 8px;
    color: {colors["text_muted"]};
    font-size: 13px;
    min-width: 20px;
    max-width: 20px;
    min-height: 20px;
    max-height: 20px;
}}

QPushButton#zaraSteeringSendNow:hover {{
    background: {colors["panel_deep"]};
    color: {colors["primary"]};
}}

QFrame#zaraApprovalBar {{
    background: {colors["panel_deep"]};
    border: 1px solid {colors["line"]};
    border-radius: 10px;
}}

QLabel#zaraApprovalGlyph {{ background: transparent; border: none; }}

QLabel#zaraApprovalTool {{
    color: {colors["text"]};
    font-family: "Adwaita Mono", monospace;
    font-size: 11px;
    font-weight: 600;
}}

QLabel#zaraApprovalPrompt {{ color: {colors["text_muted"]}; font-size: 11px; }}

QLabel#zaraApprovalInputs {{
    color: {colors["text_muted"]};
    font-family: "Adwaita Mono", monospace;
    font-size: 11px;
    padding-left: 8px;
    border-left: 1px solid {colors["line"]};
}}

QPushButton#zaraApprovalExpand {{
    background: transparent;
    border: none;
    border-radius: 8px;
    min-width: 20px;
    max-width: 20px;
    min-height: 20px;
    max-height: 20px;
}}

QPushButton#zaraApprovalAllow, QPushButton#zaraApprovalAlways, QPushButton#zaraApprovalDeny {{
    min-height: 24px;
    max-height: 24px;
    padding: 0 10px;
    border-radius: 7px;
    font-size: 11px;
}}

QPushButton#zaraApprovalAllow {{
    background: {colors["primary"]};
    border: 1px solid {colors["primary"]};
    color: {colors["panel_deep"]};
    font-weight: 600;
}}

QPushButton#zaraApprovalAlways {{
    background: transparent;
    border: 1px solid {colors["line_strong"]};
    color: {colors["text"]};
}}

QPushButton#zaraApprovalAllow:hover {{
    border: 1px solid {colors["text"]};
}}

QPushButton#zaraApprovalAlways:hover {{
    background: {colors["panel_lift"]};
}}

QPushButton#zaraApprovalDeny {{
    background: transparent;
    border: 1px solid {colors["danger"]};
    color: {colors["danger"]};
    font-weight: 600;
}}

QPushButton#zaraApprovalDeny:hover {{
    background: {colors["danger_deep"]};
    color: {colors["text"]};
}}

QPushButton#zaraApprovalDeny:disabled {{
    border-color: {colors["line"]};
    color: {colors["text_muted"]};
}}

QFrame#zaraApprovalHistoryBar {{
    background: {colors["panel_deep"]};
    border: 1px solid {colors["line"]};
    border-radius: 10px;
}}

QLabel#zaraApprovalHistoryHeader {{ color: {colors["text_muted"]}; font-size: 11px; }}

QLabel#zaraApprovalHistoryBody {{
    color: {colors["text_muted"]};
    font-family: "Adwaita Mono", monospace;
    font-size: 11px;
    padding-left: 8px;
    border-left: 1px solid {colors["line"]};
}}

QPushButton#zaraApprovalHistoryToggle {{
    background: transparent;
    border: none;
    border-radius: 8px;
    min-width: 20px;
    max-width: 20px;
    min-height: 20px;
    max-height: 20px;
}}

QPushButton#zaraPermissionChip {{
    background: transparent;
    border: none;
    min-width: 28px;
    max-width: 28px;
    min-height: 28px;
    max-height: 28px;
    padding: 0;
}}

QPushButton#zaraPermissionChip:hover {{
    background: {colors["panel_lift"]};
    border-radius: 8px;
}}

QFrame#zaraConversationEmptyState {{
    background: transparent;
    border: none;
}}

QLabel#zaraEmptyStateTitle {{
    color: {colors["text"]};
    font-family: "Adwaita Sans";
    font-size: 24px;
    font-weight: 700;
}}

QLabel#zaraEmptyStateDetail {{ color: {colors["text_muted"]}; }}

QPushButton {{
    min-height: 36px;
    padding: 0 14px;
    color: {colors["text"]};
    background: {colors["panel_lift"]};
    border: 1px solid {colors["line_strong"]};
    border-radius: 12px;
    font-weight: 600;
}}

QPushButton:hover {{ background: {colors["line"]}; }}
QPushButton:focus {{ border-color: {colors["primary"]}; }}

QPushButton[iconButton="true"] {{
    min-height: 0;
    padding: 4px;
    background: transparent;
    border: none;
    border-radius: 8px;
}}

QPushButton[iconButton="true"]:hover {{ background: {colors["panel_lift"]}; }}

QPushButton[iconButton="true"]:pressed {{ background: {colors["panel_deep"]}; }}
QPushButton:disabled {{
    color: {colors["text_muted"]};
    background: {colors["panel"]};
    border-color: {colors["line"]};
}}

QPushButton#zaraThemePreview {{
    min-height: 72px;
    max-height: 72px;
    padding: 0;
}}

QPushButton#zaraPrimaryAction {{
    color: {colors["on_primary"]};
    background: {colors["primary"]};
    border-color: {colors["primary"]};
}}

QPushButton#zaraPrimaryAction:hover {{
    background: {colors["primary_hover"]};
    border-color: {colors["primary_hover"]};
}}

QPushButton#zaraPrimaryAction:disabled {{
    color: {colors["text_muted"]};
    background: {colors["panel"]};
    border-color: {colors["line"]};
}}

QPushButton#zaraDangerAction {{
    color: {colors["danger"]};
    background: transparent;
    border-color: {colors["danger"]};
}}

QPushButton#zaraDangerAction:hover {{
    color: {colors["text"]};
    background: {colors["danger_deep"]};
}}

QPushButton#zaraDangerAction:disabled {{
    color: {colors["text_muted"]};
    background: transparent;
    border-color: {colors["line"]};
}}

QPushButton#zaraComposerAction {{
    min-width: 38px;
    max-width: 38px;
    min-height: 38px;
    max-height: 38px;
    padding: 0;
    color: {colors["on_primary"]};
    background: {colors["primary"]};
    border: 1px solid {colors["primary"]};
    border-radius: 12px;
}}

QPushButton#zaraComposerAction:hover {{
    background: {colors["primary_hover"]};
    border-color: {colors["primary_hover"]};
}}

QPushButton#zaraComposerAction:disabled {{
    background: {colors["panel"]};
    border-color: {colors["line"]};
}}

QPushButton#zaraComposerAction[actionMode="stop"] {{
    color: {colors["text"]};
    background: {colors["danger"]};
    border-color: {colors["danger"]};
}}

QPushButton#zaraComposerAction[actionMode="stop"]:hover {{
    background: {colors["danger_deep"]};
}}

QWidget#zaraSettingsRail,
QWidget#zaraKnowledgeStudioRail {{
    background: {colors["panel_deep"]};
    border-right: 1px solid {colors["line"]};
}}

QFrame#zaraSettingsHeader,
QFrame#zaraSettingsFooter {{
    background: transparent;
    border: none;
    border-bottom: 1px solid {colors["line"]};
}}

QPlainTextEdit#zaraPrologEditor,
QPlainTextEdit#zaraConfigEditor {{
    font-family: "Hack Nerd Font Mono";
    font-size: 13px;
}}

QFrame#zaraSettingsFooter {{
    border-top: 1px solid {colors["line"]};
    border-bottom: none;
}}

QLabel#zaraSectionTitle {{
    color: {colors["text"]};
    font-size: 21px;
    font-weight: 700;
}}

QLabel#zaraSectionDescription,
QLabel#zaraSettingsHint {{ color: {colors["text_muted"]}; }}

QComboBox,
QSpinBox,
QDoubleSpinBox {{
    color: {colors["text"]};
    background: {colors["panel_deep"]};
    border: 1px solid {colors["line"]};
    border-radius: 9px;
    min-height: 34px;
    padding: 0 10px;
}}

QComboBox:focus,
QSpinBox:focus,
QDoubleSpinBox:focus {{ border-color: {colors["primary"]}; }}

QComboBox QAbstractItemView {{
    color: {colors["text"]};
    background: {colors["panel_lift"]};
    selection-color: {colors["on_primary"]};
    selection-background-color: {colors["primary"]};
    border: 1px solid {colors["line_strong"]};
}}

QCheckBox {{ spacing: 9px; background: transparent; }}
QCheckBox::indicator {{
    width: 17px;
    height: 17px;
    border: 1px solid {colors["line_strong"]};
    border-radius: 5px;
    background: {colors["panel_deep"]};
}}
QCheckBox::indicator:checked {{
    background: {colors["primary"]};
    border-color: {colors["primary"]};
}}

QSplitter::handle {{ background: {colors["line"]}; width: 1px; }}

QScrollBar:vertical {{
    background: transparent;
    width: 10px;
    margin: 4px 2px;
}}

QScrollBar::handle:vertical {{
    background: {colors["line_strong"]};
    border-radius: 4px;
    min-height: 28px;
}}

QScrollBar::handle:vertical:hover {{ background: {colors["text_muted"]}; }}
QScrollBar::add-line:vertical,
QScrollBar::sub-line:vertical,
QScrollBar::add-page:vertical,
QScrollBar::sub-page:vertical {{ height: 0; background: transparent; }}

QToolTip {{
    color: {colors["text"]};
    background: {colors["panel_lift"]};
    border: 1px solid {colors["line_strong"]};
    padding: 6px 8px;
}}
""".strip()


def apply_desktop_theme(app: QApplication, theme_key: str = "outrun") -> QPalette:
    """Install the complete visual system before desktop widgets are built."""
    app.setStyle("Fusion")
    theme = resolve_theme(theme_key)
    palette = build_theme_palette(theme.key)
    app.setPalette(palette)
    app.setStyleSheet(desktop_stylesheet(theme.key))
    app.setProperty("zaraTheme", theme.key)
    return palette


def refresh_dynamic_style(widget) -> None:
    """Re-evaluate stylesheet selectors after a dynamic property changes."""
    style = widget.style()
    style.unpolish(widget)
    style.polish(widget)
    widget.update()


__all__ = [
    "ANDROID_ROLE_DERIVATIONS",
    "ANDROID_THEME_SOURCE",
    "ANDROID_THEME_TOKENS",
    "MIN_TEXT_CONTRAST",
    "SIGNAL_CABIN_COLORS",
    "THEME_REGISTRY",
    "RoleDerivation",
    "ThemeDefinition",
    "apply_desktop_theme",
    "apply_readable_palette",
    "build_theme_palette",
    "build_signal_cabin_palette",
    "contrast_ratio",
    "desktop_stylesheet",
    "refresh_dynamic_style",
    "relative_luminance",
    "repair_palette",
    "resolve_theme",
]
