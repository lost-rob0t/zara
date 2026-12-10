"""Launcher-icon contract for every installable Android app module.

Every module that ships an APK must declare the adaptive launcher icon:
a manifest android:icon reference plus the mipmap/drawable/color
resources it resolves to. The F-Droid index and the launcher otherwise
fall back to the default system glyph (or skip icons entirely).
"""

from __future__ import annotations

import pathlib
import re


ROOT = pathlib.Path(__file__).resolve().parents[1]
ANDROID = ROOT / "android"


def application_modules():
    modules = []
    for gradle in sorted(ANDROID.glob("*/build.gradle.kts")):
        text = gradle.read_text()
        ids = re.findall(r'applicationId\s*=\s*"([^"]+)"', text)
        if ids:
            modules.append((gradle.parent, ids[0]))
    return modules


def _res(module: pathlib.Path, *parts: str) -> pathlib.Path:
    return module / "src/main/res" / pathlib.Path(*parts)


def test_there_are_application_modules_to_contract_over():
    modules = application_modules()
    assert len(modules) >= 14, f"expected the full fleet, found {[m.name for m, _ in modules]}"


def test_every_application_module_declares_the_launcher_icon():
    missing = []
    for module, app_id in application_modules():
        manifest = (module / "src/main/AndroidManifest.xml").read_text()
        if 'android:icon="@mipmap/ic_launcher"' not in manifest:
            missing.append(f"{module.name} ({app_id}): manifest android:icon")
    assert not missing, "modules without a launcher icon reference:\n" + "\n".join(missing)


def test_every_application_module_carries_the_adaptive_icon_resources():
    missing = []
    for module, app_id in application_modules():
        adaptive = _res(module, "mipmap-anydpi-v26", "ic_launcher.xml")
        foreground = _res(module, "drawable", "ic_zara_foreground.xml")
        colors = _res(module, "values", "zara_icon_colors.xml")
        for path in (adaptive, foreground, colors):
            if not path.is_file():
                missing.append(f"{module.name} ({app_id}): {path.relative_to(ANDROID)}")
        if adaptive.is_file() and "ic_zara_foreground" not in adaptive.read_text():
            missing.append(f"{module.name} ({app_id}): adaptive icon must use ic_zara_foreground")
        if colors.is_file() and "zara_icon_background" not in colors.read_text():
            missing.append(f"{module.name} ({app_id}): icon background color missing")
    assert not missing, "modules missing icon resources:\n" + "\n".join(missing)


def test_every_adaptive_icon_sets_the_monochrome_layer():
    for module, _app_id in application_modules():
        adaptive = _res(module, "mipmap-anydpi-v26", "ic_launcher.xml")
        assert adaptive.is_file(), f"{module.name}: adaptive icon missing"
        text = adaptive.read_text()
        assert "<monochrome" in text, f"{module.name}: themed-icon layer missing"


def test_every_application_module_has_a_distinct_foreground_glyph():
    seen = {}
    duplicates = []
    for module, app_id in application_modules():
        foreground = _res(module, "drawable", "ic_zara_foreground.xml").read_text()
        if foreground in seen:
            duplicates.append(f"{module.name} ({app_id}) reuses {seen[foreground]}'s glyph")
        else:
            seen[foreground] = module.name
    assert not duplicates, "duplicate foreground glyphs:\n" + "\n".join(duplicates)


def _path_positions(path_data: str) -> list[float]:
    """Position coordinates from a pathData string.

    Arc (A) commands carry rx/ry/rotation before the endpoint; those are
    sizes, not positions, and are skipped. H/V carry one position each;
    everything else is x/y pairs.
    """
    tokens = re.findall(r"([MLHVCSQTAZ])|(-?\d+\.?\d*)", path_data)
    positions, pending_cmd, skip = [], None, 0
    for cmd, num in tokens:
        if cmd:
            pending_cmd = cmd
            skip = 0
            continue
        value = float(num)
        if pending_cmd == "A":
            skip += 1
            if skip <= 5:
                continue  # rx, ry, rotation, largeArc, sweep
            positions.append(value)
            if skip == 7:
                skip = 0
        elif pending_cmd in ("H", "V"):
            positions.append(value)
        elif pending_cmd is not None:
            positions.append(value)
    return positions


def test_every_foreground_stays_inside_the_adaptive_safe_zone():
    # The adaptive icon masks to the middle ~66dp; every position in the
    # glyph geometry must stay inside an 18..90 window (72dp box
    # centered at 54,54) so nothing renders outside the mask.
    for module, app_id in application_modules():
        text = _res(module, "drawable", "ic_zara_foreground.xml").read_text()
        for path_data in re.findall(r'pathData="([^"]+)"', text):
            positions = _path_positions(path_data)
            outside = [v for v in positions if not 18 <= v <= 90]
            assert not outside, f"{module.name} ({app_id}): coords outside safe zone: {outside[:4]}"
