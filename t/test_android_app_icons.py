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
