from pathlib import Path
import json
import re
import xml.etree.ElementTree as ET


ROOT = Path(__file__).resolve().parents[1]
PACKAGING = ROOT / "packaging"
SCRIPTS = ROOT / "scripts"
APP_ID = "actor.starintel.zara"

FORMATS = ("deb", "rpm", "arch", "appimage", "flatpak")

REQUIRED_FILES = {
    "shared": (
        "packaging/README.md",
        "packaging/build.sh",
        "packaging/lib/common.sh",
        "packaging/payload/build-payload.sh",
        "packaging/payload/zara-wrapper.sh",
    ),
    "deb": (
        "packaging/deb/control",
        "packaging/deb/build-deb.sh",
    ),
    "rpm": (
        "packaging/rpm/zara.spec",
        "packaging/rpm/build-rpm.sh",
    ),
    "arch": (
        "packaging/arch/PKGBUILD",
        "packaging/arch/build-arch.sh",
    ),
    "appimage": (
        "packaging/appimage/build-appimage.sh",
        "packaging/appimage/zara.desktop",
        "packaging/appimage/actor.starintel.zara.metainfo.xml",
        "packaging/appimage/zara.svg",
    ),
    "flatpak": (
        "packaging/flatpak/actor.starintel.zara.json",
        "packaging/flatpak/actor.starintel.zara.metainfo.xml",
        "packaging/flatpak/build-flatpak.sh",
    ),
    "docker_tests": tuple(
        f"scripts/test-package-{fmt}.sh" for fmt in FORMATS
    ),
}


def test_packaging_tree_exists():
    for group, files in REQUIRED_FILES.items():
        for rel in files:
            path = ROOT / rel
            assert path.is_file(), f"missing {group} file: {rel}"


def test_flatpak_manifest_uses_starintel_app_id():
    manifest = json.loads(
        (PACKAGING / "flatpak" / f"{APP_ID}.json").read_text()
    )
    assert manifest.get("id") == APP_ID or manifest.get("app-id") == APP_ID
    assert manifest.get("command") == "zara"


def test_flatpak_metainfo_parses_and_declares_app():
    metainfo = (
        PACKAGING / "flatpak" / f"{APP_ID}.metainfo.xml"
    ).read_text()
    root = ET.fromstring(metainfo)
    assert root.tag == "component"
    assert root.findtext("id") == APP_ID


def test_readme_documents_all_five_formats():
    readme = (PACKAGING / "README.md").read_text()
    for marker in (".deb", ".rpm", "PKGBUILD", "AppImage", "Flatpak"):
        assert marker in readme, f"README does not mention {marker}"


def test_readme_documents_flatpak_sandbox_config_locations():
    readme = (PACKAGING / "README.md").read_text()
    assert "~/.var/app/actor.starintel.zara/config/zarathushtra/config.toml" in readme
    assert "~/.var/app/actor.starintel.zara/data" in readme
    assert "config.toml" in readme
    assert "swi-prolog" in readme or "swipl" in readme


def test_readme_documents_payload_layout():
    readme = (PACKAGING / "README.md").read_text()
    assert "/opt/zara" in readme


def test_each_format_has_a_docker_install_test():
    images = {
        "deb": "debian:12",
        "rpm": "fedora:41",
        "arch": "archlinux",
        "appimage": "ubuntu:24.04",
        "flatpak": "ubuntu:24.04",
    }
    for fmt, image in images.items():
        script = (SCRIPTS / f"test-package-{fmt}.sh").read_text()
        assert "docker run" in script, f"{fmt}: no docker run (fresh container required)"
        assert image in script, f"{fmt}: expected {image} container image"


def test_install_tests_invoke_the_real_package_file():
    expected = {
        "deb": (
            re.compile(r"zara_[^\"']*\.deb"),
            ("dpkg -i", "apt-get install -y"),
            "zara --help",
        ),
        "rpm": (
            re.compile(r"zara-[^\"']*\.rpm"),
            ("dnf install -y",),
            "zara --help",
        ),
        "arch": (
            re.compile(r"zara-[^\"']*\.pkg\.tar\.zst"),
            ("makepkg -i", "pacman -Qi"),
            "zara --help",
        ),
        "appimage": (
            re.compile(r"zara-[^\"']*\.AppImage"),
            ("--appimage-extract-and-run", "--help"),
            "--help",
        ),
        "flatpak": (
            re.compile(r"zara-[^\"']*\.flatpak"),
            (
                "flatpak install --user",
                f"flatpak run {APP_ID} --help",
            ),
            "zara --help",
        ),
    }
    for fmt, (artifact_pattern, commands, gate) in expected.items():
        script = (SCRIPTS / f"test-package-{fmt}.sh").read_text()
        assert artifact_pattern.search(script), (
            f"{fmt}: install test does not reference the real artifact"
        )
        for command in commands:
            assert command in script, f"{fmt}: missing install/run command {command!r}"
        assert gate in script, f"{fmt}: gate must invoke `zara --help`"


def test_install_tests_check_the_gate_exit_status():
    for fmt in FORMATS:
        script = (SCRIPTS / f"test-package-{fmt}.sh").read_text()
        assert re.search(r"--help[^\n]*(\|\| exit|\n.*exit 1|.*exit 2)", script) or (
            "exit 1" in script and "set -euo pipefail" in script
        ), f"{fmt}: install test does not fail on a broken gate"


def test_docker_tests_run_the_help_gate_in_the_container():
    for fmt in FORMATS:
        script = (SCRIPTS / f"test-package-{fmt}.sh").read_text()
        help_line = [line for line in script.splitlines() if "--help" in line]
        assert help_line, f"{fmt}: no zara --help gate"
        gate = "\n".join(help_line)
        assert "usage" in gate or "out=" in gate or "grep" in gate or "exit" in gate, (
            f"{fmt}: --help gate must assert on real output, not just exit status"
        )


def test_version_is_sourced_from_version_properties():
    common = (PACKAGING / "lib" / "common.sh").read_text()
    assert "version.properties" in common
    assert "zara.version" in common


def test_build_orchestrator_covers_all_formats():
    build = (PACKAGING / "build.sh").read_text()
    for fmt in FORMATS:
        assert fmt in build, f"build.sh does not cover {fmt}"


def test_payload_wrapper_mounts_the_bundled_runtime():
    wrapper = (PACKAGING / "payload" / "zara-wrapper.sh").read_text()
    assert "/opt/zara" in wrapper
    assert "PYTHONPATH" in wrapper
    assert "{{BOOTSTRAP}}" in wrapper


def test_launchers_are_generated_from_the_wheel_entry_points():
    generator = (PACKAGING / "payload" / "gen-wrappers.py").read_text()
    assert "entry_points.txt" in generator
    assert "console_scripts" in generator
    assert '"$ZARA_ROOT/python/bin/python3"' in generator


def test_payload_builds_a_relocatable_python_with_the_wheel_and_prolog_kb():
    payload = (PACKAGING / "payload" / "build-payload.sh").read_text()
    assert "pip" in payload
    assert "main.pl" in payload
    assert "kb" in payload and "modules" in payload


def test_deb_and_rpm_depend_on_system_swi_prolog():
    control = (PACKAGING / "deb" / "control").read_text()
    assert re.search(r"Depends:.*swi-prolog", control)
    spec = (PACKAGING / "rpm" / "zara.spec").read_text()
    assert re.search(r"Requires:.*(swi-prolog|\bpl\b)", spec)
    pkgbuild = (PACKAGING / "arch" / "PKGBUILD").read_text()
    assert "swi-prolog" in pkgbuild


def test_flatpak_and_appimage_ship_their_own_prolog_runtime():
    appimage = (PACKAGING / "appimage" / "build-appimage.sh").read_text()
    assert "swipl" in appimage or "swi-prolog" in appimage
    flatpak = (PACKAGING / "flatpak" / f"{APP_ID}.json").read_text()
    assert "swipl" in flatpak or "swi-prolog" in flatpak


def test_dependency_lock_is_ordered_like_the_build_gate():
    """The payload build freezes the vendored tree sorted case-insensitively
    and byte-diffs it against the committed lock; the lock must be stored in
    exactly that order or the first real build dies on false drift
    (council finding F2)."""
    lock = (PACKAGING / "payload" / "requirements.lock").read_text()
    lines = lock.splitlines()
    assert lines, "requirements.lock must not be empty"
    names = [line.split("==", 1)[0] for line in lines]
    assert names == sorted(names, key=str.lower), (
        "requirements.lock must order pins by bare name exactly like the "
        "build gate's freeze (sorted key=str.lower over names) or the "
        "drift gate false-fails on prefix-tie names"
    )
    assert len(lines) == len(set(lines)), "duplicate pins in requirements.lock"


def test_payload_build_gates_vendored_deps_on_the_lock():
    build = (PACKAGING / "payload" / "build-payload.sh").read_text()
    assert "requirements-frozen.txt" in build
    assert "requirements.lock" in build
    assert "lock-drift.log" in build
    assert "exit 1" in build
