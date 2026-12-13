"""Exercise installed native Android surfaces and retain screenshot evidence."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import time
import xml.etree.ElementTree as ET


REPO_ROOT = Path(__file__).resolve().parents[2]
SOURCE_SHA_RE = re.compile(r"[0-9a-f]{40}")
UI_DUMP_PATH = "/data/local/tmp/zara-acceptance.xml"
UI_DUMP_ATTEMPTS = 3
UI_DUMP_RETRY_DELAY_SECONDS = 0.2


def verified_source_sha(claimed_source_sha: str | None) -> str:
    actual_source_sha = subprocess.check_output(
        ["git", "rev-parse", "HEAD"],
        cwd=REPO_ROOT,
        text=True,
    ).strip()
    if not SOURCE_SHA_RE.fullmatch(actual_source_sha):
        raise RuntimeError(f"Repository HEAD is not an immutable source SHA: {actual_source_sha!r}")
    if claimed_source_sha is None:
        return actual_source_sha
    if not SOURCE_SHA_RE.fullmatch(claimed_source_sha):
        raise ValueError(f"Claimed source SHA is invalid: {claimed_source_sha!r}")
    if claimed_source_sha != actual_source_sha:
        raise RuntimeError(
            "Claimed source SHA does not match the checked-out repository: "
            f"claimed={claimed_source_sha} actual={actual_source_sha}"
        )
    return actual_source_sha


class Device:
    def __init__(self, serial: str, output: Path) -> None:
        self.serial = serial
        self.output = output
        self.screenshots: list[dict] = []
        self.profiles: list[dict] = []
        self.accessibility_semantics: list[dict] = []
        self._size_before_profile: str | None = None
        self._font_scale_before_profile: str | None = None

    def adb(self, *arguments: str, binary: bool = False, timeout: float = 30):
        return subprocess.check_output(
            ["adb", "-s", self.serial, *arguments],
            timeout=timeout,
            text=not binary,
        )

    def nodes(self):
        return ET.fromstring(self.hierarchy_xml()).iter("node")

    def hierarchy_xml(self) -> str:
        # Hosted API-35 emulators can occasionally report a successful dump before
        # the hierarchy file becomes available. Retry only that exact missing-file
        # condition; command failures and malformed XML still fail immediately.
        last_error: subprocess.CalledProcessError | None = None
        diagnostic = "no uiautomator diagnostic"
        for attempt in range(1, UI_DUMP_ATTEMPTS + 1):
            self.adb("shell", "rm", "-f", UI_DUMP_PATH)
            dump_output = self.adb("shell", "uiautomator", "dump", UI_DUMP_PATH)
            try:
                hierarchy = self.adb("shell", "cat", UI_DUMP_PATH)
            except subprocess.CalledProcessError as error:
                last_error = error
                diagnostic = dump_output.strip() or "no uiautomator diagnostic"
                if attempt < UI_DUMP_ATTEMPTS:
                    time.sleep(UI_DUMP_RETRY_DELAY_SECONDS)
                    continue
                break
            ET.fromstring(hierarchy)
            return hierarchy
        raise AssertionError(
            f"UIAutomator did not create {UI_DUMP_PATH}: {diagnostic}"
        ) from last_error

    def find(self, label: str):
        return next(
            (
                node
                for node in self.nodes()
                if label in (node.get("text"), node.get("content-desc"))
            ),
            None,
        )

    def find_tag(self, tag: str):
        return next(
            (
                node
                for node in self.nodes()
                if node.get("resource-id") == tag
            ),
            None,
        )

    def await_tag(self, tag: str, timeout: float = 20.0):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if self.dismiss_pixel_launcher_anr():
                continue
            node = self.find_tag(tag)
            if node is not None:
                return node
            time.sleep(0.2)
        raise AssertionError(f"Semantic target did not appear: {tag}")

    def await_navigation(self, menu: str, route: str, drawer_open: bool) -> None:
        expected_screen = f"zara.screen.{route}"
        expected_menu = f"zara.menu.active.{menu}"
        deadline = time.monotonic() + 20.0
        while time.monotonic() < deadline:
            screen = self.find_tag(expected_screen)
            active_menu = self.find_tag(expected_menu)
            drawer = self.find_tag("zara.navigation.drawer-state")
            drawer_content = drawer.get("content-desc", "") if drawer is not None else ""
            if drawer_open:
                drawer_matches = drawer is not None and drawer_content == "Navigation drawer open"
            else:
                drawer_matches = (
                    drawer is None and self.find("Close navigation menu") is None
                ) or drawer_content == "Navigation drawer closed"
            if screen is not None and active_menu is not None and drawer_matches:
                return
            if self.dismiss_pixel_launcher_anr():
                continue
            time.sleep(0.2)
        raise AssertionError(
            "Navigation state mismatch: expected "
            f"menu={menu}, destination={route}, drawer={'open' if drawer_open else 'closed'}"
        )

    def await_drawer_state(self, opened: bool, timeout: float = 20.0) -> None:
        state = "open" if opened else "closed"
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            node = self.find_tag("zara.navigation.drawer-state")
            description = node.get("content-desc", "") if node is not None else ""
            if opened and description == "Navigation drawer open":
                return
            if not opened and (
                description == "Navigation drawer closed"
                or (node is None and self.find("Close navigation menu") is None)
            ):
                return
            if self.dismiss_pixel_launcher_anr():
                continue
            time.sleep(0.2)
        raise AssertionError(f"Navigation drawer did not reach {state} state")

    def tap_tag(self, tag: str) -> None:
        node = self.await_tag(tag)
        left, top, right, bottom = self.bounds(node)
        if right <= left or bottom <= top:
            raise AssertionError(f"Semantic target has empty bounds: {tag}")
        self.adb("shell", "input", "tap", str((left + right) // 2), str((top + bottom) // 2))

    def find_contains(self, fragment: str):
        return next(
            (
                node
                for node in self.nodes()
                if any(
                    fragment in (node.get(attribute) or "")
                    for attribute in ("text", "content-desc")
                )
            ),
            None,
        )

    def size(self) -> tuple[int, int]:
        value = self.adb("shell", "wm", "size")
        return tuple(map(int, re.findall(r"(\d+)x(\d+)", value)[-1]))

    def density(self) -> int:
        value = self.adb("shell", "wm", "density")
        return int(re.findall(r"(\d+)", value)[-1])

    @staticmethod
    def bounds(node) -> tuple[int, int, int, int]:
        values = [int(value) for value in re.findall(r"\d+", node.attrib["bounds"])]
        if len(values) != 4:
            raise AssertionError(f"Malformed bounds: {node.attrib.get('bounds')}")
        return tuple(values)

    def reveal(self, label: str) -> None:
        self._reveal(lambda: self.find(label), label)

    def reveal_contains(self, fragment: str) -> None:
        self._reveal(lambda: self.find_contains(fragment), fragment)

    def _reveal(self, find, label: str) -> None:
        width, height = self.size()
        for direction in (1, -1):
            for _ in range(6):
                if find() is not None:
                    return
                start, end = (height * 3 // 4, height // 3)
                if direction < 0:
                    start, end = end, start
                self.adb(
                    "shell",
                    "input",
                    "swipe",
                    str(width // 3),
                    str(start),
                    str(width // 3),
                    str(end),
                    "250",
                )
        raise AssertionError(f"Control is not reachable after scrolling: {label}")

    def reveal_horizontal(self, label: str) -> None:
        width, height = self.size()
        for direction in (1, -1):
            for _ in range(8):
                if self.find(label) is not None:
                    return
                start, end = (width * 4 // 5, width // 5)
                if direction < 0:
                    start, end = end, start
                self.adb(
                    "shell",
                    "input",
                    "swipe",
                    str(start),
                    str(max(120, height // 8)),
                    str(end),
                    str(max(120, height // 8)),
                    "220",
                )
        raise AssertionError(f"Tab is not reachable after horizontal scrolling: {label}")

    def tap(self, label: str) -> None:
        self.reveal(label)
        self._tap_found(label)

    def tap_tab(self, label: str) -> None:
        route_ids = {
            "Chat": "chat",
            "Voice": "voice",
            "Logic": "logic",
            "Health": "health",
            "Projects": "projects",
            "Scheduled": "scheduled",
            "Settings": "settings",
            "Runtime & local AI": "runtime",
            "Connection": "connection",
            "Permissions": "permissions",
            "Appearance": "appearance",
            "Plugins": "plugins",
            "Updates": "updates",
            "Diagnostics": "diagnostics",
            "About": "about",
        }
        route_id = route_ids.get(label)
        if route_id is not None and self.find_tag(f"zara.route.{route_id}") is not None:
            self.tap_tag(f"zara.route.{route_id}")
            return
        self.reveal_horizontal(label)
        self._tap_found(label)

    def _tap_found(self, label: str) -> None:
        node = self.find(label)
        if node is None:
            raise AssertionError(f"Control is not reachable: {label}")
        left, top, right, bottom = self.bounds(node)
        if right <= left or bottom <= top:
            raise AssertionError(f"Control has empty bounds: {label}")
        self.adb(
            "shell",
            "input",
            "tap",
            str((left + right) // 2),
            str((top + bottom) // 2),
        )

    def type_text(self, text: str) -> None:
        if not re.fullmatch(r"[A-Za-z0-9_]+", text):
            raise AssertionError("Acceptance text must be adb-input-safe")
        self.adb("shell", "input", "text", text)
        time.sleep(0.4)

    def dismiss_pixel_launcher_anr(self) -> bool:
        # The hosted Pixel emulator can surface a launcher ANR over an otherwise
        # healthy Zara activity. Prefer closing only that OS-owned launcher process
        # so the same hung launcher cannot immediately re-present the dialog. Keep
        # Wait only as a compatibility fallback for platform variants that do not
        # expose Close app. Never hide a Zara crash/ANR or weaken app assertions.
        if self.find_contains("Pixel Launcher isn't responding") is None:
            return False
        action = self.find("Close app")
        if action is None:
            action = self.find("Wait")
        if action is None:
            raise AssertionError("Pixel Launcher ANR did not expose a dismissal action")
        left, top, right, bottom = self.bounds(action)
        self.adb(
            "shell",
            "input",
            "tap",
            str((left + right) // 2),
            str((top + bottom) // 2),
        )
        time.sleep(0.2)
        return True

    def dismiss_release_notes(self, timeout: float = 2.0) -> bool:
        # A fresh install legitimately opens the versioned changelog before Chat.
        # Prefer Zara's exact release-notes title. Hosted Compose can occasionally
        # render that title visually while UIAutomator exposes only the action and
        # changelog-section semantics. Accept that exact fallback pair; unrelated
        # Continue buttons still do not satisfy the release-notes contract.
        release_notes = self.find_contains("What's new in Zara ")
        if release_notes is None:
            release_notes = self.find_contains("What's new in Zara")
        continue_button = None
        if release_notes is None:
            continue_button = self.find("Continue")
            changelog_marker = self.find("Added")
            if changelog_marker is None:
                changelog_marker = self.find("Fixed")
            if continue_button is None or changelog_marker is None:
                return False
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if continue_button is None:
                continue_button = self.find("Continue")
            if continue_button is not None:
                left, top, right, bottom = self.bounds(continue_button)
                self.adb(
                    "shell",
                    "input",
                    "tap",
                    str((left + right) // 2),
                    str((top + bottom) // 2),
                )
                time.sleep(0.2)
                return True
            if self.dismiss_pixel_launcher_anr():
                continue_button = None
                continue
            time.sleep(0.1)
        raise AssertionError("Zara release notes did not expose Continue")

    def await_label(self, label: str, timeout: float = 20.0) -> None:
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            # UIAutomator includes nodes from the activity behind a system ANR
            # dialog. Never accept those background labels as proof that Zara is
            # interactive; clear only the known Pixel Launcher dialog first.
            if self.dismiss_pixel_launcher_anr():
                continue
            if self.find(label) is not None:
                return
            if self.dismiss_release_notes():
                continue
            time.sleep(0.2)
        raise AssertionError(f"Screen did not show {label}")

    def await_absent(self, label: str, timeout: float = 20.0) -> None:
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if self.dismiss_pixel_launcher_anr():
                continue
            if self.find(label) is None:
                return
            time.sleep(0.2)
        raise AssertionError(f"Control remained visible after navigation: {label}")

    def await_contains(self, fragment: str, timeout: float = 20.0) -> None:
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if self.dismiss_pixel_launcher_anr():
                continue
            if self.find_contains(fragment) is not None:
                return
            time.sleep(0.2)
        raise AssertionError(f"Screen did not retain text containing {fragment}")

    def assert_accessible_targets(self, labels: tuple[str, ...]) -> None:
        for label in labels:
            node = self.find(label)
            if node is None:
                raise AssertionError(f"Accessibility target is missing: {label}")
            left, top, right, bottom = self.bounds(node)
            if right <= left or bottom <= top:
                raise AssertionError(f"Accessibility target has empty bounds: {label}")
            self.accessibility_semantics.append(
                {
                    "label": label,
                    "resource_id": node.get("resource-id"),
                    "class": node.get("class"),
                    "bounds": node.get("bounds"),
                    "clickable": node.get("clickable"),
                    "enabled": node.get("enabled"),
                    "content_description": node.get("content-desc"),
                }
            )

    def await_send_ready(self, timeout: float = 30.0) -> None:
        # A turn keeps the composer in its stop state; submitting while busy
        # cancels (or steers) instead of starting the typed query. Contract
        # fakes have no dump to inspect, so they return immediately.
        nodes = self.nodes()
        if not nodes:
            return
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            for node in nodes:
                if node.get("content-desc") == "Send message":
                    return
            time.sleep(0.5)
            nodes = self.nodes()
        raise AssertionError("Composer did not return to the send-ready state")

    def capture(self, name: str) -> None:
        path = self.output / f"{name}.png"
        if path.exists() or any(
            screenshot.get("state") == name for screenshot in self.screenshots
        ):
            raise AssertionError(f"duplicate screenshot evidence state: {name}")
        data = self.adb("exec-out", "screencap", "-p", binary=True)
        if not data.startswith(b"\x89PNG\r\n\x1a\n"):
            raise AssertionError("Device did not produce a PNG screenshot")
        path.write_bytes(data)
        evidence = {
            "scenario_id": name,
            "outcome": "captured",
            "screenshot": {"file": path.name, "sha256": hashlib.sha256(data).hexdigest()},
        }
        try:
            hierarchy = self.hierarchy_xml().encode("utf-8")
            hierarchy_path = self.output / f"{name}.hierarchy.xml"
            hierarchy_path.write_bytes(hierarchy)
            evidence["ui_hierarchy"] = {
                "file": hierarchy_path.name,
                "sha256": hashlib.sha256(hierarchy).hexdigest(),
            }
        except Exception as error:
            evidence["ui_hierarchy_error"] = str(error)
        try:
            try:
                pid = self.adb("shell", "pidof", "ai.zara.app").strip().split()
            except subprocess.CalledProcessError as error:
                pid = []
                evidence["app_pid_lookup_error"] = str(error)
            command = ["shell", "logcat", "-d", "-t", "1000", "-v", "threadtime"]
            if pid:
                command.extend(("--pid", pid[0]))
                evidence["log_scope"] = "zara_process"
            else:
                evidence["log_scope"] = "device_logcat_no_pid"
            logs = self.adb(*command)
            log_path = self.output / f"{name}.logcat.txt"
            log_path.write_text(logs, encoding="utf-8")
            evidence["logs"] = {
                "file": log_path.name,
                "sha256": hashlib.sha256(logs.encode("utf-8")).hexdigest(),
            }
        except Exception as error:
            evidence["log_capture_error"] = str(error)
        self.screenshots.append({"state": name, **evidence})

    def launch_surface(self, component: str, label: str) -> None:
        self.adb(
            "shell",
            "am",
            "start",
            "-W",
            "-a",
            "android.intent.action.MAIN",
            "-c",
            "android.intent.category.LAUNCHER",
            "-f",
            "0x10200000",
            "-n",
            component,
        )
        self.dismiss_pixel_launcher_anr()
        self.dismiss_release_notes()
        self.await_label(label)

    def assert_launcher_task_isolation(self) -> None:
        sequence = (
            ("ai.zara.app/.automation.AutomationActivity", "Prolog Automation", "launcher-automation"),
            ("ai.zara.app/.watch.WatchSetupActivity", "ZARA WATCH SETUP", "launcher-watch-setup"),
            ("ai.zara.app/.automation.AutomationActivity", "Prolog Automation", None),
            ("ai.zara.app/.MainActivity", "Chat", "launcher-main-return"),
        )
        for component, label, screenshot in sequence:
            self.launch_surface(component, label)
            if screenshot is not None:
                self.capture(screenshot)

    def start(self) -> None:
        self.adb("shell", "am", "force-stop", "ai.zara.app")
        self.launch_surface("ai.zara.app/.MainActivity", "Chat")

    def press_back(self) -> None:
        self.adb("shell", "input", "keyevent", "4")
        time.sleep(0.5)

    def recreate(self) -> None:
        # HOME + am kill keeps the Android task/saved-state path while killing the app
        # process. This is stronger than a same-process Compose recreation and remains
        # distinct from a force-stop/new-task smoke.
        self.adb("shell", "input", "keyevent", "3")
        time.sleep(0.5)
        self.adb("shell", "am", "kill", "ai.zara.app")
        time.sleep(0.8)
        self.adb(
            "shell",
            "am",
            "start",
            "-W",
            "-a",
            "android.intent.action.MAIN",
            "-c",
            "android.intent.category.LAUNCHER",
            "-f",
            "0x10200000",
            "-n",
            "ai.zara.app/.MainActivity",
        )
        time.sleep(0.8)

    def set_display_profile(
        self,
        name: str,
        *,
        target_width_dp: int,
        font_scale: float,
    ) -> None:
        if self._size_before_profile is not None:
            raise AssertionError("Display profile already overridden")
        self._size_before_profile = self.adb("shell", "wm", "size")
        self._font_scale_before_profile = self.adb(
            "shell", "settings", "get", "system", "font_scale"
        ).strip()
        width, height = self.size()
        density = self.density()
        target_width = max(1, round(target_width_dp * density / 160))
        target_height = max(target_width, round(height * target_width / width))
        font_scale_text = f"{font_scale:.2f}"
        self.adb("shell", "wm", "size", f"{target_width}x{target_height}")
        self.adb(
            "shell", "settings", "put", "system", "font_scale", font_scale_text
        )
        self.profiles.append(
            {
                "name": name,
                "size_px": f"{target_width}x{target_height}",
                "target_width_dp": target_width_dp,
                "font_scale": font_scale_text,
            }
        )
        time.sleep(1.2)

    def restore_profile(self) -> None:
        if self._size_before_profile is None:
            return
        original = self._size_before_profile
        override = re.search(r"Override size:\s*(\d+x\d+)", original)
        if override:
            self.adb("shell", "wm", "size", override.group(1))
        else:
            self.adb("shell", "wm", "size", "reset")
        original_font = self._font_scale_before_profile
        if original_font and original_font != "null":
            self.adb(
                "shell", "settings", "put", "system", "font_scale", original_font
            )
        else:
            self.adb("shell", "settings", "put", "system", "font_scale", "1.0")
        self._size_before_profile = None
        self._font_scale_before_profile = None
        time.sleep(1.0)


def open_menu(device: Device, menu: str) -> None:
    page_content = {
        "Chat": ("chat", "Ask anything…"),
        "Workspace": ("logic", "Logic"),
        "Settings": ("settings", "Runtime & local AI"),
    }
    if menu not in page_content:
        raise ValueError(f"Unsupported navigation destination: {menu}")

    device.tap_tag("zara.navigation.open-menu")
    device.await_drawer_state(True)
    for expected in ("chat", "workspace", "settings"):
        device.await_tag(f"zara.menu.{expected}")
    device.tap_tag(f"zara.menu.{menu.lower()}")
    device.await_absent("Close navigation menu")
    route, label = page_content[menu]
    device.await_tag(f"zara.menu.active.{menu.lower()}")
    if device.find_tag(f"zara.screen.{route}") is None:
        if menu == "Settings":
            device.press_back()
        else:
            device.tap_tag(f"zara.route.{route}")
    device.await_navigation(menu.lower(), route, drawer_open=False)
    if menu == "Settings":
        device.reveal(label)
    device.await_label(label)


def exercise_three_menu_ui(device: Device) -> None:
    device.start()
    device.assert_launcher_task_isolation()
    device.capture("empty-shell")
    device.assert_accessible_targets(("Open navigation menu", "Chat", "Voice"))

    device.tap_tag("zara.navigation.open-menu")
    device.await_drawer_state(True)
    for menu in ("Chat", "Workspace", "Settings"):
        device.await_tag(f"zara.menu.{menu.lower()}")
    device.assert_accessible_targets(("Chat", "Workspace", "Settings"))
    device.capture("drawer-open")
    device.tap("Workspace")
    device.await_label("Logic")
    device.capture("workspace-logic")
    for tab in ("Projects", "Scheduled"):
        device.tap_tab(tab)
        time.sleep(0.4)
        device.capture(f"workspace-{tab.lower()}")

    open_menu(device, "Settings")
    device.await_label("Runtime & local AI")
    device.capture("settings-overview")
    for label, capture_name in (
        ("Runtime & local AI", "runtime"),
        ("Connection", "connection"),
        ("Permissions", "permissions"),
        ("Appearance", "appearance"),
        ("Plugins", "plugins"),
        ("Updates", "updates"),
        ("Diagnostics", "diagnostics"),
        ("About", "about"),
    ):
        device.tap(label)
        time.sleep(0.4)
        device.capture(f"settings-{capture_name}")
        if label == "Updates":
            device.tap("Versioned release")
            device.await_label("✓ Versioned release")
            device.recreate()
            device.await_label("✓ Versioned release")
            device.capture("updates-versioned-channel-restored")
            device.tap("Master (fastest green)")
            device.await_label("✓ Master (fastest green)")
            device.capture("updates-master-channel")
        device.press_back()
        device.reveal("Runtime & local AI")
        device.await_label("Runtime & local AI")

    device.tap("Appearance")
    device.tap("Outrun")
    time.sleep(0.4)
    device.capture("theme-outrun")
    device.tap("Light")
    time.sleep(0.4)
    device.capture("theme-light")
    device.tap("Outrun")
    device.press_back()
    device.reveal("Runtime & local AI")
    device.await_label("Runtime & local AI")

    open_menu(device, "Chat")
    device.set_display_profile(
        "wide-navigation-rail", target_width_dp=700, font_scale=1.0
    )
    device.await_label("Workspace")
    device.assert_accessible_targets(("Chat", "Workspace", "Settings"))
    device.capture("wide-navigation-rail")
    device.restore_profile()
    device.await_navigation("chat", "chat", drawer_open=False)

    device.set_display_profile(
        "narrow-large-font", target_width_dp=320, font_scale=1.30
    )
    device.await_navigation("chat", "chat", drawer_open=False)
    device.capture("narrow-large-font")
    device.restore_profile()
    device.await_navigation("chat", "chat", drawer_open=False)

    # Keep a draft only; never submit it. The local chat path must become usable for
    # this lifecycle acceptance or the screenshot gate fails honestly.
    device.await_label("Ask anything…", timeout=30.0)
    device.tap("Ask anything…")
    device.type_text("ui_draft_939")
    device.capture("ime-composer")
    device.press_back()
    device.recreate()
    device.await_contains("ui_draft_939")
    device.capture("recreated-chat-draft")

    open_menu(device, "Settings")
    device.tap_tag("zara.route.connection")
    device.await_label("tcp://host:port")
    device.tap("tcp://host:port")
    device.type_text("ui_connection_draft")
    device.press_back()
    device.recreate()
    device.await_contains("ui_connection_draft")
    device.capture("recreated-connection-draft")

    device.press_back()
    device.await_tag("zara.route.runtime")
    device.tap_tag("zara.route.runtime")
    device.await_navigation("settings", "runtime", drawer_open=False)
    return_from_runtime_to_chat(device)
    device.capture("back-to-chat")


def return_from_runtime_to_chat(device: Device) -> None:
    device.press_back()
    device.await_navigation("settings", "settings", drawer_open=False)
    device.press_back()
    device.await_navigation("chat", "chat", drawer_open=False)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--serial", default=os.environ.get("ANDROID_SERIAL"))
    parser.add_argument(
        "--output", type=Path, default=Path("android/app/build/reports/device")
    )
    parser.add_argument("--source-sha")
    args = parser.parse_args()
    if not args.serial:
        parser.error("Select a test emulator explicitly with --serial or ANDROID_SERIAL")
    source_sha = verified_source_sha(args.source_sha)
    args.output.mkdir(parents=True, exist_ok=True)
    device = Device(args.serial, args.output)
    result = {
        "source_sha": source_sha,
        "serial": args.serial,
        "passed": False,
        "screenshots": device.screenshots,
        "profiles": device.profiles,
        "accessibility_semantics": device.accessibility_semantics,
        # UIAutomator semantics are useful accessibility evidence, but they are not
        # proof of real TalkBack spoken traversal. Keep that hardware/service claim false.
        "talkback_spoken_traversal": False,
    }
    try:
        result["device"] = {
            "api": device.adb("shell", "getprop", "ro.build.version.sdk").strip(),
            "size": device.adb("shell", "wm", "size").strip(),
            "density": device.adb("shell", "wm", "density").strip(),
            "font_scale": device.adb(
                "shell", "settings", "get", "system", "font_scale"
            ).strip(),
        }
        package_info = device.adb("shell", "dumpsys", "package", "ai.zara.app")
        result["build_identity"] = {
            "source_sha": source_sha,
            "package": "ai.zara.app",
            "version_code": re.search(r"versionCode=([^ ]+)", package_info).group(1)
            if re.search(r"versionCode=([^ ]+)", package_info) else None,
            "version_name": re.search(r"versionName=([^ ]+)", package_info).group(1)
            if re.search(r"versionName=([^ ]+)", package_info) else None,
        }
        exercise_three_menu_ui(device)
        result["passed"] = True
    except BaseException as error:
        result["failure"] = str(error)
        try:
            device.capture("failure")
        except Exception as capture_error:
            result["capture_failure"] = str(capture_error)
        raise
    finally:
        try:
            device.restore_profile()
        except Exception as restore_error:
            result["profile_restore_failure"] = str(restore_error)
        result["acceptance_outcome"] = "passed" if result["passed"] else "failed"
        result["scenario_results"] = [
            {
                "scenario_id": item["scenario_id"],
                "outcome": item["outcome"],
                "evidence": {
                    key: item[key]
                    for key in ("screenshot", "ui_hierarchy", "logs")
                    if key in item
                },
                "capture_errors": {
                    key: item[key]
                    for key in ("ui_hierarchy_error", "log_capture_error")
                    if key in item
                },
            }
            for item in device.screenshots
        ]
        (args.output / "manifest.json").write_text(json.dumps(result, indent=2) + "\n")


if __name__ == "__main__":
    main()
