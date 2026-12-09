"""CI gate: the android gate must fit the runner's measured 2 GiB cgroup.

The runner ceilings dumped by run 479 measured the job container at
``memory.max: 2147483648`` (hard 2 GiB) with ``memory.peak`` right at
the wall — the phase-A assembly alone, with NO fixtures resident,
OOM-killed the 1536m gradle daemon (`:org-core:compileDebugKotlin`,
runs 444/454/461/474/479 share the kill signature). The gate must
therefore be sized to the measured budget and must never hold
compilation, both server fixtures, and test JVMs in the container at
the same time:

- Phase A: assemble every APK with the fixtures not started, daemon at
  1g, two workers.
- Phase B1: run every module's unit tests fixture-free (the interop
  tests self-skip via assumeTrue), daemon at 768m, ONE worker.
- Phase B2/B3: run each interop class against its single live fixture
  (stock, then recovery), daemon at 512m, ONE worker.

The workflow must not re-impose a global heap on top of the per-phase
sizing, and its failure report must keep carrying measured ceilings.
"""

from __future__ import annotations

import re
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
GATE = REPO_ROOT / "scripts" / "test-android.sh"
WORKFLOW = REPO_ROOT / ".github" / "workflows" / "android-latest.yml"

_PHASE = re.compile(
    r'export GRADLE_OPTS="(?P<opts>[^"]+)"\nif ! gradle --no-daemon \\\n(?P<body>.*?)\nfi\n',
    re.S,
)


def _phases(script: str) -> list[dict[str, str]]:
    return [
        {"opts": match.group("opts"), "body": match.group("body")}
        for match in _PHASE.finditer(script)
    ]


def test_android_gate_runs_four_budget_sized_gradle_phases() -> None:
    phases = _phases(GATE.read_text(encoding="utf-8"))
    assert len(phases) == 4, f"expected four gradle phases, found {len(phases)}"

    assemble, tests, stock, recovery = phases

    # Phase A: assembly only, no fixtures, 1g daemon, two workers.
    assert ":app:assembleDebug" in assemble["body"]
    assert ":llm-serve:assembleAdversary" in assemble["body"]
    assert "testDebugUnitTest" not in assemble["body"]
    assert "-Dorg.gradle.jvmargs=-Xmx1g" in assemble["opts"]
    assert "-Dorg.gradle.workers.max=2" in assemble["opts"]

    # Phase B1: every module's unit tests fixture-free, 768m daemon,
    # one worker (a single test JVM at a time).
    assert ":app:testDebugUnitTest" in tests["body"]
    assert ":org-home:testDebugUnitTest" in tests["body"]
    assert "--tests" not in tests["body"]
    assert "-Dorg.gradle.jvmargs=-Xmx768m" in tests["opts"]
    assert "-Dorg.gradle.workers.max=1" in tests["opts"]

    # Phase B2/B3: each interop class against its own fixture, 512m
    # daemon, one worker.
    assert (
        ':app:testDebugUnitTest --tests "ai.zara.app.runtime.StockZaraServerInteropTest"'
        in stock["body"]
    )
    assert "-Dorg.gradle.jvmargs=-Xmx512m" in stock["opts"]
    assert "-Dorg.gradle.workers.max=1" in stock["opts"]
    assert (
        ':app:testDebugUnitTest --tests "ai.zara.app.runtime.RemoteRecoveryInteropTest"'
        in recovery["body"]
    )
    assert "-Dorg.gradle.jvmargs=-Xmx512m" in recovery["opts"]
    assert "-Dorg.gradle.workers.max=1" in recovery["opts"]

    for phase in phases:
        assert "-Dkotlin.compiler.execution.strategy=in-process" in phase["opts"]


def test_android_gate_scopes_fixture_lifetime_around_the_interop_phases() -> None:
    script = GATE.read_text(encoding="utf-8")
    marker = "if ! gradle --no-daemon \\"
    positions = []
    search_from = 0
    while True:
        found = script.find(marker, search_from)
        if found == -1:
            break
        positions.append(found)
        search_from = found + len(marker)
    assemble_at, tests_at, stock_at, recovery_at = positions

    stock_start = script.index("stock_zara_server_fixture.py")
    recovery_start = script.index("remote_recovery_fixture.py")
    # The explicit teardown after phase B2 (not cleanup_interop's own
    # STOP, which sits inside the fixture block definition).
    stock_teardown = script.index("printf 'STOP\\n' >&9", script.index("export ZARA_STOCK_FIXTURE"))

    # No fixture exists before or during phases A and B1.
    assert stock_start > tests_at
    assert recovery_start > tests_at
    # The stock fixture is up for phase B2 only, and stopped before the
    # recovery fixture starts for phase B3.
    assert stock_start < stock_at
    assert stock_teardown > stock_at
    assert stock_teardown < recovery_start
    assert recovery_start < recovery_at


def test_android_gate_stops_both_fixtures_before_the_apk_checks() -> None:
    script = GATE.read_text(encoding="utf-8")
    interop_task = ':app:testDebugUnitTest --tests "ai.zara.app.runtime.RemoteRecoveryInteropTest"'
    tail = script[script.index(interop_task):]
    # The stock fixture was already stopped between B2 and B3 (pinned
    # by the lifetime test); phase B3's teardown stops recovery.
    assert 'kill "$recovery_pid"' in tail
    assert 'wait "$recovery_pid"' in tail
    assert "unset ZARA_RECOVERY_FIXTURE" in tail
    assert "check-android-apk-installable.sh" in tail


def test_android_gate_emits_the_live_fixture_log_before_failing_an_interop_phase() -> None:
    phases = _phases(GATE.read_text(encoding="utf-8"))
    stock_phase = phases[2]
    recovery_phase = phases[3]

    assert 'cat "$interop_log" >&2' in stock_phase["body"]
    assert (
        'echo "stock ZaraServer Android/Wear/Code/Termux/Org interop gate failed" >&2'
        in stock_phase["body"]
    )
    assert 'cp "$interop_log" "$diagnostics_dir/stock-zara-server.log"' in stock_phase["body"]
    assert "exit 1" in stock_phase["body"]

    assert 'cat "$recovery_log" >&2' in recovery_phase["body"]
    assert 'echo "remote recovery interop gate failed" >&2' in recovery_phase["body"]
    assert (
        'cp "$recovery_log" "$diagnostics_dir/remote-recovery-fixture.log"'
        in recovery_phase["body"]
    )
    assert "exit 1" in recovery_phase["body"]


def test_android_workflow_carries_no_global_gradle_heap_and_keeps_ceilings() -> None:
    # Gradle sizing is owned per-phase by the gate script against the
    # measured 2 GiB cgroup; the workflow must not re-impose a global
    # heap on it.
    workflow = WORKFLOW.read_text(encoding="utf-8")
    build_job = workflow.split("\n  build-android-latest:", 1)[1].split(
        "\n  publish-android-latest:", 1
    )[0]
    assert "GRADLE_OPTS" not in build_job

    report = workflow.split("name: Report failure summary", 1)[1].split("- name:", 1)[0]
    assert "Runner ceilings:" in report
    assert "memory.max" in report
    assert "pids.max" in report


def test_android_gate_exports_each_phase_gradle_opts_into_the_environment() -> None:
    # Run 511 shipped the per-phase sizing as plain shell assignments,
    # which gradle never sees: the daemon fell back to gradle.properties'
    # -Xmx2g, peaked the 2 GiB cgroup, and was killed. Each phase's
    # GRADLE_OPTS must be exported so the env var actually reaches the
    # gradle client (the mechanism run 444 proved via the workflow env).
    script = GATE.read_text(encoding="utf-8")
    phases = _phases(script)
    assert len(phases) == 4
    # Every assignment is exported (the _PHASE regex only matches
    # exported ones; this also forbids any bare re-assignment).
    assert script.count('GRADLE_OPTS="') == len(phases)
    assert 'export GRADLE_OPTS="' in script
