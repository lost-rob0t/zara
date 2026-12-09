"""CI gate: the android gate must fit the runner's measured 2 GiB cgroup.

The runner ceilings dumped by run 479 measured the job container at
``memory.max: 2147483648`` (hard 2 GiB) with ``memory.peak`` right at
the wall. The failure reports for runs 435-572 share one kill
signature — the gradle daemon dies at ``:org-core:compileDebugKotlin``
with the peak at the wall — in every daemon-heap era (1536m, 2g, 1g),
and run 572's full job log shows the exported ``-Xmx1g`` reaching the
daemon. A local MemoryMax=2G cgroup repro attributed the real
composition: the ``-Dkotlin.compiler.execution.strategy=in-process``
flag in GRADLE_OPTS never reaches the Kotlin Gradle plugin (it reads
gradle.properties, not client system properties), so an unbounded
Kotlin compile daemon (``kotlin.daemon.jvmargs=-Xmx1536m``) spawned
beside the gradle daemon and crossed the cgroup at the first Kotlin
compile. The gate must therefore:

- compile Kotlin in-process via gradle.properties so no second JVM
  ever exists;
- split phase A into a compile-only invocation and an assemble-only
  invocation so compile residency and assemble residency never
  overlap (a full local repro of the split peaks at ~1.6 GiB);
- run every daemon on SerialGC (near-zero native GC overhead versus
  G1's remembered sets) with ONE worker, sized per phase against the
  budget;
- never hold compilation, both server fixtures, and test JVMs in the
  container at the same time:

  - Phase A0: compile every module's Kotlin, fixtures not started,
    1g daemon.
  - Phase A1: assemble every APK from up-to-date compile outputs,
    fixtures still not started, 1g daemon.
  - Phase B1: run every module's unit tests fixture-free (the interop
    tests self-skip via assumeTrue), daemon at 768m.
  - Phase B2/B3: run each interop class against its single live
    fixture (stock, then recovery), daemon at 512m.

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


def test_android_gate_runs_five_budget_sized_gradle_phases() -> None:
    phases = _phases(GATE.read_text(encoding="utf-8"))
    assert len(phases) == 5, f"expected five gradle phases, found {len(phases)}"

    compile_only, assemble, tests, stock, recovery = phases

    # Phase A0: compile only, no fixtures, 1g SerialGC daemon, one
    # worker; Kotlin compiles in-process via gradle.properties so no
    # Kotlin compile daemon JVM exists.
    assert ":app:compileDebugKotlin" in compile_only["body"]
    assert ":org-core:compileDebugKotlin" in compile_only["body"]
    assert "assembleDebug" not in compile_only["body"]
    assert "testDebugUnitTest" not in compile_only["body"]
    assert "-Dorg.gradle.jvmargs='-Xmx1g -XX:+UseSerialGC'" in compile_only["opts"]
    assert "-Dorg.gradle.workers.max=1" in compile_only["opts"]

    # Phase A1: assembly only, from up-to-date compile outputs, no
    # fixtures, 1g SerialGC daemon, one worker.
    assert ":app:assembleDebug" in assemble["body"]
    assert ":llm-serve:assembleAdversary" in assemble["body"]
    assert "compileDebugKotlin" not in assemble["body"]
    assert "testDebugUnitTest" not in assemble["body"]
    assert "-Dorg.gradle.jvmargs='-Xmx1g -XX:+UseSerialGC'" in assemble["opts"]
    assert "-Dorg.gradle.workers.max=1" in assemble["opts"]

    # Phase B1: every module's unit tests fixture-free, 768m SerialGC
    # daemon, one worker (a single test JVM at a time).
    assert ":app:testDebugUnitTest" in tests["body"]
    assert ":org-home:testDebugUnitTest" in tests["body"]
    assert "--tests" not in tests["body"]
    assert "-Dorg.gradle.jvmargs='-Xmx768m -XX:+UseSerialGC'" in tests["opts"]
    assert "-Dorg.gradle.workers.max=1" in tests["opts"]

    # Phase B2/B3: each interop class against its own fixture, 512m
    # SerialGC daemon, one worker.
    assert (
        ':app:testDebugUnitTest --tests "ai.zara.app.runtime.StockZaraServerInteropTest"'
        in stock["body"]
    )
    assert "-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC'" in stock["opts"]
    assert "-Dorg.gradle.workers.max=1" in stock["opts"]
    assert (
        ':app:testDebugUnitTest --tests "ai.zara.app.runtime.RemoteRecoveryInteropTest"'
        in recovery["body"]
    )
    assert "-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC'" in recovery["opts"]
    assert "-Dorg.gradle.workers.max=1" in recovery["opts"]


def test_kotlin_compiles_in_process_via_gradle_properties_not_gr_opts() -> None:
    # The `-Dkotlin.compiler.execution.strategy=in-process` flag in
    # GRADLE_OPTS never reaches the Kotlin Gradle plugin: its
    # PropertiesProvider resolves the strategy from gradle.properties,
    # and a client-JVM system property is invisible to it. Every run
    # from 435 through 572 therefore spawned an unbounded Kotlin
    # compile daemon (gradle.properties kotlin.daemon.jvmargs
    # -Xmx1536m) beside the gradle daemon, and the cgroup killed the
    # build at the first Kotlin compile. The strategy must live in
    # android/gradle.properties, the dead daemon sizing must be gone,
    # and GRADLE_OPTS must not carry the ineffective flag.
    properties = (REPO_ROOT / "android" / "gradle.properties").read_text(
        encoding="utf-8"
    )
    assert "kotlin.compiler.execution.strategy=in-process" in properties
    assert not re.search(r"^kotlin\.daemon\.jvmargs", properties, re.M)

    script = GATE.read_text(encoding="utf-8")
    assert not re.search(r'^export GRADLE_OPTS="[^"]*kotlin', script, re.M)


def test_android_gate_sizes_daemon_native_footprint_for_the_two_gib_cgroup() -> None:
    # Run 572 (e569929d, 2026-12-09) proved the exported per-phase daemon
    # heap reaches gradle — its full job log shows
    # ``daemonOpts=-Xmx1g,...`` — yet the cgroup still killed the daemon
    # seconds into phase A's ``:org-core:compileDebugKotlin`` ‖
    # ``:app:checkDebugDuplicateClasses`` (memory.peak 2151993344 vs
    # memory.max 2147483648; runs 509/511 died the same way with the
    # gradle.properties -Xmx2g fallback). The binding constraint is the
    # aggregate anonymous footprint inside the 2 GiB cgroup, not the
    # heap number: G1's remembered sets and region metadata plus two
    # concurrently executing build tasks push the daemon over the wall
    # during Kotlin compilation. Every phase therefore runs its daemon
    # on SerialGC, and no phase ever runs two build tasks
    # concurrently. The launcher honors quoting inside GRADLE_OPTS
    # (xargs -n1 + eval in the pinned gradlew), so a multi-flag daemon
    # jvmargs value must travel single-quoted.
    phases = _phases(GATE.read_text(encoding="utf-8"))
    assert len(phases) == 5
    for phase in phases:
        daemon_args = re.search(
            r"-Dorg.gradle.jvmargs='(?P<args>[^']+)'", phase["opts"]
        )
        assert daemon_args, f"daemon jvmargs must be single-quoted: {phase['opts']}"
        heap = re.search(r"-Xmx(?P<size>\d+)(?P<unit>[mg])", daemon_args.group("args"))
        assert heap, phase["opts"]
        heap_mb = int(heap.group("size")) * (1024 if heap.group("unit") == "g" else 1)
        assert heap_mb <= 1024
        assert "-XX:+UseSerialGC" in daemon_args.group("args")
        assert "-Dorg.gradle.workers.max=1" in phase["opts"]
        assert "-Dorg.gradle.workers.max=2" not in phase["opts"]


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
    compile_at, assemble_at, tests_at, stock_at, recovery_at = positions

    stock_start = script.index("stock_zara_server_fixture.py")
    recovery_start = script.index("remote_recovery_fixture.py")
    # The explicit teardown after phase B2 (not cleanup_interop's own
    # STOP, which sits inside the fixture block definition).
    stock_teardown = script.index("printf 'STOP\\n' >&9", script.index("export ZARA_STOCK_FIXTURE"))

    # No fixture exists before or during phases A0/A1/B1.
    assert compile_at < assemble_at < tests_at < stock_start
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
    stock_phase = phases[3]
    recovery_phase = phases[4]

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
    assert len(phases) == 5
    # Every assignment is exported (the _PHASE regex only matches
    # exported ones; this also forbids any bare re-assignment).
    assert script.count('GRADLE_OPTS="') == len(phases)
    assert 'export GRADLE_OPTS="' in script
