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
- split phase A into a compile-only invocation and per-fleet assemble
  invocations so no daemon ever both compiles and assembles, and no
  daemon accumulates more than a few APKs of assemble churn;
- run every daemon on SerialGC (near-zero native GC overhead versus
  G1's remembered sets) with ONE worker, sized per phase against the
  budget, with SerialGC heap-shrink ratios on every assemble daemon
  (assemble memory is allocation churn, not live-set: SerialGC grows
  committed heap toward the cap under pressure, and the shrink ratios
  release it between tasks);
- never hold compilation, both server fixtures, and test JVMs in the
  container at the same time:

  - Phase A0: compile every module's Kotlin, fixtures not started,
    1g daemon (the ephemeral CI gradle home recompiles every build
    script inside this first daemon; 768m dies there).
  - Phase A1: assemble the phone app, fixtures not started, 768m
    daemon with shrink ratios (the :app mergeExtDexDebug D8 merge
    OOMs a 512m heap).
  - Phase A2: assemble the code editor and termux bridge APKs, 512m
    daemon with shrink ratios.
  - Phases A3/A4: assemble the org fleet in two halves of four APKs,
    512m daemon with shrink ratios.
  - Phase A5: assemble the two wear APKs, 512m daemon with shrink
    ratios.
  - Phases A6/A7: assemble the llm-serve debug APK, then its
    adversary probe APK, each in its own 512m daemon with shrink
    ratios.
  - Phase B1: run every module's unit tests fixture-free (the interop
    tests self-skip via assumeTrue), daemon at 768m.
  - Phase B2/B3: run each interop class against its single live
    fixture (stock, then recovery), daemon at 512m.

The 2026-12-09 single-invocation A1 (all 15 APKs, 1g daemon) is
measured dead: a local MemoryMax=2G repro of the honest gate flow
peaks at 2147495936 — at the wall — while the same phase measured
1.5G warm at the milestone; runs 635/638 (#383) died from exactly
that gap at ``:llm-serve:packageDebug`` with memory.peak 2153619456
against memory.max 2147483648. Cold-cache CI runs the assemble phase
hot, and per-daemon resident memory scales with the work executed in
that daemon: no heap cap fixes it (768m and 1g caps both die at the
wall), so the fleet is split until every daemon's measured peak sits
well under the ceiling. The workflow must not re-impose a global heap
on top of the per-phase sizing, and its failure report must keep
carrying measured ceilings. The ``org.gradle.jvmargs``
value in gradle.properties is the silent fallback whenever the
GRADLE_OPTS hand-off fails (run 511 fell back to -Xmx2g that way), so
it must stay at or below the largest proven-safe per-phase daemon
sizing.
"""

from __future__ import annotations

import re
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
GATE = REPO_ROOT / "scripts" / "test-android.sh"
WORKFLOW = REPO_ROOT / ".github" / "workflows" / "android-latest.yml"

_PHASE = re.compile(
    r'export GRADLE_OPTS="(?P<opts>[^"]+)"\n(?: {2})?if ! (?:env -u ZARA_FLEET_ID_SUFFIX )?gradle --no-daemon \\\n(?P<body>.*?)\n(?: {2})?fi\n',
    re.S,
)


def _phases(script: str) -> list[dict[str, str]]:
    return [
        {"opts": match.group("opts"), "body": match.group("body")}
        for match in _PHASE.finditer(script)
    ]


def test_android_gate_runs_eleven_budget_sized_gradle_phases() -> None:
    phases = _phases(GATE.read_text(encoding="utf-8"))
    # The canonical debug gate is the first eleven phases; the channel
    # fleets (rage/566) follow, pinned by the dedicated channel test.
    assert len(phases) == 23, f"expected twenty-three gradle phases, found {len(phases)}"
    (
        compile_only,
        app_assemble,
        code_termux_assemble,
        org_fleet_a,
        org_fleet_b,
        wear_assemble,
        llm_serve_debug,
        llm_serve_adversary,
        tests,
        stock,
        recovery,
    ) = phases[:11]

    # Phase A0: compile only, no fixtures, the shipped 1g SerialGC
    # daemon, one worker; Kotlin compiles in-process via
    # gradle.properties so no Kotlin compile daemon JVM exists. A0
    # keeps 1g because on CI the ephemeral gradle home recompiles
    # every Kotlin DSL build script inside this first daemon — that
    # compilation churn pushes a 768m A0 through the 2 GiB wall (a
    # fresh-GRADLE_USER_HOME repro of this gate dies there).
    assert ":app:compileDebugKotlin" in compile_only["body"]
    assert ":org-core:compileDebugKotlin" in compile_only["body"]
    assert "assembleDebug" not in compile_only["body"]
    assert "testDebugUnitTest" not in compile_only["body"]
    assert "-Dorg.gradle.jvmargs='-Xmx1g -XX:+UseSerialGC'" in compile_only["opts"]
    assert "-Dorg.gradle.workers.max=1" in compile_only["opts"]

    def _assemble_phase_pinned(phase: dict[str, str], heap: str) -> None:
        assert "compileDebugKotlin" not in phase["body"]
        assert "testDebugUnitTest" not in phase["body"]
        assert (
            f"-Dorg.gradle.jvmargs='-Xmx{heap} -XX:+UseSerialGC "
            f"-XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30'" in phase["opts"]
        )
        assert "-Dorg.gradle.workers.max=1" in phase["opts"]

    # Phase A1: the phone app alone — its mergeExtDexDebug D8 merge
    # OOMs a 512m heap and packaging the biggest APK beside anything
    # else pushed the daemon back to the wall — 768m with shrink
    # ratios (measured 1547 MiB).
    llm_tasks = set(re.findall(r":[a-z-]+:[A-Za-z]+", app_assemble["body"]))
    assert llm_tasks == {":app:assembleDebug"}
    _assemble_phase_pinned(app_assemble, "768m")

    # Phase A2: the code editor and termux bridge APKs, 512m with
    # shrink ratios (measured 1149 MiB).
    code_termux_tasks = set(
        re.findall(r":[a-z-]+:[A-Za-z]+", code_termux_assemble["body"])
    )
    assert code_termux_tasks == {
        ":code-editor:assembleDebug",
        ":termux-bridge:assembleDebug",
    }
    _assemble_phase_pinned(code_termux_assemble, "512m")

    # Phases A3/A4: the org fleet in two halves of four, 512m with
    # shrink ratios; eight assembling modules in one daemon touch the
    # 2 GiB wall even at a 512m cap (four per daemon measured
    # 1743/1708 MiB).
    assert ":org-app:assembleDebug" in org_fleet_a["body"]
    assert ":org-reminder:assembleDebug" in org_fleet_a["body"]
    assert "org-timer:assembleDebug" not in org_fleet_a["body"]
    assert ":org-timer:assembleDebug" in org_fleet_b["body"]
    assert ":org-home:assembleDebug" in org_fleet_b["body"]
    assert "org-app:assembleDebug" not in org_fleet_b["body"]
    _assemble_phase_pinned(org_fleet_a, "512m")
    _assemble_phase_pinned(org_fleet_b, "512m")

    # Phase A5: the two wear APKs, 512m with shrink ratios (measured
    # 1458 MiB).
    wear_tasks = set(re.findall(r":[a-z-]+:[A-Za-z]+", wear_assemble["body"]))
    assert wear_tasks == {":wear-app:assembleDebug", ":wear-voice:assembleDebug"}
    _assemble_phase_pinned(wear_assemble, "512m")

    # Phases A6/A7: the two llm-serve APKs, each in its own daemon —
    # packaging them beside any fleet churn is what grazed the 2 GiB
    # wall (runs 635/638, #383) — 512m with shrink ratios (measured
    # 1165/912 MiB).
    assert set(re.findall(r":[a-z-]+:[A-Za-z]+", llm_serve_debug["body"])) == {
        ":llm-serve:assembleDebug"
    }
    assert set(re.findall(r":[a-z-]+:[A-Za-z]+", llm_serve_adversary["body"])) == {
        ":llm-serve:assembleAdversary"
    }
    _assemble_phase_pinned(llm_serve_debug, "512m")
    _assemble_phase_pinned(llm_serve_adversary, "512m")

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
    # Eleven canonical debug-gate phases plus the hydra-only channel
    # fleets (rage/566): six release-fleet phases and six suffixed
    # rolling-fleet phases, all sharing the per-fleet daemon doctrine.
    assert len(phases) == 23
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


def test_channel_fleet_phases_are_guarded_and_sized_like_the_debug_gate() -> None:
    """The release and rolling fleets are hydra-only: CI never carries a
    keystore or the fleet suffix, so both phase groups must be guarded and
    their skip notices present. Release phases assemble only assembleRelease
    tasks; rolling phases (the .debug-suffixed debug build type) only
    assembleDebug tasks, in the same per-fleet daemon order as the debug
    gate."""
    script = GATE.read_text(encoding="utf-8")
    phases = _phases(script)
    canonical, channel_phases = phases[:11], phases[11:]
    release = channel_phases[:6]
    rolling = channel_phases[6:]

    release_guard = script.split("ZARA_ANDROID_RELEASE_KEYSTORE", 1)[1]
    assert 'if [[ -n "${ZARA_ANDROID_RELEASE_KEYSTORE:-}" ]]; then' in script
    assert 'ZARA_ANDROID_RELEASE_KEYSTORE is unset' in script
    assert 'if [[ -n "${ZARA_FLEET_ID_SUFFIX:-}" ]]; then' in script
    assert 'ZARA_FLEET_ID_SUFFIX is unset' in script

    expected_release = (
        [":app:assembleRelease"],
        [":code-editor:assembleRelease", ":termux-bridge:assembleRelease"],
        [":org-app:assembleRelease", ":org-editor:assembleRelease",
         ":org-todo:assembleRelease", ":org-reminder:assembleRelease"],
        [":org-timer:assembleRelease", ":org-roam:assembleRelease",
         ":org-graph:assembleRelease", ":org-home:assembleRelease"],
        [":wear-app:assembleRelease", ":wear-voice:assembleRelease"],
        [":llm-serve:assembleRelease"],
    )
    expected_rolling = (
        [":app:assembleDebug"],
        [":code-editor:assembleDebug", ":termux-bridge:assembleDebug"],
        [":org-app:assembleDebug", ":org-editor:assembleDebug",
         ":org-todo:assembleDebug", ":org-reminder:assembleDebug"],
        [":org-timer:assembleDebug", ":org-roam:assembleDebug",
         ":org-graph:assembleDebug", ":org-home:assembleDebug"],
        [":wear-app:assembleDebug", ":wear-voice:assembleDebug"],
        [":llm-serve:assembleDebug"],
    )
    for group, expected in (("release", expected_release), ("rolling", expected_rolling)):
        actual = [
            sorted(re.findall(r":[a-z-]+:[A-Za-z]+", phase["body"]))
            for phase in (release if group == "release" else rolling)
        ]
        assert actual == [sorted(tasks) for tasks in expected], group
        for phase in (release if group == "release" else rolling):
            assert (
                "-Dorg.gradle.jvmargs='-Xmx512m -XX:+UseSerialGC "
                "-XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30'" in phase["opts"]
            ) or (
                "-Dorg.gradle.jvmargs='-Xmx768m -XX:+UseSerialGC "
                "-XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30'" in phase["opts"]
            ), (group, phase["opts"])

    # The release fleet is verified against the release pin and the rolling
    # fleet against the debug pin, by channel, after assembly.
    assert 'check-android-apk-signer.sh" release' in script
    assert 'check-android-apk-signer.sh" debug' in script
    assert '${rolling_base_id}${ZARA_FLEET_ID_SUFFIX}' in script

    # The rolling fleet assembles after the release fleet and after the
    # canonical debug evidence phases; nothing rebuilds the debug APKs the
    # evidence checks consumed.
    assert release[0]["body"] in script.split("release fleet gate ok", 1)[0]
    script.index("rolling fleet gate ok", script.index("release fleet gate ok"))


def test_android_gate_scopes_fixture_lifetime_around_the_interop_phases() -> None:
    script = GATE.read_text(encoding="utf-8")
    # Channel release phases strip the fleet suffix per invocation, so the
    # gate carries both invocation forms; position order is what matters.
    markers = (
        "if ! gradle --no-daemon \\",
        "if ! env -u ZARA_FLEET_ID_SUFFIX gradle --no-daemon \\",
    )
    positions = []
    for marker in markers:
        search_from = 0
        while True:
            found = script.find(marker, search_from)
            if found == -1:
                break
            positions.append(found)
            search_from = found + len(marker)
    positions.sort()
    (
        compile_at,
        app_at,
        code_termux_at,
        org_a_at,
        org_b_at,
        wear_at,
        llm_debug_at,
        llm_adv_at,
        tests_at,
        stock_at,
        recovery_at,
    ) = positions[:11]
    # The hydra-only channel fleet phases (rage/566) come after every
    # canonical phase and never rebuild while a fixture is alive.
    assert len(positions) == 23
    assert min(positions[11:]) > recovery_at

    stock_start = script.index("stock_zara_server_fixture.py")
    recovery_start = script.index("remote_recovery_fixture.py")
    # The explicit teardown after phase B2 (not cleanup_interop's own
    # STOP, which sits inside the fixture block definition).
    stock_teardown = script.index("printf 'STOP\\n' >&9", script.index("export ZARA_STOCK_FIXTURE"))

    # No fixture exists before or during phases A0-A7/B1.
    assert (
        compile_at
        < app_at
        < code_termux_at
        < org_a_at
        < org_b_at
        < wear_at
        < llm_debug_at
        < llm_adv_at
        < tests_at
        < stock_start
    )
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
    stock_phase = phases[9]
    recovery_phase = phases[10]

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


def test_gradle_properties_fallback_never_exceeds_the_proven_daemon_ceiling() -> None:
    # The gradle.properties jvmargs value is the silent fallback that a
    # single-use daemon runs with whenever the GRADLE_OPTS hand-off
    # fails: run 511's quoting regression silently fell back to the
    # then-committed -Xmx2g, peaked the same 2 GiB cgroup, and was
    # killed. The fallback must stay at or below the largest
    # proven-safe per-phase daemon sizing (1g) so no hand-off failure
    # can push a daemon past the ceiling.
    properties = (REPO_ROOT / "android" / "gradle.properties").read_text(
        encoding="utf-8"
    )
    fallback = re.search(r"^org\.gradle\.jvmargs=-Xmx(\d+)([mg])(?:\s|$)", properties, re.M)
    assert fallback, properties
    heap_mb = int(fallback.group(1)) * (1024 if fallback.group(2) == "g" else 1)
    assert heap_mb <= 1024


def test_android_workflow_carries_no_global_gradle_heap_and_keeps_ceilings() -> None:
    # Gradle sizing is owned per-phase by the gate script; since the hydra
    # handover no workflow builds the fleet APKs, so no workflow may impose
    # a global heap either.
    assert not WORKFLOW.exists(), "android-latest.yml was retired with the hydra handover"
    release = (REPO_ROOT / ".github" / "workflows" / "release.yml").read_text(encoding="utf-8")
    assert "GRADLE_OPTS" not in release
    assert ":app:assembleDebug" not in release
    assert "scripts/test-android" not in release


def test_android_gate_exports_each_phase_gradle_opts_into_the_environment() -> None:
    # Run 511 shipped the per-phase sizing as plain shell assignments,
    # which gradle never sees: the daemon fell back to gradle.properties'
    # -Xmx2g, peaked the 2 GiB cgroup, and was killed. Each phase's
    # GRADLE_OPTS must be exported so the env var actually reaches the
    # gradle client (the mechanism run 444 proved via the workflow env).
    script = GATE.read_text(encoding="utf-8")
    phases = _phases(script)
    assert len(phases) == 23
    # Every assignment is exported (the _PHASE regex only matches
    # exported ones; this also forbids any bare re-assignment).
    assert script.count('GRADLE_OPTS="') == len(phases)
    assert 'export GRADLE_OPTS="' in script
