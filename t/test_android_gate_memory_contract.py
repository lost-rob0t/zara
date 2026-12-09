"""CI gate: the android-latest build must never compile beside the interop fixtures.

The shared runner kills oversized process sets with SIGKILL ("Gradle
build daemon disappeared unexpectedly", runs 388-400/402/406/408/410/
413/415/435/439/444/447/454). Run 454 proved that unit-test tasks still
compile every module with both Zara server fixtures resident, so the
kill site survives any heap tuning: the gate must assemble every APK
before a single fixture exists, start the fixtures, and only then run
unit tests (compilation is up-to-date by then, so no compile work
coexists with the two resident server stacks). CI must also keep Kotlin
compilation inside the capped gradle daemon instead of spawning a
second JVM, and every failure report must carry the runner's actual
memory ceilings so the next red comes with numbers.
"""

from __future__ import annotations

from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
GATE = REPO_ROOT / "scripts" / "test-android.sh"
WORKFLOW = REPO_ROOT / ".github" / "workflows" / "android-latest.yml"


def _gradle_invocations(script: str) -> list[str]:
    marker = "if ! gradle --no-daemon \\"
    blocks: list[str] = []
    remaining = script
    while marker in remaining:
        _head, rest = remaining.split(marker, 1)
        blocks.append(rest.split("\nfi\n", 1)[0])
        remaining = rest.split("\nfi\n", 1)[1]
    return blocks


def test_android_gate_assembles_apks_before_any_fixture_exists() -> None:
    script = GATE.read_text(encoding="utf-8")
    blocks = _gradle_invocations(script)
    assert len(blocks) == 2, f"expected two gradle phases, found {len(blocks)}"

    assemble_phase, test_phase = blocks
    assert ":app:assembleDebug" in assemble_phase
    assert ":llm-serve:assembleAdversary" in assemble_phase
    assert "testDebugUnitTest" not in assemble_phase

    assert ":app:testDebugUnitTest" in test_phase
    assert "assembleDebug" not in test_phase

    # Both fixtures are started strictly between the two gradle phases:
    # the assembly phase never shares the runner with a server stack.
    before_assemble, _, after_first = script.partition("if ! gradle --no-daemon \\")
    assembly_rest = after_first.split("\nfi\n", 1)[1]
    between = assembly_rest.partition("if ! gradle --no-daemon \\")[0]
    assert "stock_zara_server_fixture.py" in between
    assert "remote_recovery_fixture.py" in between
    assert "grep -qx 'READY'" in between
    assert not before_assemble.count("stock_zara_server_fixture.py"), (
        "the stock fixture must not start before the assembly phase"
    )
    assert not before_assemble.count("remote_recovery_fixture.py"), (
        "the recovery fixture must not start before the assembly phase"
    )


def test_android_gate_stops_both_fixtures_after_the_test_phase() -> None:
    script = GATE.read_text(encoding="utf-8")
    after_second = script.split("if ! gradle --no-daemon \\")[-1]
    teardown_start = after_second.split("\nfi\n", 1)[1]

    assert "printf 'STOP\\n' >&9" in teardown_start
    assert 'wait "$interop_pid"' in teardown_start
    assert "unset ZARA_STOCK_FIXTURE" in teardown_start
    assert 'kill "$recovery_pid"' in teardown_start
    assert 'wait "$recovery_pid"' in teardown_start
    assert "unset ZARA_RECOVERY_FIXTURE" in teardown_start


def test_android_gate_emits_stock_server_log_before_failing_the_fixture_phase() -> None:
    # The fixtures-dependent phase (unit tests) keeps the full diagnostics:
    # the stock server log is printed and preserved before the gate fails.
    script = GATE.read_text(encoding="utf-8")
    marker = "if ! gradle --no-daemon \\"
    blocks = []
    remaining = script
    while marker in remaining:
        _head, rest = remaining.split(marker, 1)
        block, remaining = rest.split("\nfi\n", 1)
        blocks.append(block)
    fixture_phase = next(b for b in blocks if ":app:testDebugUnitTest" in b)

    assert 'cat "$interop_log" >&2' in fixture_phase
    assert (
        'echo "stock ZaraServer Android/Wear/Code/Termux/Org interop gate failed" >&2'
        in fixture_phase
    )
    assert 'cp "$interop_log" "$diagnostics_dir/stock-zara-server.log"' in fixture_phase
    assert 'cp "$recovery_log" "$diagnostics_dir/remote-recovery-fixture.log"' in fixture_phase
    assert "exit 1" in fixture_phase


def test_android_latest_build_never_spawns_a_second_kotlin_jvm() -> None:
    workflow = WORKFLOW.read_text(encoding="utf-8")
    build_job = workflow.split("\n  build-android-latest:", 1)[1].split(
        "\n  publish-android-latest:", 1
    )[0]

    # The proven heap/worker caps stay in force ...
    assert "-Xmx1536m" in build_job
    assert "org.gradle.workers.max=2" in build_job
    # ... and the Kotlin compile daemon (a second ~1536m JVM) must not
    # exist in CI.
    assert "-Dkotlin.compiler.execution.strategy=in-process" in build_job


def test_android_latest_failure_report_carries_runner_memory_ceilings() -> None:
    # Run 454 died with the same signature after heap tuning; the only
    # way to size the next mitigation is measured ceilings in the
    # failure report (same evidence channel PR #413 gave ci.yml).
    workflow = WORKFLOW.read_text(encoding="utf-8")
    report = workflow.split("name: Report failure summary", 1)[1].split(
        "- name:", 1
    )[0]

    assert "Runner ceilings:" in report
    assert "free -m" in report
    assert "memory.max" in report
    assert "pids.max" in report
