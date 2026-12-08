"""CI gate: the android-latest build must not host gradle beside the interop fixtures.

The shared runner kills oversized JVM sets with SIGKILL ("Gradle build
daemon disappeared unexpectedly", runs 388/394/397/400/402/406/408/410/
413/415/435/439/444). Every kill happened while both Zara server fixtures
were resident during the single combined gradle invocation, so the unit
tests and the 15-APK assembly must run as separate gradle phases with the
fixtures stopped in between, and CI must keep Kotlin compilation inside
the capped gradle daemon instead of spawning a second JVM.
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
        head, rest = remaining.split(marker, 1)
        blocks.append(rest.split("\nfi\n", 1)[0])
        remaining = rest.split("\nfi\n", 1)[1]
    return blocks


def test_android_gate_runs_tests_and_assembly_as_separate_gradle_phases() -> None:
    script = GATE.read_text(encoding="utf-8")
    blocks = _gradle_invocations(script)
    assert len(blocks) == 2, f"expected two gradle phases, found {len(blocks)}"

    test_phase, assemble_phase = blocks
    assert ":app:testDebugUnitTest" in test_phase
    assert "assembleDebug" not in test_phase

    assert ":app:assembleDebug" in assemble_phase
    assert ":llm-serve:assembleAdversary" in assemble_phase
    assert "testDebugUnitTest" not in assemble_phase


def test_android_gate_stops_both_fixtures_before_the_assembly_phase() -> None:
    script = GATE.read_text(encoding="utf-8")
    first, _, after_first = script.partition("if ! gradle --no-daemon \\")
    assert first, "gate never reaches its first gradle phase"
    after_first = after_first.split("\nfi\n", 1)[1]
    teardown_start = after_first.partition("if ! gradle --no-daemon \\")[0]

    assert "printf 'STOP\\n' >&9" in teardown_start
    assert 'wait "$interop_pid"' in teardown_start
    assert "unset ZARA_STOCK_FIXTURE" in teardown_start
    assert 'kill "$recovery_pid"' in teardown_start
    assert 'wait "$recovery_pid"' in teardown_start
    assert "unset ZARA_RECOVERY_FIXTURE" in teardown_start


def test_android_latest_build_never_spawns_a_second_kotlin_jvm() -> None:
    workflow = WORKFLOW.read_text(encoding="utf-8")
    build_job = workflow.split("\n  build-android-latest:", 1)[1].split(
        "\n  publish-android-latest:", 1
    )[0]

    # The proven heap/worker caps stay in force ...
    assert "-Xmx1536m" in build_job
    assert "org.gradle.workers.max=2" in build_job
    # ... and the Kotlin compile daemon (a second ~1536m JVM, resident at
    # exactly the runs-388..444 kill site) must not exist in CI.
    assert "-Dkotlin.compiler.execution.strategy=in-process" in build_job
