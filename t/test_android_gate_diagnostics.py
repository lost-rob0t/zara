from pathlib import Path


REPO_ROOT = Path(__file__).resolve().parents[1]
ANDROID_GATE = REPO_ROOT / "scripts" / "test-android.sh"


def _gradle_blocks(script: str) -> list[str]:
    marker = "if ! gradle --no-daemon \\"
    blocks: list[str] = []
    remaining = script
    while marker in remaining:
        _head, rest = remaining.split(marker, 1)
        block, remaining = rest.split("\nfi\n", 1)
        blocks.append(block)
    return blocks


def test_android_gate_emits_stock_server_log_before_failing_gradle_gate():
    script = ANDROID_GATE.read_text(encoding="utf-8")

    fixture_phase = next(
        block for block in _gradle_blocks(script) if ":app:testDebugUnitTest" in block
    )
    assert 'cat "$interop_log" >&2' in fixture_phase
    assert (
        'echo "stock ZaraServer Android/Wear/Code/Termux/Org interop gate failed" >&2'
        in fixture_phase
    )
    assert 'cp "$recovery_log" "$diagnostics_dir/remote-recovery-fixture.log"' in fixture_phase
    assert "exit 1" in fixture_phase
