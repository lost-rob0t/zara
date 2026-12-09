from pathlib import Path


REPO_ROOT = Path(__file__).resolve().parents[1]
ANDROID_GATE = REPO_ROOT / "scripts" / "test-android.sh"


def _stock_interop_phase(script: str) -> str:
    """The gradle phase body that runs against the live stock fixture."""
    blocks: list[str] = []
    remaining = script
    marker = "if ! gradle --no-daemon \\"
    while marker in remaining:
        _head, rest = remaining.split(marker, 1)
        block, remaining = rest.split("\nfi\n", 1)
        blocks.append(block)
    return next(
        block for block in blocks if "StockZaraServerInteropTest" in block
    )


def test_android_gate_emits_stock_server_log_before_failing_gradle_gate():
    script = ANDROID_GATE.read_text(encoding="utf-8")

    stock_phase = _stock_interop_phase(script)
    assert 'cat "$interop_log" >&2' in stock_phase
    assert (
        'echo "stock ZaraServer Android/Wear/Code/Termux/Org interop gate failed" >&2'
        in stock_phase
    )
    assert 'cp "$interop_log" "$diagnostics_dir/stock-zara-server.log"' in stock_phase
    assert "exit 1" in stock_phase
