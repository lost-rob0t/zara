#!/usr/bin/env python3
"""Deterministically partition the pytest suite into balanced shards.

The CI pytest matrix runs one shard per job so the suite finishes in a
fraction of the wall time on the multi-slot runner. The split must be
deterministic (same arguments always select the same files) and the
shards must exactly partition the suite with no overlap, so no test is
skipped or double-run regardless of shard count.

Usage:
    pytest-shard.py TOTAL INDEX

Prints space-separated test file paths (relative to the repository
root) for the requested shard.
"""

from __future__ import annotations

import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
TEST_ROOT = ROOT / "t"


def suite_files() -> list[str]:
    """Every pytest file in t/, sorted for deterministic ordering."""
    return sorted(
        str(path.relative_to(ROOT)) for path in TEST_ROOT.glob("test_*.py")
    )


def shard_files(total: int, index: int) -> list[str]:
    """Round-robin assignment keeps shards balanced for any suite size."""
    return [
        path for position, path in enumerate(suite_files()) if position % total == index
    ]


def main(argv: list[str]) -> int:
    if len(argv) != 2:
        print("usage: pytest-shard.py TOTAL INDEX", file=sys.stderr)
        return 2
    try:
        total, index = int(argv[0]), int(argv[1])
    except ValueError:
        print("TOTAL and INDEX must be integers", file=sys.stderr)
        return 2
    if total < 1:
        print("TOTAL must be at least 1", file=sys.stderr)
        return 2
    if not 0 <= index < total:
        print(f"INDEX must be in [0, {total})", file=sys.stderr)
        return 2
    print(" ".join(shard_files(total, index)))
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
