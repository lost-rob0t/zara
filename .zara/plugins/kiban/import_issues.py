#!/usr/bin/env python3
"""Regenerate the forgejo/github issue mirror (.zara/kiban/issues.pl).

The mirror is GENERATED — never hand-edit it. Forgejo is read through the
``tea`` CLI (Forgejo 17 has no project API and ``tea`` caps output at 50
rows per page, so pages are always looped until a short or empty page);
GitHub is read through ``gh`` (``gh issue list`` has no ``--page`` flag, so
the importer uses ``gh api --paginate --slurp``).

Usage (run from the repository root):
    python3 .zara/plugins/kiban/import_issues.py --source forgejo --repo nsaspy/zara
    python3 .zara/plugins/kiban/import_issues.py --source github --repo lost-rob0t/zara
    python3 .zara/plugins/kiban/import_issues.py --check   # drift check, no write
"""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
import tempfile
from datetime import datetime, timezone
from pathlib import Path

DEFAULT_FORGEJO_REPO = "nsaspy/zara"
DEFAULT_GITHUB_REPO = "lost-rob0t/zara"
OUT_DEFAULT = ".zara/kiban/issues.pl"
_STAMP_LINE_RE = re.compile(r"^issues_synced\(")
_LOWERCASE_ATOM_RE = re.compile(r"^[a-z][a-z0-9_]*$")


class ImportError_(RuntimeError):
    """A tracker fetch failed or returned unusable data."""


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--source", choices=("forgejo", "github"), default="forgejo")
    parser.add_argument("--repo", default=None, help="owner/name (defaults per source)")
    parser.add_argument("--limit", type=int, default=500, help="maximum issues to fetch")
    parser.add_argument("--page-size", type=int, default=50, help="rows per tracker page")
    parser.add_argument("--out", default=OUT_DEFAULT, help="mirror file to write")
    parser.add_argument(
        "--check",
        action="store_true",
        help="compare the regenerated facts against the existing mirror and exit 1 on drift; never writes",
    )
    parser.add_argument(
        "--stamp",
        default=None,
        help="ISO-8601 UTC stamp override (deterministic tests); defaults to now",
    )
    args = parser.parse_args(argv)
    if args.repo is None:
        args.repo = DEFAULT_FORGEJO_REPO if args.source == "forgejo" else DEFAULT_GITHUB_REPO
    if args.page_size < 1:
        parser.error("--page-size must be >= 1")
    if args.limit < 1:
        parser.error("--limit must be >= 1")
    return args


def _run(argv: list[str]) -> str:
    result = subprocess.run(argv, capture_output=True, text=True, timeout=120)
    if result.returncode != 0:
        raise ImportError_(
            f"command failed ({result.returncode}): {' '.join(argv)}\n{result.stderr.strip()}"
        )
    return result.stdout


def _parse_json(payload: str, argv: list[str]) -> list[dict]:
    try:
        rows = json.loads(payload)
    except json.JSONDecodeError as error:
        raise ImportError_(f"tracker returned invalid JSON for {' '.join(argv)}: {error}") from error
    if not isinstance(rows, list):
        raise ImportError_(f"tracker returned {type(rows).__name__}, expected a list")
    return rows


def fetch_forgejo(repo: str, page_size: int, limit: int) -> list[dict]:
    """Paginate ``tea issues list`` until a short or empty page."""
    rows: list[dict] = []
    page = 1
    while len(rows) < limit:
        argv = [
            "tea", "issues", "list",
            "--repo", repo,
            "--state", "all",
            "--limit", str(page_size),
            "--page", str(page),
            "--output", "json",
        ]
        page_rows = _parse_json(_run(argv), argv)
        rows.extend(page_rows)
        if len(page_rows) < page_size:
            break
        page += 1
    return rows[:limit]


def fetch_github(repo: str, page_size: int, limit: int) -> list[dict]:
    """Fetch every issue page via ``gh api --paginate --slurp``.

    ``gh issue list`` has no ``--page`` flag, so pagination goes through the
    REST endpoint; PR records (the /issues endpoint also returns pull
    requests) are dropped, and the stream is chunked to the same page
    contract as forgejo.
    """
    argv = [
        "gh", "api",
        f"repos/{repo}/issues?state=all&per_page={page_size}",
        "--paginate", "--slurp",
    ]
    pages = _parse_json(_run(argv), argv)
    rows: list[dict] = []
    for page_rows in pages:
        if isinstance(page_rows, dict):
            page_rows = [page_rows]
        for row in page_rows:
            if "pull_request" in row:
                continue
            rows.append(row)
    return rows[:limit]


def normalize_issue(row: dict, source: str) -> tuple[int, str, str, list[str]]:
    if source == "forgejo":
        index = int(row["index"])
        labels_raw = row.get("labels") or ""
        if isinstance(labels_raw, str):
            labels = labels_raw.split(",")
        elif isinstance(labels_raw, list):
            labels = [item.get("name", "") if isinstance(item, dict) else str(item) for item in labels_raw]
        else:
            raise ImportError_(f"unexpected labels shape for issue {index}: {labels_raw!r}")
    else:
        index = int(row["number"])
        labels_raw = row.get("labels") or []
        labels = [item.get("name", "") if isinstance(item, dict) else str(item) for item in labels_raw]
    state = str(row.get("state", "")).strip().lower()
    if state not in ("open", "closed"):
        raise ImportError_(f"issue {index} has unknown state {state!r}")
    title = str(row.get("title", "")).strip()
    labels = sorted({label.strip().lower() for label in labels if label.strip()})
    return index, state, title, labels


def quote_atom(text: str) -> str:
    escaped = text.replace("\\", "\\\\").replace("'", "\\'")
    return f"'{escaped}'"


def render_label(label: str) -> str:
    if _LOWERCASE_ATOM_RE.fullmatch(label):
        return label
    return quote_atom(label)


def render_mirror(source: str, repo: str, stamp: str, issues: list[tuple[int, str, str, list[str]]]) -> str:
    command = f"python3 .zara/plugins/kiban/import_issues.py --source {source} --repo {repo}"
    lines = [
        f"% GENERATED by {command} — do not hand-edit.",
        f"% Command: {command}",
        f"% Regenerate: {command}",
        f"issues_synced({source}, {quote_atom(repo)}, '{stamp}', {len(issues)}).",
    ]
    for index, state, title, labels in sorted(issues, key=lambda issue: issue[0], reverse=True):
        label_terms = "[" + ", ".join(render_label(label) for label in labels) + "]"
        lines.append(f"forgejo_issue({index}, {state}, {quote_atom(title)}, {label_terms}).")
    return "\n".join(lines) + "\n"


def _drop_stamp_lines(text: str) -> str:
    return "".join(line for line in text.splitlines(keepends=True) if not _STAMP_LINE_RE.match(line))


def check(existing_path: Path, regenerated: str) -> int:
    if not existing_path.is_file():
        print(f"kiban mirror missing at {existing_path} — run without --check to create it", file=sys.stderr)
        return 1
    existing = _drop_stamp_lines(existing_path.read_text(encoding="utf-8"))
    fresh = _drop_stamp_lines(regenerated)
    if existing == fresh:
        print(f"kiban mirror in sync: {existing_path}")
        return 0
    existing_lines = existing.splitlines()
    fresh_lines = fresh.splitlines()
    first_diff = next(
        (n for n, (a, b) in enumerate(zip(existing_lines, fresh_lines)) if a != b),
        min(len(existing_lines), len(fresh_lines)),
    )
    print(
        f"kiban mirror drifted at {existing_path} (line {first_diff + 1}, "
        f"{len(existing_lines)} vs {len(fresh_lines)} fact lines) — regenerate without --check",
        file=sys.stderr,
    )
    return 1


def write_atomic(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    handle, tmp_name = tempfile.mkstemp(dir=str(path.parent), prefix=path.name, suffix=".tmp")
    try:
        with os.fdopen(handle, "w", encoding="utf-8", newline="\n") as stream:
            stream.write(text)
        os.replace(tmp_name, path)
    except BaseException:
        if os.path.exists(tmp_name):
            os.unlink(tmp_name)
        raise


def main(argv: list[str] | None = None) -> int:
    args = parse_args(argv)
    stamp = args.stamp or datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    fetch = fetch_forgejo if args.source == "forgejo" else fetch_github
    raw_rows = fetch(args.repo, args.page_size, args.limit)
    issues = [normalize_issue(row, args.source) for row in raw_rows]
    regenerated = render_mirror(args.source, args.repo, stamp, issues)
    out_path = Path(args.out)
    if args.check:
        return check(out_path, regenerated)
    write_atomic(out_path, regenerated)
    print(f"kiban mirror written: {out_path} ({len(issues)} issues)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
