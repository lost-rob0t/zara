---
name: kiban-import-issues
description: "Regenerate the kiban issue mirror (.zara/kiban/issues.pl) from forgejo (tea) or github (gh) and verify it with --check."
---

# Kiban Issue Import

`.zara/kiban/issues.pl` is GENERATED — never hand-edit it; regenerate it
instead. It is the only issue-truth surface for the kiban board
(`forgejo_issue/4` facts plus the `issues_synced/4` provenance line).

## Usage

```bash
# forgejo (default source/repo: nsaspy/zara)
python3 .zara/plugins/kiban/import_issues.py --source forgejo

# github mirror
python3 .zara/plugins/kiban/import_issues.py --source github --repo lost-rob0t/zara

# drift check: recompute in memory, compare, never write
python3 .zara/plugins/kiban/import_issues.py --source forgejo --check
```

Flags: `--limit` (default 500), `--page-size` (default 50), `--out`
(default `.zara/kiban/issues.pl`), `--stamp` (deterministic ISO override
for tests), `--check`.

## Tracker gotchas (verified)

- **Forgejo 17 has no project/board API** (all `/api/v1` project endpoints
  404) — issues come through `tea` only.
- **`tea` caps output at 50 rows per page** — always paginate
  (`--limit 50 --page N`) until a short or empty page; the importer does
  this loop itself, keep it that way.
- **tea emits `labels` as a comma-separated string** (not a list) and
  `index` as a string — the importer normalizes both.
- **`gh issue list` has no `--page` flag** — the importer paginates via
  `gh api repos/<repo>/issues --paginate --slurp` (which also returns PR
  records; those are dropped) and lowercases the state.

## Provenance rules

- The file header records the exact command; `issues_synced/4` records
  source, repo, UTC stamp, and total count. The stamp is the only
  wall-clock input in the kiban system.
- Facts are sorted by index descending; all states (open + closed) are
  included because closed issues are needed for stale-card detection.
- After importing: re-triage any newly opened issue per
  `skills/kiban-triage` (rubric + gate), then re-render:

```bash
swipl .zara/plugins/kiban/render.pl > .zara/kiban/BOARD.md
nix develop -c python -m pytest -q t/test_kiban_board.py
```
