---
name: kiban-triage
description: "Triage repository issues onto the internal kiban board (bug-first): query the KB through the prolog MCP, card new issues, render, and run the gate."
---

# Kiban Triage

The internal kiban board is the canonical triage surface. Its state lives
under `.zara/kiban/` (`board.pl` authored and append-only, `issues.pl`
generated, `BOARD.md` rendered view); the code is the `.zara/plugins/kiban/`
plugin. The remote Forgejo project board (projects/1 "Bug Squash Run") is a
stale mirror — Forgejo 17 has no project API, so never scrape or drive it.

## 1. Query first (mandatory)

Consult `.zara/kiban/board.pl` + `.zara/kiban/issues.pl` through the prolog
MCP server (`prolog.create_session`, then `prolog.run_goal`) — never restate
board state from chat memory, never scrape tracker HTML. Canonical queries:

```prolog
kiban_select_next(Issue).
kiban_order(Column, Cards).
kiban_current_card(Issue, Column, Rank, Reason).
kiban_summary(S).
open_task(Id, Slice, Gate).   % slice ledger, .prolog/kb/slice_contract.pl
```

The same operations are available conversationally as Zara tools from the
plugin: `kiban_next`, `kiban_status`, `kiban_init`.

## 2. Init

If `.zara/kiban/board.pl` is missing, bootstrap it (idempotent):

```bash
swipl .zara/plugins/kiban/init.pl
```

or `skill_run(name="kiban_init")` (runtime skill), or the plugin's
`kiban_init` tool. Never rewrite an existing board with force.

## 3. Import

Refresh the generated issue mirror before triaging:

```bash
python3 .zara/plugins/kiban/import_issues.py --source forgejo
```

GitHub mirror: `--source github --repo lost-rob0t/zara`. Gotchas: `tea`
caps output at 50 rows per page (the importer always paginates until a
short/empty page); `gh issue list` has no `--page` flag, so the importer
uses `gh api --paginate --slurp` and drops PR records. `--check` compares
the regenerated facts against the committed mirror without writing.

## 4. Triage rubric

Map every newly open issue to exactly one column, a rank, and a reason;
append `kiban_card/4` facts — never delete facts. Column re-triage is an
append-only `kiban_move/5` record: `kiban_current_card/4` replays moves on
top of the authored cards, so a recorded move moves the card without
rewriting anything.

- **p0** — `[P0]` prefix, release-gate titles, urgent bugs (bug label on
  core surfaces).
- **p1** — `[P1]` prefix, handoff-declared next actions, worker loops, epic
  containers whose children are active.
- **p2** — `[P2]`/`[P3]` prefix, MACHINE-SPIRIT steps, kernel epics, desktop
  P2 batch.
- **update** — owner-parked items (they sit in the remote "update issues"
  column): carded, but excluded from selection.
- **triage** — vague titles, suspected duplicates (name the twin in the
  reason), roadmap ORDER root (#1 never closes, never carded as work).
- **working** — append a `kiban_move/5` when work actually starts (pair it
  with a `slice_contract` `task/4` when the work is milestone work).
- **validate → finished** — put the gate/merge evidence in the move note.
- Content-derived labels (e.g. a bug whose forgejo label is missing) go in
  `kiban_card_labels/2`.

Ranks are 1..N contiguous per column; appending to a column means inserting
at the right rank. Re-ranking edits the authored `kiban_card/4` block in a
reviewed git commit (column moves never rewrite cards — append a
`kiban_move/5` record instead).

## 5. Render + gate

```bash
swipl .zara/plugins/kiban/render.pl > .zara/kiban/BOARD.md
nix develop -c python -m pytest -q t/test_kiban_board.py
```

The gate fails while the mirror drifts, cards cite unknown issues/columns,
triage coverage is incomplete (every open issue carded exactly once), the
bug-first selection contract breaks, or the committed view drifts from a
fresh render.

## 6. Bug-first pick

Pick work through `kiban_select_next/1` (resume `working` head, else first
open bug in p0 → p1 → p2 → triage order, else tier heads). Report the pick
in the PR/commit message footer as `kiban: #NNN`.
