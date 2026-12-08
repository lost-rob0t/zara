---
name: project-ledger
description: Drive development in the Zarathushtra repository through its event-sourced Prolog project ledger (Avesta phase 1) — query the queue, claim tasks from your worktree, complete with gate evidence, and record canon facts via swipl verbs.
metadata:
  zara-schema: "1"
  zara-domain: "development"
  zara-selectors: "project ledger avesta queue claim task fact prolog swipl"
  zara-priority: "90"
  zara-max-tokens: "5000"
  zara-paths: ".prolog/ kb/project_kb.pl modules/project_kb.pl wiki/project-ledger.org"
  zara-always-on: "false"
---
# Zara Project Ledger (Avesta)

Use this skill when working in this repository via OpenCode. Until Zara-the-product natively hosts these surfaces (agent tools, voice, CLI), the development loop runs through the event-sourced Prolog ledger: ideas, tasks, bugs, claims, completions, and canon facts as append-only events (#1549, Avesta phase 1).

- Fact store: `kb/project_kb.pl` (event predicates, project-scope atom first). Logic: `modules/project_kb.pl` (module `project_kb`). Schema: `wiki/project-ledger.org`.
- Project dir: `.prolog/` — canon facts in `.prolog/kb/*.pl` (bare ground facts), ledger in `.prolog/ledger.pl` (append-only event log). Scope atom: `'zarathushtra'`.
- Interface today: direct `swipl` verb calls from the repository root. No nix, no Python facade. Every verb ends in `Status, Payload`: `ok` returns rendered ledger lines that you append to `.prolog/ledger.pl` verbatim; `error` returns a reason atom (`must_be_next`, `already_claimed`, `worktree_busy`, `unknown_task`, ...). Errors are data, never throws.

Each `swipl` run is a fresh process: consult both files, load project state, call the verb, print the result:

```sh
swipl -q -g "[kb/project_kb], [modules/project_kb], project_kb_load('.prolog', _), project_kb:<verb>('zarathushtra', <args>, Status, Payload), writeln(Status), maplist(writeln, Payload), halt"
```

Verbs (scope first, then these args, then `Status, Payload`): `record_idea(Scope, Id, Text)`, `promote_idea(Scope, IdeaId, TaskId)`, `record_task(Scope, Id, Kind, Text)` with `Kind` = `bug|feature`, `report_bug(Scope, Id, Text, Weight)`, `promote_next(Scope, Id)`, `start_task(Scope, Id, Worktree, AgentId, Commit)`, `release_claim(Scope, Id, Worktree)`, `complete_task(Scope, Id, Commit, Evidence)`, `cancel_task(Scope, Id)`, `record_issue(Scope, Id, TaskId, Text)`, `open_branch(Scope, Id, IssueIds)`, `note_fact(Scope, Id, Topic, Subject, Pred, Args, Author, Confidence)`, `retract_fact(Scope, Id)`.

Read surfaces (plain queries, no payload): `task_state/3` (`todo|next|strt|done|canceled`), `queue_ids/3`, `task_row/7`, `idea_row/4`, `issue_row/5`, `branch_row/4`, `fact_row/10`, `conflict_row/5`.

Value rules: ids are lowercase `[a-z0-9_]` atoms of length 1..64; texts 1..512 chars; bug weight 1..10; confidence 0..1; fact args at most 16 atoms.

## 1. Queue before work

- Query `queue_ids` for your worktree and `task_state` for candidate ids before claiming anything.
- Never claim from memory or chat prose; the queue is the only source of work.
- Order: your worktree's active claims first, then `next` (bugs by descending weight, then features oldest first), then `todo` (same rule). Foreign-worktree claims never appear.

## 2. Worktree gate first

- Confirm you are inside a git worktree before any claim: `git rev-parse --git-dir` prints `.git` in the main checkout, a `.../.git/worktrees/<name>` path in a worktree. Only an agent inside a worktree may `start_task`.
- The `Worktree` argument must be your actual worktree directory name. `AgentId` is your session id. `Commit` is the HEAD you are starting from.
- One active claim per worktree is enforced (`worktree_busy`); one claim per task (`already_claimed`).

## 3. Claim flow

- If the chosen id is `todo`, run `promote_next` first (`todo -> next` only); if it is already `next`, go straight to `start_task`.
- Append the returned `ok` payload lines to `.prolog/ledger.pl` verbatim.
- Never hand-write or edit ledger lines. Prolog owns the term syntax; you own the appending.

## 4. Complete with evidence

- Run the task's gate green at the exact head you will record.
- Then `complete_task` with that commit and the observed gate command as `Evidence`. Completion frees your worktree slot automatically (a claim on a terminal task is history, not a live claim); `release_claim` exists only for abandoning a task mid-flight.
- The ledger is append-only; history is evidence, never something to clean up.

## 5. Slice contract vs. Avesta ledger

- `.prolog/kb/slice_contract.pl` remains the milestone/CI authority (`t/test_prolog_todo_contract.py` fails while the active milestone has open tasks). Milestone bookkeeping still flows through its `done/3` facts.
- The Avesta ledger (`.prolog/ledger.pl`) is the semantic development loop: ideas, tasks, bugs, issues, branches, canon facts, day-to-day claims and knowledge.
- Never duplicate a slice_contract milestone into avesta tasks or vice versa. Reference, don't mirror.

## 6. Knowledge etiquette

- Record durable findings with `note_fact` and provenance: `Author` is your session id, `Confidence` is honest.
- Same subject+predicate with different args creates a `conflict/5` row by design; both facts stay active. Resolve by `retract_fact` on the losing fact id plus a fresh `note_fact` carrying the resolution in its provenance. Never overwrite.

## 7. Ideas are not todos

- Record unconfirmed concepts with `record_idea`, never as tasks.
- Ideas are promoted by the human (`promote_idea`), not by agents.

## 8. Weight bugs honestly

- `report_bug` with a weight of 1..10 that reflects real severity.
- Bugs outrank feature todos in every queue order; do not inflate to jump the line.

## Do not

- Never edit or delete ledger lines.
- Never fabricate queue state.
- Never `start_task` outside a worktree.
- Never claim with another agent's session id.
- Never run ledger verbs against another repo's scope.
- Never skip the queue check.

## Quick reference

```sh
# Queue + states for your worktree
swipl -q -g "[kb/project_kb], [modules/project_kb], project_kb_load('.prolog', _), project_kb:queue_ids('zarathushtra', '<worktree>', Ids), maplist(project_kb:task_state('zarathushtra'), Ids, States), writeln(Ids), writeln(States), halt"

# Claim (task must be next; run promote_next first when it is todo)
swipl -q -g "[kb/project_kb], [modules/project_kb], project_kb_load('.prolog', _), project_kb:start_task('zarathushtra', '<task>', '<worktree>', '<session-id>', '<head>', Status, Payload), writeln(Status), maplist(writeln, Payload), halt"

# Complete (gate green at <head> first)
swipl -q -g "[kb/project_kb], [modules/project_kb], project_kb_load('.prolog', _), project_kb:complete_task('zarathushtra', '<task>', '<head>', '<gate command>', Status, Payload), writeln(Status), maplist(writeln, Payload), halt"

# Note a canon fact
swipl -q -g "[kb/project_kb], [modules/project_kb], project_kb_load('.prolog', _), project_kb:note_fact('zarathushtra', '<id>', '<topic>', '<subject>', '<pred>', ['<arg>'], '<session-id>', 0.8, Status, Payload), writeln(Status), maplist(writeln, Payload), halt"
```

On every `ok`, append the printed payload lines to `.prolog/ledger.pl` verbatim.
