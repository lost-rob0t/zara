# AGENTS.md — Zarathushtra

This file guides agentic coding assistants working in this repo.

## Scope
- Applies to the entire repository.
- Follow these instructions before adding new tooling or changing architecture.

## Environment
- Prefer `nix` for all builds, tests, and dev shells.
- Use the repo’s `flake.nix` for dependency setup.
- Python tooling is supplied via `pythonLibs` in the flake.

## Build / Run
- Enter dev shell:
  - `nix develop`
- Build all packages:
  - `nix build`
- Run default app (CLI; prints help with no args):
  - `nix run`
- Run wake listener app:
  - `nix run .#zara-wake`
- Run console mode:
  - `nix run .#zara-console`
- Run dictation mode:
  - `nix run .#zara-dictate`
- Run agent conversation mode (no `nix run` app defined; use the entrypoint):
  - `nix develop -c zara-agent` after `pip install -e .`, or run `nix build` and call the `zara` wrapper with `--agent`

## Tests
- Run full test suite (single command, ZARA-021 gate):
  - `nix develop -c bash scripts/test-all.sh`
- Run the same suite as flake checks (pytest, scripts, syntax, Prolog load, wrappers):
  - `nix flake check`
- Run a single test file:
  - `nix develop -c pytest t/test_agent_history.py`
- Run a single test by node id:
  - `nix develop -c pytest t/test_agent_history.py::test_multiple_results_survive_in_call_order`

## TDD & Coverage Contract

All behavior-changing work is test-driven by default. Tests are not paperwork to backfill after the implementation is already emotionally attached to itself.

For each behavior or regression:

1. Write or update a deterministic test that expresses the required behavior before changing production logic.
2. Run the focused test and prove it fails for the expected reason.
3. Make the smallest coherent production change that satisfies the test.
4. Run the focused test until green.
5. Refactor only while the test remains green.
6. Repeat for the next behavior, then run the broader suite.

Exceptions are limited to changes needed to create or repair the test harness itself. When that happens, keep the harness change minimal and document why ordinary red-green TDD was impossible.

Maximize meaningful coverage across all changed and adjacent behavior. Coverage means exercising distinct behavior and failure paths, not merely causing a line counter to blink.

Prioritize tests for:

- happy paths and realistic end-to-end flows;
- invalid input, empty values, limits, and boundary conditions;
- startup, degraded, restart, shutdown, and cleanup transitions;
- cancellation, stale work, retries, races, and timeout behavior;
- queue/resource limits and failure recovery;
- security, authorization, identity, and isolation boundaries where relevant;
- persistence and migration behavior;
- packaging, console scripts, Nix wrappers, and installed-resource behavior;
- regressions for every bug fixed.

Do not game coverage. Never weaken assertions, add meaningless execution-only tests, exclude relevant code, or preserve untested reachable branches solely to improve a percentage. If changed reachable behavior remains untested, keep adding useful tests until the practical coverage ceiling is reached or document the specific reason a path cannot be deterministically exercised.

### Coverage ratchet

Python coverage is a monotonic repository contract with statement and branch coverage enabled.

- Run `nix develop -c bash scripts/test-coverage.sh` for the authoritative report.
- Never lower the committed floors in `coverage-baseline.json`.
- For reachable production Python changes, the minimum goal is **+2 percentage points** for line, branch, and combined total coverage over the base branch, capped at 100%.
- The worker target is **+10 percentage points per implementation slice** whenever meaningful reachable paths remain, capped at 100%.
- +2 is the merge-floor improvement, not the ambition. Keep adding real behavior/failure-path tests toward +10 and ultimately 100%.
- Once a floor reaches 100%, it stays there.

## Strict Version Context

- `version.properties` is the canonical Zara product/release version state.
- Run `python scripts/version-context.py --format json` before consequential version, release, tag, APK-channel, or updater decisions.
- `zara.version` and `android.versionCode` describe the source being built. `release.target` and `release.targetAndroidVersionCode` describe the active release line. Do not conflate current source, active target, latest immutable release, or mutable `android-latest`.
- Python packaging, Android phone, Wear, and versioned release CI must consume or validate that canonical context; hard-coded competing product versions are a regression.
- Immutable versioned publication requires an explicit matching `v*` tag. Master pushes validate context, mint the release when it does not exist yet, and promote `refs/heads/release` (the ref the hydra `zara-release` jobset follows). The mutable fully-green `android-latest` channel is built by the hydra master jobset and published by the `pkgs.starintel.actor` mirror publisher, not by CI.

## Changelog Contract

- `CHANGELOG.md` at the repository root is Zara's canonical user-facing changelog.
- Every worker that lands a user-visible feature, behavior change, bug fix, compatibility change, packaging change, updater change, or release-facing CI/provenance change on `master` must update `CHANGELOG.md` in the same PR/commit.
- Add normal merged work to `Unreleased` unless the active release section already exists and the change is explicitly part of that release. Release/promotion workers reconcile `Unreleased` into the exact version section before publication.
- Keep entries short, concrete, and user-facing. Do not dump commit messages, internal worker coordination, or speculative/unmerged work into the changelog.
- Re-fetch current `master` before editing the changelog, preserve concurrent entries, and deduplicate semantically equivalent notes rather than overwriting another worker's entry.
- Desktop and Android surface the matching version section on first launch after a version changes; breaking the changelog parser or omitting the current release section is a release regression.

## Release Stability Labels

Release maturity (alpha / beta / stable) is the **operator's claim about
confidence**, never a machine-invented label. Forgejo renders a green
"Stable" badge on every release that is not a draft or a prerelease and has
no separate maturity field, so the badge means nothing unless we make it
mean the operator's claim.

- Only the operator declares a stability level. Agents and automation never
  invent, infer, or assign one, and no workflow may clear the prerelease
  flag. Releases are minted with `prerelease: true` and stay that way until
  the operator explicitly declares that one version stable; only then may an
  agent flip that release (`PATCH prerelease: false`) and record the
  operator's statement (issue/chat provenance) in the rage log.
- Declared levels (2026-12-13): **alpha** is the current state; **beta**
  means the operator daily-drives Zara every day; **stable** means the
  operator is confident that chatting does not break itself.
- Never relabel past releases without an explicit operator instruction.

## CI/CD Test Gate
- Always run the focused red/green TDD cycle before the full test suite for behavior changes.
- Always run the full test suite after any code, configuration, test, or documentation change.
- Inspect changed-code coverage gaps and add meaningful tests before considering implementation complete.
- Do not consider work complete unless every local test passes.
- CI is planner-driven: pull requests run the planner-selected light tier (fast-gates / prolog-gates) plus the plan job; the pytest shards and the daemon-lifecycle security battery run only when a merge lands on `master` (`git.starintel.actor/nsaspy/zara`). The authoritative per-change verification is the full battery (`scripts/test-all.sh`) that agents run pre-push via the hook — CI being light on a PR does not weaken that contract.
- After pushing or opening a pull request, verify the CI checks pass for the exact candidate SHA; do not report the change as complete while CI is pending or failing.

## Lint / Formatting
- No enforced linter in the repo; do not add one unless asked.
- Follow existing formatting and imports in adjacent files.
- Keep line lengths reasonable (match surrounding style; no hard limit enforced).
- Prefer small, focused diffs over broad formatting changes.

## Language Mix
- Python is the primary runtime.
- Prolog lives in `kb/` and `modules/`.
- Keep Prolog logic in Prolog; Python calls via `PrologEngine`.

## Python Style
- Follow existing import grouping (stdlib → third‑party → local).
- Prefer explicit, descriptive names (avoid one‑letter variables).
- Use dataclasses or small classes when state is required.
- Avoid inline comments unless the user requests them.
- Keep functions focused and short; prefer helper methods.
- Return early for error handling and unexpected states.
- Avoid global state unless required by config initialization.
- Keep async boundaries explicit and avoid blocking calls in async loops.
- Favor type hints on public methods and data structures.
- Use `Optional[...]` and guard `None` values explicitly.
- Keep string formatting consistent with adjacent code (f-strings preferred).

## Prolog Style
- Keep predicates in the correct module (`kb/*` for facts, `modules/*` for logic).
- Preserve existing predicate naming and arity conventions.
- When adding intents, update `kb/intents.pl` (knowledge base) only.

## Intent Resolution & Prolog
- All Prolog access should go through `zara/prolog_engine.py`.
- Use `PrologEngine.resolve_intent()` and `query_once()`; no raw `pyswip.Prolog()`.
- Prefer double‑quoted Prolog strings for user input.
- Log Prolog intent queries when debugging.
- Keep intent mappings in sync: update `kb/intents.pl`, `modules/intent_resolver.pl` missing-slot checks, and any pending-question prompts together when adding intents.

## Kiban Triage & Issue Mirror (query the KB via prolog MCP)

The kiban triage system ships as a project plugin: `.zara/plugins/kiban/`
(loader-registered via `[modules].search_paths`; tools `kiban_next`,
`kiban_status`, `kiban_init`). Its state lives under `.zara/kiban/`:
`board.pl` (authored, append-only), `issues.pl` (GENERATED by
`.zara/plugins/kiban/import_issues.py` from `tea`/`gh` — never hand-edit,
re-import), and `BOARD.md` (rendered by `.zara/plugins/kiban/render.pl`).

- The remote Forgejo project board (projects/1 "Bug Squash Run") is a stale
  mirror: Forgejo 17 has no project API. Do not drive it with undocumented
  endpoints; the internal board is authoritative.
- **Enforcement**: agents MUST query triage, issue, and slice state through
  the prolog MCP server (`prolog.create_session` consulting
  `.zara/kiban/board.pl` + `.zara/kiban/issues.pl`, then `prolog.run_goal`)
  — never from chat memory, never by scraping tracker HTML. Before claiming
  any issue, resolve the pick with `kiban_select_next/1` (bug-first) and the
  slice ledger with `open_task/3`. Issue authority is split: the Forgejo
  tracker (`git.starintel.actor/nsaspy/zara`, via `tea`) is the source of
  truth; `planning/backlog.pl` is the executable priority/work-queue mirror
  (`forgejo_issue/2` maps migrated GitHub-era ids to Forgejo ids); the
  kiban mirror (`kiban_issue/4` in `.zara/kiban/issues.pl`) is triage-board
  state only — never treat it as the issue tracker itself.
- Moves are append-only `kiban_move/5` records replayed on top of the
  authored cards (`kiban_current_card/4` is the effective view); triage runs
  through the skills `skills/kiban-triage` and `skills/kiban-import-issues`;
  the gate is `nix develop -c python -m pytest -q t/test_kiban_board.py`.
- Layout direction: `.zara/` is becoming the unified agent-state root
  (`.zara/skills`, `.zara/plugins`, expert packs). New durable agent-facing
  state lands under `.zara/`. The `.prolog/` migration is a separate future
  slice (none scheduled): the canonical MACHINE-SPIRIT/2 ledger stays at
  `.prolog/kb/slice_contract.pl` and run evidence stays in `.prolog/runs/`
  until that slice lands — do not relocate them as part of other work.

## Agent System & Tools
- The agent uses LangChain tools (no custom tool registry APIs).
- Built-in tools live in `zara/agent/tools/builtin_tools.py`.
- Third‑party tools should be imported as LangChain tools directly.
- Plugin loader expects tools to be `langchain_core.tools.BaseTool` instances.
- Avoid custom tool registries; prefer LangChain `tool` or `StructuredTool`.

## Long-Horizon Tasks
- Long-horizon execution is owned by `RuntimeHost` via `zara/tasks/runner.py`; do not fork the conversational loop or add a second approval channel.
- Task state changes must go through `zara/tasks/store.py` transitions; never graft machine task state onto `TodoStore`.
- Task tools are gated by `[tasks].enabled` (default false) and share the existing tool approval policy. See `wiki/long-horizon-tasks.org`.

## External service-plugin configuration

- External service plugins own their private configuration under
  `$XDG_CONFIG_HOME/zarathushtra/plugins/<plugin-name>/` (falling back to
  `~/.config/zarathushtra/plugins/<plugin-name>/`). Do not move plugin-owned
  settings into Zara's root configuration or expose them through diagnostics.
- Zara service-plugin discovery still uses public Python entry files in the
  configured `[modules].search_paths` (the default is
  `~/.zarathushtra/plugins/`). An installed entry may load implementation and
  dependency files from its private XDG plugin directory.
- `zara-discord` is an external `ServicePlugin`: its Discord token is a
  bootstrap secret supplied through `ZARA_DISCORD_TOKEN` or its mode-0600
  `token` file; its guild access and channel policy are Discord-owned state
  managed by slash commands. Do not add that token or policy to Zara source,
  fixtures, logs, or commits.

## System Prompt
- System prompt is configured in `config.toml` under `[agent].system_prompt`.
- If the value is a filepath, it should be read from disk.
- If empty, the agent uses the default Zarathustra prompt.
- Tool guidance should be concise: call tools only when needed.

## Wake Loop
- The wake flow should attempt Prolog resolution first.
- Only fall back to LLM conversation mode when Prolog fails or returns `ask`.
- Maintain conversation history via `ConversationManager`.
- Log voice input before sending to the agent for debugging.
- Preserve the latency trace ID across wake, STT, routing, LLM, TTS, and cancellation stages.
- Structured latency metrics must never contain transcript text, prompts, credentials, or audio bytes.

## Memory
- Use `MemoryManager` for session storage and summaries.
- Summaries should be stored when the conversation ends or times out.
- ChromaDB is optional; keep a graceful in‑memory fallback.

## Imports & Dependencies
- Do not add non‑Nix dependencies unless requested.
- If a new dependency is required, update `flake.nix`.
- If you add a dependency, ensure `pythonLibs` includes it.

## Error Handling
- Prefer explicit error messages over silent failures.
- For user‑facing failures, return a short, actionable message.
- For tool failures, keep the LLM response from crashing.

## Files to Respect
- The roadmap lives in issue #1 (ZARA-000) and `wiki/`.
- Keep the implementation aligned with that roadmap and the wiki pages.

## MACHINE-SPIRIT/2 — Durable Slice Work Contract

Amendment to the durable Prolog project memory protocol (`prolog-project-kb`).
Multi-slice work in this repository is governed by a machine-queryable Prolog
work ledger, not by chat prose or memory. The ledger makes incomplete work
unmergeable: CI/CD queries it and fails while anything is open.

### The ledger

- Canonical file: `.prolog/kb/slice_contract.pl` (force-added to git; `.prolog/`
  is locally excluded, so use `git add -f` for KB contract files).
- One active milestone (`milestone/2` + absence of `milestone_done/1`).
- Slices: `slice(N, Description).`
- Tasks: `task(Id, Slice, Deliverable, Gate).` — `Gate` is the exact command
  that proves the deliverable.
- Completions: `done(Id, Commit, Evidence).` — `Commit` is the exact commit
  whose gate passed; `Evidence` names the observed command. `done/3` records
  provenance; it is never self-certification. Machine-observed evidence stays
  in `.prolog/runs/` via `prolog-verify observe`.
- Revisions: append `superseded_task(Old, New).` — never delete or edit
  existing `task/4` or `done/3` facts.

### Query surface

`active_milestone/1`, `open_task/3`, `slice_open/1`, `slice_tasks/2`,
`slice_progress/3`, `pending_count/1`, `contract_violations/1`,
`contract_satisfied/0`, plus structural checks (`duplicate_task_ids/1`,
`done_without_task/1`, `task_missing_gate/1`, `task_missing_slice/1`).

### Agent rules

1. Query `open_task(Id, Slice, Gate)` before claiming or reporting any slice
   work. Never invent task state from memory.
2. Land each slice as real commits with its gate command run green at that
   exact head before appending `done/3`.
3. The active milestone must be fully satisfied before merge or release.
   Closing a milestone requires every task of every slice to carry `done/3`;
   then append `milestone_done/1`. History stays for audits.
4. New work gets new milestones/slices/tasks in the same file — the contract
   is the durable TODO list future agents inherit.

### CI/CD gate

- `t/test_prolog_todo_contract.py` queries the ledger through `swipl`
  (`-s <contract> -g <goal>`) and fails — deliberately — while the active
  milestone has any open task, plus on structural violations (duplicate ids,
  orphans, empty gates, tasks outside milestone slices).
- The repository-wide gate (`scripts/test-all.sh`, `nix flake check`) therefore
  stays red for a milestone branch until every task is delivered. This is the
  enforcement working, not a failure to fix by weakening the test.
- Do not weaken, skip, or special-case the contract test to land partial work;
  deliver the slices instead.

## Cursor / Copilot Rules
- No `.cursor/rules/`, `.cursorrules`, or `.github/copilot-instructions.md` found.

## RAGE Work Protocol

When the user requests RAGE, use the repository's issue tracker as the work queue: **Forgejo at `git.starintel.actor/nsaspy/zara` (canonical, via `tea`)**. GitHub (`lost-rob0t/zara`) is a mirror: issues before the 2026-12-08 migration (GitHub-era ids) remain historical evidence there, and their live successors are the migrated Forgejo issues (see `forgejo_issue/2` in `planning/backlog.pl`). Do not manufacture an implementation target from prose when an issue or epic already defines the work.

### Issue consumer

1. Read the relevant epic/roadmap issue and its open children.
2. Select the first open issue whose declared dependencies are satisfied, honoring explicit priority/order. Regression blockers outrank later feature work when the roadmap says so.
3. Record the consumed issue number (Forgejo id, plus the GitHub-era id when migrated) and exact starting commit in `rage/<work-log>.org` before research, design, tests, or implementation commits.
4. One RAGE iteration works one consumed issue. An epic is a queue/container unless the epic explicitly says it is itself an atomic implementation issue.
5. When an issue passes its gate and is merged/closed, consume the next eligible issue on the next iteration. Never silently skip an eligible blocking issue.

### RAGE iteration

Every iteration is ordered and evidence-driven:

1. **Research** — investigate deeply enough to challenge the issue's inherited design. Read current code and tests, relevant project history/issues, authoritative upstream documentation, known failure modes, and serious alternatives. Research must be capable of changing the plan.
2. **Architecture / Design** — derive the implementation from the research. Record decisions, rejected alternatives, invariants, threat/failure analysis, migration/compatibility constraints, acceptance criteria, and the exact verification gate. Map every acceptance criterion to tests before implementation.
3. **TDD / Generate / Implement** — write the next failing test first, prove the expected red result, implement the smallest coherent change, rerun to green, then refactor. Repeat behavior by behavior. Maximize meaningful branch/path/failure coverage for the consumed issue.
4. **Evaluate** — run focused tests plus the repository's complete gate at the exact candidate head. Inspect changed-code coverage gaps and add useful tests for reachable behavior. CI runs (Forgejo primary; GitHub mirror where configured) for an older SHA are stale evidence and cannot authorize merge.
5. **Outcome** — if the gate passes, merge and record the merge SHA. If failures falsify the design or reveal that the attempt is structurally wrong, preserve the failure evidence in the Org log, discard the failed implementation attempt, and start a new RAGE iteration from research/design. Do not endlessly patch a disproven architecture until CI becomes green by exhaustion.

### Work log

- Keep an append-only Org-mode log under `rage/`.
- The log must state the exact immutable RAGE start commit and consumed issue (Forgejo id; include the GitHub-era id for migrated issues).
- Record iteration boundaries, research sources/findings, design decisions, planned tests, significant red/green evidence, implementation commits, coverage gaps addressed, gate commands/results, CI run/SHA, failures, discarded attempts, PR, and final merge SHA.
- A retry gets a new iteration section. Failed work stays visible as evidence.

### Repository-local skills

- Zara-local reusable agent procedures belong under `skills/`.
- Read the relevant local skill before executing that procedure.
- The RAGE skill supplements this file; it does not override repository gates or Forgejo issue ordering (GitHub-era ordering applies to migrated issues).
- For Android versioning, release PRs, tags, APK publication, and release verification, use `$zara-android-release` from `skills/zara-android-release/SKILL.md`.

## Discord Announcements
- The operator's Discord channel receives every Forgejo repo event (pushes, PRs, issues, releases, everything) through the repo webhook, and every Actions result (ci.yml, nightly.yml) through those workflows' `notify-discord` jobs.
- The webhook URL is a secret that lives outside git: user-global `${XDG_CONFIG_HOME:-~/.config}/discord-notify/webhook.url` (written by the global `discord-notify` skill's `init`), with an optional repo-local override at `.local/webhooks/discord.url` (gitignored via `.local/`). Never commit, log, paste, or echo it.
- Announce big tasks (start and finish) and major progress with the global `discord-notify` skill: one short, factual, sanitized line with the issue/PR/commit reference. Sanitized means no credentials or tokens, no prompt or transcript content, no private paths, no webhook URLs.

## Do Not Do
- Do not add new linters or formatters.
- Do not change API providers or models without approval.
- Do not move Prolog logic into Python.
- Do not add non‑Nix dependencies without approval.
- Do not add inline comments unless asked.
- Do not implement behavior first and backfill tests later when ordinary TDD is possible.
- Do not game coverage metrics.

## Logging Conventions
- Prefer module-level loggers via `logging.getLogger(__name__)`.
- Use concise prefixes for subsystems (e.g., `[AgentManager]`, `[AgentNode]`).
- Log inputs at boundaries (wake → agent, Prolog queries) with repr for clarity.
- Avoid logging secrets (API keys, raw credentials) or large payloads.
- Use `info` for normal flow, `warning` for recoverable issues, `error` for failures.

## Debugging Tips
- Enable logging at the wake loop and agent boundary.
- Capture the exact `user_input` and message list sent to the LLM.
- Keep Prolog query logging for intent resolution.
- If the agent loops on tools, check tool call ids in `graph.py` logs.
- For Prolog issues, verify `main.pl` is loaded and predicates exist.

## Single‑File Changes
- Use small edits and avoid large refactors without request, except where an explicit RAGE design justifies the larger change.
- When modifying logic, add logging only where needed.

## Tests Location
- Python tests live in `t/`.
- Shell integration and smoke tests live in `scripts/test-*.sh`.
- Use the full test suite command under **Tests** for final verification.
- New behavior belongs behind tests first; regressions require a reproducing test before the fix.

## Structure Notes
- `zara/` contains runtime Python modules.
- `kb/` contains Prolog knowledge base facts.
- `modules/` contains Prolog logic.
- `t/` contains tests.
- `rage/` contains append-only RAGE work evidence.
- `skills/` contains Zara-local agent skills.

## Wiki Documentation
- Keep `wiki/` documentation up to date with code changes.
- Update the relevant wiki pages when behaviors, tools, or flows change.

## Desktop/Android UI Mirroring
- Whenever UI work happens in desktop or android we mirror the behavior: a behavior shipped on one surface must land on the other before the work is considered complete, in the same branch.
- Chat/conversation behavior is projected from the desktop renderer; the Android app mirrors it in Compose and is contract-tested by source assertions (see `t/test_desktop_mobile_parity.py` for the existing parity surface and per-feature tests such as `t/test_agent_steering.py` alongside `android/app/src/test/java/ai/zara/app/ui/AgentSteeringContractTest.kt`).
- Theme parity is already enforced (desktop projects from the canonical Android `ZaraTheme.kt`); behavioral parity follows the same rule in both directions.

## Additional Notes
- Keep code consistent with existing style.
- Favor minimal, targeted changes outside an approved RAGE design.
- Ask before adding new files beyond what is requested, except RAGE logs/skills/design/test artifacts required by this protocol.
- Follow repo conventions for notifications, logging, and config defaults.
