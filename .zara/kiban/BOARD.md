# kiban — Bug Squash Run (internal)

canonical: `.zara/kiban/board.pl` · mirror: `.zara/kiban/issues.pl` · view: `.zara/kiban/BOARD.md`
remote: https://git.starintel.actor/nsaspy/zara/projects/1 is a stale mirror (Forgejo 17 has no project API) — this board is authoritative.
synced: forgejo nsaspy/zara 2026-12-15T05:26:26Z — 314 issues (155 open, 159 closed)

Next (bug-first): #547 — context: wire provider/model metadata into the model-limit seam (profile is None for glm/z.AI, ollama, anthropic) [p1, rank 45, bug]
> context: wire provider/model metadata into the model-limit seam (profile is None for glm/z.AI, ollama, anthropic) — the defect class behind the closed budget bugs #529/#550/#556

## Triage (`triage`)

| # | issue | title | bug | reason |
|---|-------|-------|-----|--------|
| 1 | #1 | [ORDER] ZARA-000 — Repository repair and real-time voice roadmap | - | ORDER root: ZARA-000 roadmap — keep open forever, never card as work |
| 2 | #29 | [P2] ZARA-028 — Stream phrase-sized TTS into a persistent low-latency audio player | - | possible duplicate of #400 (ZARA-028 older thread) — confirm then close |
| 3 | #30 | [P2] ZARA-029 — Optimize warm startup and remove avoidable work from the voice critical path | - | possible duplicate of #401 (ZARA-029 older thread) — confirm then close |
| 4 | #31 | [P2] ZARA-030 — Add the full-duplex soak, interruption, and latency release gate | - | possible duplicate of #402 (ZARA-030 older thread) — confirm then close |
| 5 | #127 | [EPIC] Long-lived Zara daemon, ZeroMQ client protocol, multi-user isolation, and Voice replacement | - | possible duplicate of #399 (daemon/ZMQ epic older thread) — confirm then close |
| 6 | #134 | P0 release gate — prove Zara daemon can replace the core ChatGPT Voice workflow safely | - | possible duplicate of #403 (voice release gate older thread) — confirm then close |
| 7 | #223 | Security: guest/public principals and tool capability isolation for service-plugin turns | - | security scoping needed: guest/public principals + tool capability isolation |
| 8 | #397 | project KB | - | vague (project KB) — needs owner intent |
| 9 | #433 | Multi-provider 2/8 — fetch live model catalogs from providers into the KB | - | Multi-provider 2/8 — fetch live model catalogs from providers into the KB |
| 10 | #434 | Multi-provider 3/8 — model scores in Prolog + weekly benchmark poller | - | Multi-provider 3/8 — model scores in Prolog + weekly benchmark poller |
| 11 | #435 | Multi-provider 4/8 — runtime model selection without restart (daemon) | - | Multi-provider 4/8 — runtime model selection without restart (daemon) |
| 12 | #436 | Multi-provider 5/8 — symbolic task-tier routing, per-task model roles, usage tracker | - | Multi-provider 5/8 — symbolic task-tier routing, per-task model roles, usage tracker |
| 13 | #437 | Multi-provider 6/8 — model selection for subagent, task, and remote spawns | - | Multi-provider 6/8 — model selection for subagent, task, and remote spawns |
| 14 | #438 | Multi-provider 7/8 — make Prolog the config authority for provider/model config | - | Multi-provider 7/8 — make Prolog the config authority for provider/model config |
| 15 | #439 | Multi-provider 8/8 — UI: catalog model management + tier gauge (desktop/Android parity) | - | Multi-provider 8/8 — UI: catalog model management + tier gauge (desktop/Android parity) |
| 16 | #453 | deep research plugin — multi-source, multi-step research runs with citations | - | deep research plugin — multi-source, multi-step research runs with citations (needs design) |
| 17 | #455 | [EPIC] Prolog IDE — modern agentic IDE (Cursor-like) for KB management with LLM KB tools | - | epic: Prolog IDE — modern agentic IDE (Cursor-like) for KB management with LLM KB tools (needs design) |
| 18 | #459 | Quick-model role for summaries and chat titles — reusable internal API (UI + Prolog + .conf mirror) | - | Quick-model role for summaries and chat titles — reusable internal API (UI + Prolog + .conf mirror) |
| 19 | #471 | model thinking/reasoning renders as "..." — reasoning content dropped, no expandable thinking block | - | enhancement: model thinking/reasoning renders as "..." — reasoning content dropped, no expandable thinking block |
| 20 | #472 | enhancement: humanized tool activity cards — display names, result preview, formatted expanded body, copy | - | enhancement: humanized tool activity cards — display names, result preview, formatted expanded body, copy |
| 21 | #487 | [CONCEPT] Encrypted Zara at rest: system-keystore-wrapped DB encryption + encrypted memory (opt-in, SQLCipher or field-level, decrypt-on-read) | - | [CONCEPT] Encrypted Zara at rest: system-keystore-wrapped DB encryption + encrypted memory (opt-in, SQLCipher or field-level, decrypt-on-read) |
| 22 | #490 | grounded answers by default: use known web search tools before recommendations/current-info requests and return org links to sources | - | grounded answers by default: use known web search tools before recommendations/current-info requests and return org links to sources |
| 23 | #491 | inject user preferences + relevant memories before chat turns — preferences as a first-class store that steers tool choice | - | inject user preferences + relevant memories before chat turns — preferences as a first-class store that steers tool choice |
| 24 | #511 | enhancement: launch pets from the desktop tray and desktop UI — no terminal path today | - | enhancement: launch pets from the desktop tray and desktop UI — no terminal path today |
| 25 | #512 | enhancement: inline tool-approval card below the pet overlay — auto-dismiss + past-decision history | - | enhancement: inline tool-approval card below the pet overlay — auto-dismiss + past-decision history |
| 26 | #516 | Debug driver: local MCP for isolated debug instances + Prolog/JSON debug trace for chat-path hardening | - | Debug driver: local MCP for isolated debug instances + Prolog/JSON debug trace for chat-path hardening |
| 27 | #522 | test hygiene: full battery leaves CWD-relative MagicMock/ dirs in worktrees (digest churn) | - | test hygiene: full battery leaves CWD-relative MagicMock/ dirs in worktrees — digest churn breaks evidence certification (found by squad reviewers, ticket filed by parent) |
| 28 | #526 | approvals: allow-always memory has no revocation surface + doc the file-access Ask override | - | approvals: allow-always memory has no revocation surface + doc the file-access Ask override |
| 30 | #585 | GLM incorrectly labled all releases as stable | - | GLM incorrectly labled all releases as stable |
| 31 | #589 | bug: turn failure reason is dropped in the runtime wire codec — desktop can only ever show generic 'assistant failed' | bug | bug: turn failure reason is dropped in the runtime wire codec — desktop can only ever show generic 'assistant failed' |
| 32 | #590 | bug: transient provider 429 rate limit kills the whole turn — one retry, then dead turn with no graceful degradation | bug | bug: transient provider 429 rate limit kills the whole turn — one retry, then dead turn with no graceful degradation |
| 33 | #592 | Desktop icons keep stale theme colors after live theme preview | bug | bug: Desktop icons keep stale theme colors after live theme preview |
| 34 | #593 | PrologHighlighter light-theme detection misses the light theme (dark token colors on light ground) | bug | bug: PrologHighlighter light-theme detection misses the light theme (dark token colors on light ground) |
| 35 | #594 | prolog: memory ledger extension — kb_fact gains Rev, superseded/4 event, supersede_fact verb, allowlist (both kb_fact arities + superseded/4 + chroma_doc/3), replay projection, memory_validation.pl drift gate | - | prolog: memory ledger extension — kb_fact gains Rev, superseded/4 event, supersede_fact verb, allowlist (both kb_fact arities + superseded/4 + chroma_doc/3), replay projection, memory_validation.pl drift gate |
| 36 | #595 | memory: MemoryResolver + unified memory tool + Chroma mirror + mirror journal recorder (C1) | - | memory: MemoryResolver + unified memory tool + Chroma mirror + mirror journal recorder (C1) |
| 37 | #596 | rlm: project RLM tool packs into LangChain — zara/agent/tools/rlm_tools.py | - | rlm: project RLM tool packs into LangChain — zara/agent/tools/rlm_tools.py |
| 38 | #597 | memory: flip agent memory backend to the pack-backed resolver (C3) | - | memory: flip agent memory backend to the pack-backed resolver (C3) |
| 39 | #602 | Desktop client aborts on ProtocolRemoteError when the runtime restarts mid-session | bug | bug: Desktop client aborts on ProtocolRemoteError when the runtime restarts mid-session |
| 40 | #605 | bug: _default_token_counter charges 1 token per byte — effective context budget 4-8x smaller than configured (#529 potential-solution 2) | bug | bug: _default_token_counter charges 1 token per byte — effective context budget 4-8x smaller than configured (#529 potential-solution 2) |
| 41 | #611 | [infra] Forgejo Actions jobs systemically red for months while GitHub CI passes | - | [infra] Forgejo Actions jobs systemically red for months while GitHub CI passes |
| 42 | #613 | vision: screenshot tools return data URLs the model never sees — plumb image content blocks through the LangChain ToolsNode (capability-gated) | - | vision: screenshot tools return data URLs the model never sees — plumb image content blocks through the LangChain ToolsNode (capability-gated) |
| 43 | #614 | prolog-rlm: ZARA-RUNTIME/1 flattens images to text — image host-tool results and image context documents need protocol support | - | prolog-rlm: ZARA-RUNTIME/1 flattens images to text — image host-tool results and image context documents need protocol support |
| 44 | #615 | attachments: IMAGE/SCREENSHOT context kinds exist but the attachment contract is text-only — shared store needs a bounded image payload both runtimes consume | - | attachments: IMAGE/SCREENSHOT context kinds exist but the attachment contract is text-only — shared store needs a bounded image payload both runtimes consume |
| 45 | #616 | desktop: images never render in chat — markdown ![...] shows as text, no screenshot/attachment image display in bubbles | - | desktop: images never render in chat — markdown ![...] shows as text, no screenshot/attachment image display in bubbles |
| 46 | #617 | enhancement: image-generation tool — config-gated, output lands as an image attachment, rendered in chat | - | enhancement: image-generation tool — config-gated, output lands as an image attachment, rendered in chat |
| 47 | #618 | Context usage meter + compaction controls in the prompt area (desktop + Android, parity gate) | - | Context usage meter + compaction controls in the prompt area (desktop + Android, parity gate) |
| 48 | #619 | Provider gadget in the prompt area: multi-provider model/provider selection (desktop + Android) | - | Provider gadget in the prompt area: multi-provider model/provider selection (desktop + Android) |
| 49 | #620 | check: pytest shard sandbox breaks the box-tunnel stub ssh — nix flake check red on master (box family fails with [Errno 2] / exit 255) | bug | check: pytest shard sandbox breaks the box-tunnel stub ssh — nix flake check red on master (box family fails with [Errno 2] / exit 255) |
| 50 | #621 | platform: generic provider registry + secret store — keystore/gpg-backed secrets with boot censor-rewrite, desktop/Android key UI, all provider families | - | platform: generic provider registry + secret store — keystore/gpg-backed secrets with boot censor-rewrite, desktop/Android key UI, all provider families |
| 51 | #623 | CI runner image drift: determinate-nix 3.25.0 profile collides with pinned portable nix 2.35.6 — fast-gates fails at Install Nix on every PR | bug | CI runner image drift: determinate-nix 3.25.0 profile collides with pinned portable nix 2.35.6 — fast-gates fails at Install Nix on every PR |

## update issues (`update`)

| # | issue | title | bug | reason |
|---|-------|-------|-----|--------|
| 1 | #215 | P1 release gate — prove transcript normalization preserves intent, privacy and voice latency | - | parked remotely: P1 release gate transcript normalization (re-triage after #122/#216) |
| 2 | #344 | [EPIC] Conversational transactions — provisional intent, correction, validation, and commit | - | parked remotely: epic conversational transactions |
| 3 | #351 | PluginRuntime: canonical capability lookup/invocation for plugin composition | - | parked remotely: PluginRuntime canonical capability lookup |
| 4 | #352 | Plugin API: propagate canonical cancellation to running service tools | - | parked remotely: plugin API canonical cancellation |
| 5 | #358 | P1 — make voice conversation mode create durable chats and auto-finalize title/summary | - | parked remotely: P1 voice durable chats + auto title/summary |

## P0 backlog (`p0`)

| # | issue | title | bug | reason |
|---|-------|-------|-----|--------|
| 1 | #403 | P0 release gate — prove Zara daemon can replace the core ChatGPT Voice workflow safely | - | P0 release gate: daemon replaces the core ChatGPT Voice workflow (newer thread; #134 is the older twin) |
| 2 | #359 | P0 — collapse Quick/Full Chat into one adaptive Copilot and add screenshot CI | - | P0: collapse Quick/Full Chat into one adaptive Copilot + screenshot CI |
| 3 | #206 | P0 hardware release — real Samsung acceptance and exact downloadable Zara APK | - | P0 hardware release: real Samsung acceptance + exact downloadable APK |
| 4 | #205 | P0 gate — adversarial Android and Samsung lifecycle/security integration matrix | - | P0 gate: adversarial Android/Samsung lifecycle+security matrix |
| 5 | #320 | [P0][Android UI] Build semantic design system, full-height drawer, and screenshot harness | - | P0 Android UI: design system, full-height drawer, screenshot harness |
| 6 | #319 | [P0][Android Chat] Implement symbolic empty state, active conversation, and compact composer | - | P0 Android Chat: symbolic empty state, active conversation, composer |
| 7 | #318 | [P0][Android Logic] Add first-class Logic browser and Prolog source/runtime inspection | - | P0 Android Logic: Logic browser + Prolog source/runtime inspection |
| 8 | #122 | P0 — harden the bounded utterance rewriter on the current Prolog-RLM direct-mode path | - | P0: harden bounded utterance rewriter on the prolog-rlm direct-mode path |

## P1 backlog (`p1`)

| # | issue | title | bug | reason |
|---|-------|-------|-----|--------|
| 1 | #417 | prolog-rlm migration: bind skill execution to the ZARA-RUNTIME/1 sidecar | - | prolog-rlm migration step 1 (handoff next action): bind skill execution to ZARA-RUNTIME/1 sidecar |
| 2 | #418 | prolog-rlm migration: move intent resolution onto prolog-rlm | - | prolog-rlm migration step 2 (handoff next action): move intent resolution onto prolog-rlm |
| 3 | #414 | Install the coverage harness AGENTS.md promises (scripts/test-coverage.sh, coverage-baseline.json, pytest-cov) | - | AGENTS.md promises the coverage harness; build scripts/test-coverage.sh + baseline |
| 4 | #51 | [P1] ZARA-031 — Build extensible context management and Python/Prolog skill files | - | ZARA-031 context management + skill files: skill-file half shipped by prolog_skills_2026_12; scope the remainder |
| 5 | #391 | Move Zara Android to new repo nsaspy/zara-droid | - | move Android to nsaspy/zara-droid |
| 6 | #316 | [P1][Android Scheduled] Implement scheduled-task list, inspection, and safe controls | - | P1 Android Scheduled: task list, inspection, safe controls |
| 7 | #317 | [P1][Android Projects] Implement persistent project contexts and project-scoped chat | - | P1 Android Projects: persistent contexts, project-scoped chat |
| 8 | #313 | [P1][Android Runtime] Unify Voice, Remote, and Diagnostics around explicit local/offline/degraded state | - | P1 Android Runtime: unify Voice/Remote/Diagnostics modes |
| 9 | #314 | [P1][Android Themes] Ship six semantic-token themes with preview selector and reduced glow | - | P1 Android Themes: six semantic-token themes + preview |
| 10 | #315 | [P1][Android Plugins] Implement plugin catalog, permissions, configuration, and health surface | - | P1 Android Plugins: catalog, permissions, config, health |
| 11 | #312 | Plugin lifecycle needs an explicit unavailable/disabled startup state | - | plugin lifecycle: explicit unavailable/disabled startup state |
| 12 | #197 | P1 — build the modern Compose Zara application shell on shared runtime state | - | P1: modern Compose Zara app shell on shared runtime state |
| 13 | #198 | P1 — establish one hot-reloadable Prolog authority for Android semantics and providers | - | P1: one hot-reloadable Prolog authority for Android semantics/providers |
| 14 | #199 | P1 — add typed Android app, browser, YouTube and ChatGPT adapters | - | P1: typed Android app/browser/YouTube/ChatGPT adapters |
| 15 | #200 | P1 — implement Android timer, alarm and dual-calendar capability adapters | - | P1: timer, alarm, dual-calendar capability adapters |
| 16 | #201 | P1 — add a fail-closed Termux named-action adapter and result lifecycle | - | P1: fail-closed Termux named-action adapter |
| 17 | #202 | P1 — implement the server-side SmartThings OAuth, device and event provider | - | P1: server-side SmartThings OAuth/device/event provider |
| 18 | #203 | P1 — harden Samsung assistant background voice, audio and reconnect lifecycle | - | P1: harden Samsung background voice/audio/reconnect lifecycle |
| 19 | #204 | P1 gate — prove Prolog-defined cross-component commands without APK rebuild | - | P1 gate: Prolog-defined cross-component commands without APK rebuild |
| 20 | #216 | P1 — wire transcript normalization into voice, dictation and semantic routing before #122 | - | P1: wire transcript normalization into voice/dictation/routing (pre-req of #122) |
| 21 | #166 | P1 — define one declarative voice-fixture manifest for realistic command/dialogue recordings | - | P1: declarative voice-fixture manifest |
| 22 | #167 | P1 — build `zara-record-voice-fixtures` with guided realistic timing and audio quality validation | - | P1: zara-record-voice-fixtures tooling |
| 23 | #168 | P1 — check in the representative real speech corpus and run VAD/STT -> dialogue/capability regression tests | - | P1: real speech corpus in-repo + VAD/STT regression |
| 24 | #161 | P1 release gate — adversarially prove semantic dialogue/provider/device routing across reconnect and concurrency | - | P1 gate: semantic dialogue/provider/device routing across reconnects |
| 25 | #169 | P1 human release gate — create and exercise new Zara commands by real voice on live hardware | - | P1 human release gate: new commands by real voice on live hardware |
| 26 | #149 | P1 — publish Nix-built `zara-server` OCI image to GHCR | - | P1: publish Nix-built zara-server OCI image to GHCR |
| 27 | #180 | P1 — harden container state/config/key volumes, non-root execution, and read-only-root policy | - | P1: container volumes/non-root/read-only-root hardening |
| 28 | #181 | P1 — add deterministic container lifecycle, readiness, persistence, restart, and upgrade integration gates | - | P1: deterministic container lifecycle + readiness + upgrade |
| 29 | #183 | P1 release gate — prove container image secrets, listener policy, provenance, and capability placement | - | P1 release gate: container secrets/listener policy/provenance |
| 30 | #87 | P1 — add Linux global shortcut backends for Wayland and X11 | - | P1 desktop: global shortcuts for Wayland/X11 |
| 31 | #88 | P1 — add explicit desktop context attachments and permission UI | - | P1 desktop: context attachments + permission UI |
| 32 | #89 | P1 — render structured tool execution and user approvals in chat | - | P1 desktop: render structured tool execution + approvals in chat |
| 33 | #90 | P1 — integrate existing voice states and desktop notifications | - | P1 desktop: voice states + desktop notifications |
| 34 | #323 | [WORKER] Cross-Repo Reviewer — exact-head code review, regression and architecture audit | - | worker loop: cross-repo reviewer (exact-head review/audit) |
| 35 | #324 | [WORKER] Frontier Research — capability discovery, mobile/voice/model research loop | - | worker loop: frontier research (mobile/voice/model) |
| 36 | #346 | [WORKER] Core+Android — mobile usability, offline/runtime integration and hardening loop | - | worker loop: core+android usability/offline hardening |
| 37 | #322 | [WORKER-FLEET] Zara v2 — staggered research/review/implementation roster and test gates | - | worker fleet: staggered v2 roster + test gates |
| 38 | #152 | [EPIC] Native Android Zara client with embedded portable Prolog and typed device capabilities | - | EPIC container: native Android client, embedded Prolog, typed capabilities |
| 39 | #153 | [EPIC] Reproducible self-hosted `zara-server` container distribution and GHCR release path | - | EPIC container: reproducible zara-server container distribution + GHCR |
| 40 | #151 | [EPIC] Principal-scoped programmable voice commands and real speech regression corpus | - | EPIC container: principal-scoped voice commands + real speech corpus |
| 41 | #150 | [EPIC] Portable semantic intents, multi-turn slot dialogue, and capability/service routing | - | EPIC container: portable semantic intents, slot dialogue, routing |
| 42 | #194 | EPIC — Samsung Galaxy system-assistant, native application integrations, and SmartThings | - | EPIC container: Samsung system-assistant + SmartThings |
| 43 | #321 | [EPIC] Android UI/UX overhaul — symbolic workspace, drawer navigation, Prolog inspector, and built-in themes | - | EPIC container: Android UI/UX overhaul (children #316-#320 carded above) |
| 44 | #399 | [EPIC] Long-lived Zara daemon, ZeroMQ client protocol, multi-user isolation, and Voice replacement | - | EPIC container: daemon/ZMQ/multi-user/voice (older twin #127) |
| 45 | #547 | context: wire provider/model metadata into the model-limit seam (profile is None for glm/z.AI, ollama, anthropic) | bug | context: wire provider/model metadata into the model-limit seam (profile is None for glm/z.AI, ollama, anthropic) — the defect class behind the closed budget bugs #529/#550/#556 |

## P2 backlog (`p2`)

| # | issue | title | bug | reason |
|---|-------|-------|-----|--------|
| 1 | #401 | [P2] ZARA-029 — Optimize warm startup and remove avoidable work from the voice critical path | - | ZARA-029: optimize warm startup / voice critical path |
| 2 | #402 | [P2] ZARA-030 — Add the full-duplex soak, interruption, and latency release gate | - | ZARA-030: full-duplex soak, interruption, latency release gate |
| 3 | #332 | [MACHINE-SPIRIT 1/8] Extraction boundary + pinned Prolog-RLM runtime | - | MACHINE-SPIRIT 1/8: extraction boundary + pinned Prolog-RLM runtime |
| 4 | #331 | [MACHINE-SPIRIT 2/8] Pure symbolic task state machine + finite step protocol | - | MACHINE-SPIRIT 2/8: pure symbolic task state machine |
| 5 | #330 | [MACHINE-SPIRIT 3/8] Validated planning/graph executive on rlm_plan + rlm_graph | - | MACHINE-SPIRIT 3/8: planning/graph executive on rlm_plan+rlm_graph |
| 6 | #329 | [MACHINE-SPIRIT 4/8] Zara capability bridge — Prolog executes task effects through canonical tools | - | MACHINE-SPIRIT 4/8: capability bridge through canonical tools |
| 7 | #328 | [MACHINE-SPIRIT 5/8] TaskRunner executor strategy + one-store persistence/resume | - | MACHINE-SPIRIT 5/8: TaskRunner executor + one-store persistence |
| 8 | #327 | [MACHINE-SPIRIT 6/8] Symbolic context/evidence workspace — the bounded brain | - | MACHINE-SPIRIT 6/8: symbolic context/evidence workspace |
| 9 | #326 | [MACHINE-SPIRIT 7/8] Adversarial, property, and chaos acceptance harness | - | MACHINE-SPIRIT 7/8: adversarial/property/chaos harness |
| 10 | #325 | [MACHINE-SPIRIT 8/8] Finite v0 acceptance, benchmark, and extraction proof | - | MACHINE-SPIRIT 8/8: finite v0 acceptance + extraction proof |
| 11 | #176 | P2 — define Android local/degraded Prolog behavior without duplicating the server assistant | - | P2: Android local/degraded Prolog behavior without server duplication |
| 12 | #175 | P2 — implement Android microphone/wake/manual activation, streamed playback and cross-process barge-in | - | P2: Android mic/wake/manual activation + streamed playback |
| 13 | #177 | P2 — prove programmable user commands have Linux/Android semantic parity and provider-specific execution | - | P2: programmable commands Linux/Android parity |
| 14 | #178 | P2 release gate — adversarial Android lifecycle, security, resource and cross-platform parity matrix | - | P2 release gate: adversarial Android lifecycle/parity matrix |
| 15 | #179 | P2 human release gate — prove Zara Android on a real device with embedded Prolog, live voice and typed actions | - | P2 human release gate: real-device Android with embedded Prolog + voice |
| 16 | #345 | [EPIC] Zara Cognitive Kernel — intent OS, frontier voice parity, and verifiable autonomy | - | EPIC container: cognitive kernel — intent OS, voice parity, autonomy |
| 17 | #347 | [EPIC] Offline-first standalone Android Zara: pure symbolics + optional on-device LLM | - | EPIC container: offline-first standalone Android (symbolics + on-device LLM) |
| 18 | #338 | [EPIC] Epistemic memory — evidence classes, provenance, contradictions, and truth maintenance | - | kernel epic: epistemic memory (evidence, contradictions, TMS) |
| 19 | #337 | [EPIC] Action escrow — proof-gated autonomous side effects | - | kernel epic: action escrow (proof-gated side effects) |
| 20 | #336 | [EPIC] Model-independent Zara identity and graceful intelligence degradation | - | kernel epic: model-independent identity + graceful degradation |
| 21 | #335 | [EPIC] Behavior debugger — causal explanations, conversational policy patches, and replay | - | kernel epic: behavior debugger (causal explanations, replay) |
| 22 | #343 | [EPIC] Universal causal effect journal and cross-capability undo | - | kernel epic: causal effect journal + cross-capability undo |
| 23 | #342 | [EPIC] Branchable reality — hypothetical world state with selective merge | - | kernel epic: branchable reality (hypothetical world state) |
| 24 | #341 | [EPIC] Conversational policy programming — compile spoken rules to verified Prolog policy | - | kernel epic: conversational policy programming → verified Prolog |
| 25 | #340 | [EPIC] Speculative intent branching — defer clarification with bounded hypothesis actors | - | kernel epic: speculative intent branching |
| 26 | #339 | [EPIC] Privacy-preserving ambient perception — ephemeral sensory input to symbolic world facts | - | kernel epic: privacy-preserving ambient perception |
| 27 | #220 | [EPIC] Selectable post-STT transcript normalization backends, including local S1-mini | - | EPIC container: selectable post-STT normalization backends (local S1-mini) |
| 28 | #182 | P2 — define container model/cache/plugin policy and maintained Docker/Podman/Compose deployment examples | - | P2: container model/cache/plugin policy + Compose deployment |
| 29 | #91 | P2 — add an extensible command palette and desktop capability registry | - | P2 desktop: command palette + capability registry |
| 30 | #92 | P2 — add desktop settings and sanitized diagnostics | - | P2 desktop: settings + sanitized diagnostics |
| 31 | #93 | P2 — add an advanced Prolog reasoning inspector | - | P2 desktop: advanced Prolog reasoning inspector |
| 32 | #94 | P2 — unify Zarathushtra Pets with the desktop event stream and tray | - | P2 desktop: unify Zarathushtra Pets with event stream + tray |
| 33 | #95 | P3 — package Zara Desktop and harden platform lifecycle behavior | - | P3 desktop packaging + platform lifecycle (lowest tier) |
| 34 | #56 | Add Local Recall visual-context intent and client adapter | - | local recall visual-context intent + client adapter |
| 35 | #396 | [EPIC] Zara multi-provider support: Prolog-owned model catalog, scoring, and runtime selection | - | multi-provider support (owner typo providor) |
| 36 | #228 | P2 — let the Zara flake consume and configure zara-plugins | - | P2: flake consumes/configures zara-plugins |
| 37 | #229 | P2 — implement plugin download and installation from the zara-plugins registry | - | P2: plugin download/install from zara-plugins registry |
| 38 | #447 | enhancement: split chat history into dedicated Search (icon, Ctrl-F) and History (toggle) buttons; fix literal-text history button | - | enhancement: split chat history into Search (icon, Ctrl-F) and History (toggle) buttons; fix literal-text search |
| 39 | #449 | enhancement: merge the Assistant and Connections menus | - | enhancement: merge the Assistant and Connections menus |
| 40 | #450 | enhancement: skills menu in the desktop showing global and project-level skills | - | enhancement: skills menu in the desktop showing global and project-level skills |
| 41 | #451 | enhancement: more actions on the context + button — load a skill, add project, etc. | - | enhancement: more actions on the context + button — load a skill, add project, etc. |
| 42 | #452 | enhancement: @-invocation for plugins and skills in the composer (e.g. @gpt-plugin) | - | enhancement: @-invocation for plugins and skills in the composer (e.g. @gpt-plugin) |
| 43 | #458 | Android parity for the desktop chat/UI batch (#440-#454) — mirroring contract checklist | - | enhancement: Android parity for the desktop chat/UI batch (#440-#454) — mirroring contract checklist |
| 44 | #499 | Redesign the zara.starintel.actor hub site | - | Redesign the zara.starintel.actor hub site (infra/web work; no release gate) |

## Working on now (`working`)

| # | issue | title | bug | reason |
|---|-------|-------|-----|--------|

## validate (`validate`)

| # | issue | title | bug | reason |
|---|-------|-------|-----|--------|
| 1 | #360 | EPIC — Unified native Copilot, voice-chat continuity, and visual CI | - | epic unified native Copilot — parked in remote validate column pending closure evidence |

## Finished (`finished`)

| # | issue | title | bug | reason |
|---|-------|-------|-----|--------|
| 1 | #624 | bug: runner Install Nix profile conflict breaks every CI job — install-nix-portable.sh must self-heal stale/conflicting default profiles | bug | bug: runner Install Nix profile conflict breaks every CI job — install-nix-portable.sh must self-heal stale/conflicting default profiles |
| 2 | #529 | context: turn-start budget hard-fails while budget is static and byte-inflated (4 dead desktop turns) | bug | context: turn-start budget hard-fails while budget is static and byte-inflated (4 dead desktop turns) |

## summary

| column | cards |
|--------|-------|
| triage | 50 |
| update | 5 |
| p0 | 8 |
| p1 | 45 |
| p2 | 44 |
| working | 0 |
| validate | 1 |
| finished | 2 |

selection: resume `working` head, else first open bug (p0<p1<p2<triage), else tier heads.
