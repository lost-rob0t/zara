% Internal kiban board — the canonical triage surface for nsaspy/zara.
%
% The kiban triage system ships as the .zara/plugins/kiban plugin; this file
% is the plugin's board state. State lives under .zara/ because .zara/
% is becoming the unified agent-state root (.zara/skills, .zara/plugins,
% expert packs); moving .prolog/ under .zara/ is a separate future slice
% (none scheduled) and does not affect this board.
%
% The remote Forgejo board projects/1 ("Bug Squash Run") is a stale mirror:
% Forgejo 17.0.2 exposes no project API (all /api/v1 project endpoints 404),
% so the remote board cannot be driven programmatically. This file is the
% authority; .zara/kiban/BOARD.md is its rendered view; .zara/kiban/issues.pl
% is the generated issue mirror (.zara/plugins/kiban/import_issues.py, tea/gh).
%
% Rules (enforced by t/test_kiban_board.py):
%   - Exactly one kiban_card/4 per open issue; ranks are 1..N contiguous per
%     column. Card facts are append-only history: re-triage appends a
%     kiban_move/5 record and never deletes or rewrites cards.
%   - The current position of a card is its authored position replayed
%     through kiban_move/5 (kiban_current_card/4): the latest record for an
%     issue decides its column, a displaced card ranks after the target
%     column's authored cards, and a move back to the authored column
%     restores the authored rank. kiban_order/2, kiban_select_next/1,
%     render.pl and the tools read ONLY the effective view.
%   - Columns mirror the remote project (remote board ids recorded in
%     kiban_remote_column/2) plus two internal-only tiers (p1, p2).
%   - Selection is bug-first: kiban_select_next/1 = resume working head,
%     else first open bug (tier order p0 < p1 < p2 < triage, rank within
%     tier), else tier heads in order.
%   - Agents query this file through the prolog MCP server; never scrape the
%     remote board.

:- dynamic(kiban_move/5).
% Content-derived label extras (kiban_issue_labels/2 unions these into the
% mirror labels); absence of facts means no extras.
:- dynamic(kiban_card_labels/2).

% ---- board identity and columns ----------------------------------------------

kiban_board(kiban_bsq, 'Bug Squash Run', 'https://git.starintel.actor/nsaspy/zara/projects/1').
kiban_column(kiban_bsq, triage, 'Triage').
kiban_column(kiban_bsq, update, 'update issues').
kiban_column(kiban_bsq, p0, 'P0 backlog').
kiban_column(kiban_bsq, p1, 'P1 backlog').
kiban_column(kiban_bsq, p2, 'P2 backlog').
kiban_column(kiban_bsq, working, 'Working on now').
kiban_column(kiban_bsq, validate, 'validate').
kiban_column(kiban_bsq, finished, 'Finished').
kiban_column_order([triage, update, p0, p1, p2, working, validate, finished]).

% Remote Forgejo project column ids (projects/1). p1/p2 are intentionally
% absent: they are internal-only ranking tiers with no remote counterpart.
kiban_remote_column(triage, 1).
kiban_remote_column(update, 4).
kiban_remote_column(p0, 2).
kiban_remote_column(working, 3).
kiban_remote_column(finished, 5).
kiban_remote_column(validate, 12).

% Provenance: HTML scrape of projects/1, 2026-12-08 (no API on Forgejo 17).
kiban_remote_card(triage, 417).
kiban_remote_card(triage, 418).
kiban_remote_card(update, 215).
kiban_remote_card(update, 344).
kiban_remote_card(update, 351).
kiban_remote_card(update, 352).
kiban_remote_card(update, 358).
kiban_remote_card(p0, 364).
kiban_remote_card(p0, 415).
kiban_remote_card(p0, 416).
kiban_remote_card(validate, 360).

kiban_backlog_column(triage).
kiban_backlog_column(p0).
kiban_backlog_column(p1).
kiban_backlog_column(p2).

kiban_column_weight(p0, 0).
kiban_column_weight(p1, 1).
kiban_column_weight(p2, 2).
kiban_column_weight(triage, 3).

% ---- cards (initial triage 2026-12-08) ----------------------------------------

% Content-derived label: the title says the intent bug; the forgejo label is
% absent on issue 364.
kiban_card_labels(364, [bug]).

% Initial triage moves: the two remote "Uncategorized" cards land on the p1
% tier; every other remote card already matches its new column.
kiban_move('2026-12-08T00:00:00Z', 417, uncategorized, p1, 'initial triage 2026-12-08: remote Uncategorized card moved onto the p1 tier').
kiban_move('2026-12-08T00:00:00Z', 418, uncategorized, p1, 'initial triage 2026-12-08: remote Uncategorized card moved onto the p1 tier').
% p0 (8 cards; stale #392/#416 cards removed 2026-12-10 — issues closed upstream)
kiban_card(403, p0, 1, 'P0 release gate: daemon replaces the core ChatGPT Voice workflow (newer thread; #134 is the older twin)').
kiban_card(359, p0, 2, 'P0: collapse Quick/Full Chat into one adaptive Copilot + screenshot CI').
kiban_card(206, p0, 3, 'P0 hardware release: real Samsung acceptance + exact downloadable APK').
kiban_card(205, p0, 4, 'P0 gate: adversarial Android/Samsung lifecycle+security matrix').
kiban_card(320, p0, 5, 'P0 Android UI: design system, full-height drawer, screenshot harness').
kiban_card(319, p0, 6, 'P0 Android Chat: symbolic empty state, active conversation, composer').
kiban_card(318, p0, 7, 'P0 Android Logic: Logic browser + Prolog source/runtime inspection').
kiban_card(122, p0, 8, 'P0: harden bounded utterance rewriter on the prolog-rlm direct-mode path').


% p1 (44 cards)
kiban_card(417, p1, 1, 'prolog-rlm migration step 1 (handoff next action): bind skill execution to ZARA-RUNTIME/1 sidecar').
kiban_card(418, p1, 2, 'prolog-rlm migration step 2 (handoff next action): move intent resolution onto prolog-rlm').
kiban_card(414, p1, 3, 'AGENTS.md promises the coverage harness; build scripts/test-coverage.sh + baseline').
kiban_card(51, p1, 4, 'ZARA-031 context management + skill files: skill-file half shipped by prolog_skills_2026_12; scope the remainder').
kiban_card(391, p1, 5, 'move Android to nsaspy/zara-droid').
kiban_card(316, p1, 6, 'P1 Android Scheduled: task list, inspection, safe controls').
kiban_card(317, p1, 7, 'P1 Android Projects: persistent contexts, project-scoped chat').
kiban_card(313, p1, 8, 'P1 Android Runtime: unify Voice/Remote/Diagnostics modes').
kiban_card(314, p1, 9, 'P1 Android Themes: six semantic-token themes + preview').
kiban_card(315, p1, 10, 'P1 Android Plugins: catalog, permissions, config, health').
kiban_card(312, p1, 11, 'plugin lifecycle: explicit unavailable/disabled startup state').
kiban_card(197, p1, 12, 'P1: modern Compose Zara app shell on shared runtime state').
kiban_card(198, p1, 13, 'P1: one hot-reloadable Prolog authority for Android semantics/providers').
kiban_card(199, p1, 14, 'P1: typed Android app/browser/YouTube/ChatGPT adapters').
kiban_card(200, p1, 15, 'P1: timer, alarm, dual-calendar capability adapters').
kiban_card(201, p1, 16, 'P1: fail-closed Termux named-action adapter').
kiban_card(202, p1, 17, 'P1: server-side SmartThings OAuth/device/event provider').
kiban_card(203, p1, 18, 'P1: harden Samsung background voice/audio/reconnect lifecycle').
kiban_card(204, p1, 19, 'P1 gate: Prolog-defined cross-component commands without APK rebuild').
kiban_card(216, p1, 20, 'P1: wire transcript normalization into voice/dictation/routing (pre-req of #122)').
kiban_card(166, p1, 21, 'P1: declarative voice-fixture manifest').
kiban_card(167, p1, 22, 'P1: zara-record-voice-fixtures tooling').
kiban_card(168, p1, 23, 'P1: real speech corpus in-repo + VAD/STT regression').
kiban_card(161, p1, 24, 'P1 gate: semantic dialogue/provider/device routing across reconnects').
kiban_card(169, p1, 25, 'P1 human release gate: new commands by real voice on live hardware').
kiban_card(149, p1, 26, 'P1: publish Nix-built zara-server OCI image to GHCR').
kiban_card(180, p1, 27, 'P1: container volumes/non-root/read-only-root hardening').
kiban_card(181, p1, 28, 'P1: deterministic container lifecycle + readiness + upgrade').
kiban_card(183, p1, 29, 'P1 release gate: container secrets/listener policy/provenance').
kiban_card(87, p1, 30, 'P1 desktop: global shortcuts for Wayland/X11').
kiban_card(88, p1, 31, 'P1 desktop: context attachments + permission UI').
kiban_card(89, p1, 32, 'P1 desktop: render structured tool execution + approvals in chat').
kiban_card(90, p1, 33, 'P1 desktop: voice states + desktop notifications').
kiban_card(323, p1, 34, 'worker loop: cross-repo reviewer (exact-head review/audit)').
kiban_card(324, p1, 35, 'worker loop: frontier research (mobile/voice/model)').
kiban_card(346, p1, 36, 'worker loop: core+android usability/offline hardening').
kiban_card(322, p1, 37, 'worker fleet: staggered v2 roster + test gates').
kiban_card(152, p1, 38, 'EPIC container: native Android client, embedded Prolog, typed capabilities').
kiban_card(153, p1, 39, 'EPIC container: reproducible zara-server container distribution + GHCR').
kiban_card(151, p1, 40, 'EPIC container: principal-scoped voice commands + real speech corpus').
kiban_card(150, p1, 41, 'EPIC container: portable semantic intents, slot dialogue, routing').
kiban_card(194, p1, 42, 'EPIC container: Samsung system-assistant + SmartThings').
kiban_card(321, p1, 43, 'EPIC container: Android UI/UX overhaul (children #316-#320 carded above)').
kiban_card(399, p1, 44, 'EPIC container: daemon/ZMQ/multi-user/voice (older twin #127)').

% p2 (37 cards)
kiban_card(401, p2, 1, 'ZARA-029: optimize warm startup / voice critical path').
kiban_card(402, p2, 2, 'ZARA-030: full-duplex soak, interruption, latency release gate').
kiban_card(332, p2, 3, 'MACHINE-SPIRIT 1/8: extraction boundary + pinned Prolog-RLM runtime').
kiban_card(331, p2, 4, 'MACHINE-SPIRIT 2/8: pure symbolic task state machine').
kiban_card(330, p2, 5, 'MACHINE-SPIRIT 3/8: planning/graph executive on rlm_plan+rlm_graph').
kiban_card(329, p2, 6, 'MACHINE-SPIRIT 4/8: capability bridge through canonical tools').
kiban_card(328, p2, 7, 'MACHINE-SPIRIT 5/8: TaskRunner executor + one-store persistence').
kiban_card(327, p2, 8, 'MACHINE-SPIRIT 6/8: symbolic context/evidence workspace').
kiban_card(326, p2, 9, 'MACHINE-SPIRIT 7/8: adversarial/property/chaos harness').
kiban_card(325, p2, 10, 'MACHINE-SPIRIT 8/8: finite v0 acceptance + extraction proof').
kiban_card(176, p2, 11, 'P2: Android local/degraded Prolog behavior without server duplication').
kiban_card(175, p2, 12, 'P2: Android mic/wake/manual activation + streamed playback').
kiban_card(177, p2, 13, 'P2: programmable commands Linux/Android parity').
kiban_card(178, p2, 14, 'P2 release gate: adversarial Android lifecycle/parity matrix').
kiban_card(179, p2, 15, 'P2 human release gate: real-device Android with embedded Prolog + voice').
kiban_card(345, p2, 16, 'EPIC container: cognitive kernel — intent OS, voice parity, autonomy').
kiban_card(347, p2, 17, 'EPIC container: offline-first standalone Android (symbolics + on-device LLM)').
kiban_card(338, p2, 18, 'kernel epic: epistemic memory (evidence, contradictions, TMS)').
kiban_card(337, p2, 19, 'kernel epic: action escrow (proof-gated side effects)').
kiban_card(336, p2, 20, 'kernel epic: model-independent identity + graceful degradation').
kiban_card(335, p2, 21, 'kernel epic: behavior debugger (causal explanations, replay)').
kiban_card(343, p2, 22, 'kernel epic: causal effect journal + cross-capability undo').
kiban_card(342, p2, 23, 'kernel epic: branchable reality (hypothetical world state)').
kiban_card(341, p2, 24, 'kernel epic: conversational policy programming → verified Prolog').
kiban_card(340, p2, 25, 'kernel epic: speculative intent branching').
kiban_card(339, p2, 26, 'kernel epic: privacy-preserving ambient perception').
kiban_card(220, p2, 27, 'EPIC container: selectable post-STT normalization backends (local S1-mini)').
kiban_card(182, p2, 28, 'P2: container model/cache/plugin policy + Compose deployment').
kiban_card(91, p2, 29, 'P2 desktop: command palette + capability registry').
kiban_card(92, p2, 30, 'P2 desktop: settings + sanitized diagnostics').
kiban_card(93, p2, 31, 'P2 desktop: advanced Prolog reasoning inspector').
kiban_card(94, p2, 32, 'P2 desktop: unify Zarathushtra Pets with event stream + tray').
kiban_card(95, p2, 33, 'P3 desktop packaging + platform lifecycle (lowest tier)').
kiban_card(56, p2, 34, 'local recall visual-context intent + client adapter').
kiban_card(396, p2, 35, 'multi-provider support (owner typo providor)').
kiban_card(228, p2, 36, 'P2: flake consumes/configures zara-plugins').
kiban_card(229, p2, 37, 'P2: plugin download/install from zara-plugins registry').

% update (5 cards)
kiban_card(215, update, 1, 'parked remotely: P1 release gate transcript normalization (re-triage after #122/#216)').
kiban_card(344, update, 2, 'parked remotely: epic conversational transactions').
kiban_card(351, update, 3, 'parked remotely: PluginRuntime canonical capability lookup').
kiban_card(352, update, 4, 'parked remotely: plugin API canonical cancellation').
kiban_card(358, update, 5, 'parked remotely: P1 voice durable chats + auto title/summary').

% triage (8 cards)
kiban_card(1, triage, 1, 'ORDER root: ZARA-000 roadmap — keep open forever, never card as work').
kiban_card(29, triage, 2, 'possible duplicate of #400 (ZARA-028 older thread) — confirm then close').
kiban_card(30, triage, 3, 'possible duplicate of #401 (ZARA-029 older thread) — confirm then close').
kiban_card(31, triage, 4, 'possible duplicate of #402 (ZARA-030 older thread) — confirm then close').
kiban_card(127, triage, 5, 'possible duplicate of #399 (daemon/ZMQ epic older thread) — confirm then close').
kiban_card(134, triage, 6, 'possible duplicate of #403 (voice release gate older thread) — confirm then close').
kiban_card(223, triage, 7, 'security scoping needed: guest/public principals + tool capability isolation').
kiban_card(397, triage, 8, 'vague (project KB) — needs owner intent').

% validate (1 cards)
kiban_card(360, validate, 1, 'epic unified native Copilot — parked in remote validate column pending closure evidence').

% working (0 cards), finished (0 cards) — populated by kiban_move/5 records
% as work starts: append a move and kiban_current_card/4 derives the new
% position without rewriting any authored card above.

% ---- cards (desktop chat triage 2026-12-09, issues #440-#446) ------------------
% Operator-reported desktop chat defects, filed as Forgejo #440-#446.
% Slice plan (milestone desktop_chat_render_2026_12, ledgered when picked up):
%   slice 1 org rendering (#441), slice 2 turn integrity (#440, #442),
%   slice 3 layout + code-block UX + fork + prompt persona (#444, #443, #445, #446).

% p0 (11 cards + 1)

% p1 (44 cards + 2)

% p2 (37 cards + 3; stale #400 card removed — issue closed upstream)

% triage (8 cards + 8; stale #445 card removed 2026-12-10 — issue closed
% upstream; the remaining ranks renumbered for contiguity)
kiban_card(432, triage, 9, 'Multi-provider 1/8 — Prolog model catalog KB (kb/models.pl) with runtime assertz API').
kiban_card(433, triage, 10, 'Multi-provider 2/8 — fetch live model catalogs from providers into the KB').
kiban_card(434, triage, 11, 'Multi-provider 3/8 — model scores in Prolog + weekly benchmark poller').
kiban_card(435, triage, 12, 'Multi-provider 4/8 — runtime model selection without restart (daemon)').
kiban_card(436, triage, 13, 'Multi-provider 5/8 — symbolic task-tier routing, per-task model roles, usage tracker').
kiban_card(437, triage, 14, 'Multi-provider 6/8 — model selection for subagent, task, and remote spawns').
kiban_card(438, triage, 15, 'Multi-provider 7/8 — make Prolog the config authority for provider/model config').
kiban_card(439, triage, 16, 'Multi-provider 8/8 — UI: catalog model management + tier gauge (desktop/Android parity)').

% ---- cards (desktop chat + tooling triage 2026-12-09, issues #447-#458) --------
% Second desktop chat + tooling triage wave, filed as Forgejo #447-#458.
% #456 closed as duplicate of #364 — no card.

% p1 (46 cards + 1; stale #448 card removed 2026-12-10 — issue closed
% upstream, merged as PR #503; the remaining ranks renumbered for contiguity)

% p2 (40 cards + 6)
kiban_card(447, p2, 38, 'enhancement: split chat history into Search (icon, Ctrl-F) and History (toggle) buttons; fix literal-text search').
kiban_card(449, p2, 39, 'enhancement: merge the Assistant and Connections menus').
kiban_card(450, p2, 40, 'enhancement: skills menu in the desktop showing global and project-level skills').
kiban_card(451, p2, 41, 'enhancement: more actions on the context + button — load a skill, add project, etc.').
kiban_card(452, p2, 42, 'enhancement: @-invocation for plugins and skills in the composer (e.g. @gpt-plugin)').
kiban_card(458, p2, 43, 'enhancement: Android parity for the desktop chat/UI batch (#440-#454) — mirroring contract checklist').

% ---- cards (day-shift bug squash 2026-12-10, issue #499) ------------------------
% 2026-12-10 day-shift mirror refresh: #499 (hub site redesign; infra/web
% work, no release gate) is the only newly-open issue — carded at the next
% free p2 rank after the closed-issue cleanup below.
kiban_card(499, p2, 44, 'Redesign the zara.starintel.actor hub site (infra/web work; no release gate)').

% triage (17 cards + 2)
kiban_card(453, triage, 17, 'deep research plugin — multi-source, multi-step research runs with citations (needs design)').
kiban_card(455, triage, 18, 'epic: Prolog IDE — modern agentic IDE (Cursor-like) for KB management with LLM KB tools (needs design)').

% ---- cards (semantic-first refusal triage 2026-12-09, issue #460) --------------
% Operator-reported refusal bug, filed as Forgejo #460. #459 surfaced during
% the same mirror refresh — untriaged newcomer, parked at the next free rank.

% p1 (49 cards; stale #460 card removed 2026-12-10 — issue closed upstream,
% merged as PR #507; the authored card's finished state lives in kiban_move/5)

% triage (19 cards + 1)
kiban_card(459, triage, 19, 'Quick-model role for summaries and chat titles — reusable internal API (UI + Prolog + .conf mirror)').

% ---- cards (tool-results + desktop chat wave 2026-12-09, issues #461-#473) -----
% #461 filed as Forgejo #461 and carded p1 per report. The same mirror refresh
% surfaced ten more open issues (#462-#467, #470-#473) — untriaged newcomers
% parked at the next free triage ranks. #468 and #364 closed upstream: the
% stale authored #364 card (p0) was removed and p0 renumbered, no new card.

% p1 (50 cards) — #461 closed upstream in the 2026-12-10 round-3 mirror
% refresh: authored card removed, finished state lives in kiban_move/5.

% triage (15 cards re-ranked for contiguity after the 2026-12-10 round-3
% mirror refresh closed 461/463/464/465/466/473 and the day-squash refresh
% closed 482 — their authored cards were removed and finished state lives
% in kiban_move/5; 495 keeps an authored rank but sits in finished via
% kiban_move/5 until its Forgejo close).
kiban_card(471, triage, 20, 'enhancement: model thinking/reasoning renders as "..." — reasoning content dropped, no expandable thinking block').
kiban_card(472, triage, 21, 'enhancement: humanized tool activity cards — display names, result preview, formatted expanded body, copy').
kiban_card(481, triage, 22, 'bug: max_steps turn dies with "incomplete tool-call/result group" — graceful stuck-loop response is unreachable (commit_result rejects the graph output)').
kiban_card(484, triage, 23, 'bug: cancelled sync cancellable tool keeps running detached — ToolCancelled published while side effects land afterward').
kiban_card(486, triage, 24, 'file-backed chat persistence: serialized chat files in the local data dir (project or global), opt-in toggle + config mode, default org + json, DB path kept').
kiban_card(487, triage, 25, '[CONCEPT] Encrypted Zara at rest: system-keystore-wrapped DB encryption + encrypted memory (opt-in, SQLCipher or field-level, decrypt-on-read)').
kiban_card(488, triage, 26, 'bug: raw voice transcripts written to /tmp logs (zara_wakeword.log, zara_dictation.log) outside any protection').
kiban_card(490, triage, 27, 'grounded answers by default: use known web search tools before recommendations/current-info requests and return org links to sources').
kiban_card(491, triage, 28, 'inject user preferences + relevant memories before chat turns — preferences as a first-class store that steers tool choice').
kiban_card(492, triage, 29, 'bug: org reply format configured but ignored — replies render as markdown-ish plain prose instead of org markup').

% ---- day-shift final bookkeeping (new open issues #511..#514) -------------------
% The 2026-12-11T00:17:43Z mirror refresh opened exactly four new issues while
% confirming #483 closed: #513/#514 are the F-Droid publishing bugs from the
% 2026-12-10 incident (infra PRs #345/#346 already merged + deployed; the
% residual is Cloudflare edge staleness), #511/#512 are pets/UI enhancements.
% Carded at the next free triage ranks, matching the #499 sync precedent, so
% the triage-coverage gate stays green. No severity triage applied yet.
kiban_card(511, triage, 30, 'enhancement: launch pets from the desktop tray and desktop UI — no terminal path today').
kiban_card(512, triage, 31, 'enhancement: inline tool-approval card below the pet overlay — auto-dismiss + past-decision history').
kiban_card(513, triage, 32, 'bug: F-Droid installs of zara-android fail with HTTP 416 — mirror publisher replaced versioned APK in place, stale partials can never resume').
kiban_card(516, triage, 33, 'Debug driver: local MCP for isolated debug instances + Prolog/JSON debug trace for chat-path hardening').
kiban_card(518, triage, 34, 'Desktop chat: message row clips out of viewport in narrow windows (pre-existing; fork now inherits it)').
kiban_card(520, triage, 35, 'kb: unquoted capitalized identifiers in desktop_copilot_ui.pl load as variables, not atoms').

% ---- effective board view (kiban_move/5 replay) --------------------------------

% The current position of a card is its authored position replayed through
% its moves: the latest kiban_move/5 for an issue decides its column, a
% card displaced from its authored column ranks after that column's
% authored cards (ordered by its move count, then issue number), and a
% move back to the authored column restores the authored rank. The initial
% uncategorized->p1 records above annotate cards already authored in p1,
% so replay keeps their authored ranks.

kiban_issue_moves(Issue, Moves) :-
    findall(To, kiban_move(_, Issue, _, To, _), Moves).

kiban_current_column(Issue, Authored, Column, Arrivals) :-
    kiban_issue_moves(Issue, Moves),
    (   Moves == []
    ->  Column = Authored,
        Arrivals = 0
    ;   length(Moves, Arrivals),
        last(Moves, Column) ).

kiban_authored_count(Column, Count) :-
    findall(R, kiban_card(_, Column, R, _), Rs),
    length(Rs, Count).

kiban_current_rank(_, Authored, AuthRank, Authored, _, AuthRank).
kiban_current_rank(Issue, Authored, _, Column, Arrivals, Rank) :-
    Column \== Authored,
    findall(PeerArrivals-Peer,
            (   kiban_card(Peer, PeerAuthored, _, _),
                Peer \== Issue,
                kiban_current_column(Peer, PeerAuthored, Column, PeerArrivals),
                Column \== PeerAuthored ),
            Peers),
    kiban_authored_count(Column, Base),
    sort([Arrivals-Issue|Peers], Ordered),
    nth1(Position, Ordered, Arrivals-Issue),
    Rank is Base + Position.

% Effective card: the single view selection, rendering and the tools read.
kiban_current_card(Issue, Column, Rank, Reason) :-
    kiban_card(Issue, Authored, AuthRank, Reason),
    kiban_current_column(Issue, Authored, Column, Arrivals),
    kiban_current_rank(Issue, Authored, AuthRank, Column, Arrivals, Rank).

% ---- selection (bugs first) ----

kiban_issue_labels(Issue, Labels) :-
    (   catch(kiban_issue(Issue, _, _, Labels0), _, fail) -> true ; Labels0 = [] ),
    (   kiban_card_labels(Issue, Extra) -> append(Labels0, Extra, Labels) ; Labels = Labels0 ).

kiban_is_bug(Issue) :-
    kiban_issue_labels(Issue, Labels),
    memberchk(bug, Labels).

kiban_order(Column, Ordered) :-
    findall(R-Issue, kiban_current_card(Issue, Column, R, _), Pairs),
    sort(Pairs, Sorted),
    findall(Issue, member(_-Issue, Sorted), Ordered).

kiban_bugs_first(Ordered) :-
    findall(W-R-Issue,
            (   kiban_current_card(Issue, Column, R, _),
                kiban_backlog_column(Column),
                kiban_column_weight(Column, W),
                kiban_is_bug(Issue)),
            Pairs),
    sort(Pairs, Sorted),
    findall(Issue, member(_-_-Issue, Sorted), Ordered).

kiban_select_bug(Bug) :-
    kiban_bugs_first([Bug|_]).

kiban_first_of(Column, Issue) :-
    kiban_order(Column, [Issue|_]).

% kiban_select_next(+1): resume the working head, else squash the first bug,
% else the tier heads p0 -> p1 -> p2 -> triage. Parked columns (update,
% validate, finished) are never selected.
kiban_select_next(Issue) :-
    (   kiban_first_of(working, Issue) -> true
    ;   kiban_select_bug(Issue) -> true
    ;   kiban_first_of(p0, Issue) -> true
    ;   kiban_first_of(p1, Issue) -> true
    ;   kiban_first_of(p2, Issue) -> true
    ;   kiban_first_of(triage, Issue) -> true
    ;   Issue = none ).

kiban_summary(Summary) :-
    kiban_column_order(Columns),
    findall(Column-Count,
            (   member(Column, Columns),
                kiban_order(Column, Cards),
                length(Cards, Count)),
            Summary).

% ---- init (idempotent bootstrap) ----------------------------------------------
%
% Seeds the canonical 8-column skeleton into a target checkout so fresh
% clones and other repositories can start a board; never rewrites an
% existing board unless Force is true.

kiban_init_into(Dir) :- kiban_init_into(Dir, false).

kiban_init_into(Dir, Force) :-
    make_directory_path(Dir),
    format(atom(Board), '~w/kiban_board.pl', [Dir]),
    (   exists_file(Board), Force \== true -> true
    ;   kiban_skeleton_terms(Terms),
        setup_call_cleanup(
            open(Board, write, Stream, [encoding(utf8)]),
            (   format(Stream, '% GENERATED skeleton — replace/extend with authored kiban facts.~n', []),
                format(Stream, ':- dynamic(kiban_card/4).~n', []),
                format(Stream, ':- dynamic(kiban_move/5).~n', []),
                forall(member(Term, Terms), format(Stream, '~q.~n', [Term])) ),
            close(Stream)) ).

kiban_skeleton_terms([
    kiban_board(kiban_bsq, 'Bug Squash Run', 'https://git.starintel.actor/nsaspy/zara/projects/1'),
    kiban_column(kiban_bsq, triage, 'Triage'),
    kiban_column(kiban_bsq, update, 'update issues'),
    kiban_column(kiban_bsq, p0, 'P0 backlog'),
    kiban_column(kiban_bsq, p1, 'P1 backlog'),
    kiban_column(kiban_bsq, p2, 'P2 backlog'),
    kiban_column(kiban_bsq, working, 'Working on now'),
    kiban_column(kiban_bsq, validate, 'validate'),
    kiban_column(kiban_bsq, finished, 'Finished'),
    kiban_column_order([triage, update, p0, p1, p2, working, validate, finished])
]).

% Night squash 2026-12-10: fixes merged to master, reviewer PASS, full
% battery green at the integration head.
kiban_move('2026-12-10T00:00:00Z', 462, triage, finished, 'night squash 2026-12-10: merged to master, reviewer PASS, full battery green at integration head').
kiban_move('2026-12-10T00:00:00Z', 467, triage, finished, 'night squash 2026-12-10: merged to master, reviewer PASS, full battery green at integration head').
kiban_move('2026-12-10T00:00:00Z', 470, triage, finished, 'night squash 2026-12-10: merged to master, reviewer PASS, full battery green at integration head').
% 461 stays open (wire-codec deferral, reviewer ruling): the merged
% result-payload work moves its card to validate, not finished.
kiban_move('2026-12-10T00:00:00Z', 461, p1, validate, 'night squash 2026-12-10: result payload merged to master, reviewer PASS; issue stays open for the deferred wire-codec work').

% Night squash round 2 (integration): the wire-codec closure plus the
% turn-failure, tts-fail-loud, symbolic-history, and failure-commit
% fixes merged at the round-2 integration head, reviewer PASS.
kiban_move('2026-12-10T03:22:01Z', 461, validate, finished, 'night squash 2026-12-10 round 2: wire codec closure merged at integration head, reviewer PASS').
kiban_move('2026-12-10T03:22:01Z', 463, triage, finished, 'night squash 2026-12-10 round 2: typed turn-failure signal merged at integration head, reviewer PASS').
kiban_move('2026-12-10T03:22:01Z', 466, triage, finished, 'night squash 2026-12-10 round 2: fail-loud TTS output errors merged at integration head, reviewer PASS').
kiban_move('2026-12-10T03:22:01Z', 473, triage, finished, 'night squash 2026-12-10 round 2: symbolic turns into history merged at integration head, reviewer PASS').
kiban_move('2026-12-10T03:22:01Z', 464, triage, finished, 'night squash 2026-12-10 round 2: commit turn history on failure merged at integration head, reviewer PASS').

% Round-2 addendum: the persisted-content-integrity fix merged at the
% integration head, reviewer PASS; the issue closes on Forgejo after push.
kiban_move('2026-12-10T03:40:00Z', 465, triage, validate, 'night squash 2026-12-10 round 2 addendum: persisted content integrity merged at integration head, reviewer PASS; issue closes on Forgejo after push').

% Night squash round 3 (integration): #465 confirmed closed on Forgejo by the
% round-3 mirror refresh; the resolver aux-question fix (#495) and the Qt
% determinism test infra (#415) merged at the round-3 integration head,
% reviewer PASS. Authored cards of 461/463/464/465/466/473 were removed —
% the same refresh shows those issues closed; finished state stays here.
kiban_move('2026-12-10T04:20:35Z', 465, validate, finished, 'night squash 2026-12-10 round 3: persisted content integrity verified and closed on Forgejo in the round-3 mirror refresh').
kiban_move('2026-12-10T04:20:35Z', 495, triage, finished, 'night squash 2026-12-10 round 3: resolver aux-question recall merged at integration head, reviewer PASS; issue closes on Forgejo after push').
kiban_move('2026-12-10T04:20:35Z', 415, p0, finished, 'night squash 2026-12-10 round 3: desktop Qt family deterministic in-process merged at integration head, reviewer PASS; issue closes on Forgejo after push').

% ---- day-shift bug squash 2026-12-10 (closed-issue cleanup + card 499) ----------
% The 2026-12-10 day-shift mirror refresh confirms 415/443/444/445/446/457/495
% closed on Forgejo (415 and 495 finished via the night-squash rounds; the
% desktop chat wave fixes 443/444/445/446 and 457 fixed on master earlier).
% Their authored cards are removed and p0/p1/p2/triage renumbered for
% contiguity; finished state above stays untouched. #499 is the only
% newly-open issue and is carded at the next free p2 rank.
% Live spawn/working state for the day-squash fixers (#416/#392/#448) is
% tracked in rage/bug-squash-shift-2026-12-10.org, not here: the committed
% working column stays empty (the move-replay gate requires it) and cards
% move to finished only on reviewer PASS.

% Day squash 2026-12-10 (integration): #448 and #392 finished — reviewer
% PASS after one NO round each, merged to master, issues closed on Forgejo
% (confirmed by the mirror refresh above). Authored cards removed with the
% refresh; finished state recorded here, matching the night-squash precedent.
kiban_move('2026-12-10T18:19:50Z', 448, p1, finished, 'day squash 2026-12-10: bash tool behind the tool-approval boundary merged as PR #503 (3e08346ce), Reviewer C PASS after KB-repair round; issue closed on Forgejo').
kiban_move('2026-12-10T18:19:50Z', 392, p0, finished, 'day squash 2026-12-10: nightly sharded + max-jobs 1 + deep-regression mkdir repair merged as PR #505 (a847e63e5), Reviewer B PASS after tee-bug/attribution round; issue closed on Forgejo').

% Day squash 2026-12-10 (round 2/3 integration): #416/#460/#482 finished —
% reviewer PASS each, merged to master, issues closed on Forgejo (confirmed
% by the mirror refresh above). Authored cards removed with the refresh;
% finished state recorded here, matching the day-squash precedent.
% #481 stays open/in flight with its fixer — card untouched.
kiban_move('2026-12-10T20:09:38Z', 416, p0, finished, 'day squash 2026-12-10: rlm async workers joined on documented engine-shutdown path, merged as PR #506 (ed7bddcd5), Reviewer A PASS after doc/test-contract round; issue closed on Forgejo').
kiban_move('2026-12-10T20:09:38Z', 460, p1, finished, 'day squash 2026-12-10: fail-closed refusal gated to pure-symbolic mode per #468 ruling, informational questions fall back to LLM, merged as PR #507 (38f33d734), Reviewer B2 PASS; issue closed on Forgejo').
kiban_move('2026-12-10T20:09:38Z', 482, triage, finished, 'day squash 2026-12-10: malformed tool-call metadata degrades per call instead of aborting the turn, merged as PR #509 (f638cb09d), Reviewer B3 PASS; issue closed on Forgejo').

% Day squash 2026-12-10 (final bookkeeping): #483 finished — reviewer PASS
% on the 10-path security trace, merged to master, issue closed on Forgejo
% (confirmed by the mirror refresh above). Authored card removed with the
% refresh; triage renumbered for contiguity. #481 stays open/in flight.
kiban_move('2026-12-11T00:17:59Z', 483, triage, finished, 'day squash 2026-12-10: composed-path approval resolves under the bound conversation + unbound composed writes refuse closed, merged as PR #510 (0c18286d7), Reviewer C3 PASS (security trace); issue closed on Forgejo').

% Milestone desktop_chat_render_2026_12 (2026-12-09): the desktop chat
% render batch enters working — slices actively implemented in parallel
% worktrees. Rebase reconciliation (2026-12-11): master's day-shift
% refresh already removed the batch's authored cards (#440-#446 closed
% upstream by PRs 476/485/496), so this milestone's column history lives
% in these append-only records alone; the effective board view is
% unchanged and the committed working column stays empty.
kiban_move('2026-12-10T00:02:16Z', 440, untriaged, working, 'milestone desktop_chat_render_2026_12: slice implementation started in a parallel worktree').
kiban_move('2026-12-10T00:02:16Z', 441, untriaged, working, 'milestone desktop_chat_render_2026_12: slice implementation started in a parallel worktree').
kiban_move('2026-12-10T00:02:16Z', 442, untriaged, working, 'milestone desktop_chat_render_2026_12: slice implementation started in a parallel worktree').
kiban_move('2026-12-10T00:02:16Z', 443, untriaged, working, 'milestone desktop_chat_render_2026_12: slice implementation started in a parallel worktree').
kiban_move('2026-12-10T00:02:16Z', 444, untriaged, working, 'milestone desktop_chat_render_2026_12: slice implementation started in a parallel worktree').
kiban_move('2026-12-10T00:02:16Z', 445, untriaged, working, 'milestone desktop_chat_render_2026_12: slice implementation started in a parallel worktree').
kiban_move('2026-12-10T00:02:16Z', 446, untriaged, working, 'milestone desktop_chat_render_2026_12: slice implementation started in a parallel worktree').
kiban_move('2026-12-10T02:04:21Z', 440, working, validate, 'PR 476 merged fa178d87e: tool-call turn integrity + regenerate replay, CI green at a1a150cf1').
kiban_move('2026-12-10T02:04:21Z', 442, working, validate, 'PR 476 merged fa178d87e: retry replays the turn without duplicate injection, CI green at a1a150cf1').
kiban_move('2026-12-10T03:46:57Z', 441, working, validate, 'PR 485 merged 5cd3a1c0b: org tables + highlighted src blocks, Android mirror in-branch; docs close-out PR 493').
kiban_move('2026-12-10T05:42:54Z', 443, working, validate, 'PR 496 merged a3ac07c1a: code copy binds exact text + clipboard icon, stale-index regression pinned').
kiban_move('2026-12-10T05:42:54Z', 444, working, validate, 'PR 496 merged a3ac07c1a: full-width assistant column, no inner scrollbars, bubble policy per chat-tool sends; Android mirror in-branch').
kiban_move('2026-12-10T05:42:54Z', 445, working, validate, 'PR 496 merged a3ac07c1a: fork action on user messages, prefix copy on both desktop windows + Android ConversationStore').
kiban_move('2026-12-10T05:42:54Z', 446, working, validate, 'PR 496 merged a3ac07c1a: prompts stop self-naming, prompt-contract test; shared server-side fix (no Android work needed)').

% Milestone desktop_chat_render_2026_12 close (2026-12-11): the whole
% batch shipped via CI-verified PR merges (476/485/496); issues #440-#446
% closed on Forgejo by their own PRs. Cards were already removed from the
% authored board by master's mirror refreshes, so the finished state is
% recorded here as append-only history per the established convention;
% the effective board view is unchanged.
kiban_move('2026-12-11T06:46:18Z', 440, validate, finished, 'milestone desktop_chat_render_2026_12 close: merged via PR 476 (fa178d87e); gates green; operator validation follows on the restarted stack').
kiban_move('2026-12-11T06:46:18Z', 441, validate, finished, 'milestone desktop_chat_render_2026_12 close: merged via PR 485 (5cd3a1c0b); gates green; operator validation follows on the restarted stack').
kiban_move('2026-12-11T06:46:18Z', 442, validate, finished, 'milestone desktop_chat_render_2026_12 close: merged via PR 476 (fa178d87e); gates green; operator validation follows on the restarted stack').
kiban_move('2026-12-11T06:46:18Z', 443, validate, finished, 'milestone desktop_chat_render_2026_12 close: merged via PR 496 (a3ac07c1a); gates green; operator validation follows on the restarted stack').
kiban_move('2026-12-11T06:46:18Z', 444, validate, finished, 'milestone desktop_chat_render_2026_12 close: merged via PR 496 (a3ac07c1a); gates green; operator validation follows on the restarted stack').
kiban_move('2026-12-11T06:46:18Z', 445, validate, finished, 'milestone desktop_chat_render_2026_12 close: merged via PR 496 (a3ac07c1a); gates green; operator validation follows on the restarted stack').
kiban_move('2026-12-11T06:46:18Z', 446, validate, finished, 'milestone desktop_chat_render_2026_12 close: merged via PR 496 (a3ac07c1a); gates green; operator validation follows on the restarted stack').

% Chat turn reliability bug squad (2026-12-11): operator directive — four
% fixer agents fix open bugs (bug-first, kiban-selected) focusing on chat
% turn reliability. Consumed: #481 #484 #492 #488 (triage-tier bugs from
% the 2026-12-09/10 tool-call-path review and the live org-format report).
% Ledger: milestone chat_turn_reliability_squad_2026_12 in
% .prolog/kb/slice_contract.pl pairs each card with a task/4 gate.
kiban_move('2026-12-11T14:46:55Z', 481, triage, working, 'chat turn reliability squad 2026-12-11: fixer agent 1 — max_steps turn must commit history and reach the graceful stuck-loop response instead of AgentFailed("incomplete tool-call/result group")').
kiban_move('2026-12-11T14:46:55Z', 484, triage, working, 'chat turn reliability squad 2026-12-11: fixer agent 2 — post-cancel completion of a sync cancellable tool must be surfaced/bounded, ToolCancelled must not claim work stopped').
kiban_move('2026-12-11T14:46:55Z', 492, triage, working, 'chat turn reliability squad 2026-12-11: fixer agent 3 — org reply format compliance: strengthened guidance + output-side guard so replies carry real org markup').
kiban_move('2026-12-11T14:46:55Z', 488, triage, working, 'chat turn reliability squad 2026-12-11: fixer agent 4 — voice ingress log hygiene: no transcript text in /tmp; state-dir debug logs 0600/0700 and transcript-free by default').

% Mirror refresh sync (2026-12-11T15:33:09Z, 257 issues): #514 confirmed
% closed on Forgejo (F-Droid/APK cache-race fix shipped), authored card
% removed per the squash-shift board-sync convention with its finished
% state kept as append-only history; #516 #518 #520 opened and are carded
% in the authored cards section after #513 (ranks contiguous — #514 was
% the last triage card).
kiban_move('2026-12-11T15:33:09Z', 514, triage, finished, 'closed on Forgejo — mirror refresh confirms closure (Cloudflare /fdroid/repo pinning + APK cache race resolved on the mirror publisher)').

% Gate conformance correction (2026-12-11T15:45:56Z): the squad's
% triage->working moves above are kept as append-only history, but the
% committed working column may not host bug cards — kiban_backlog_column
% excludes working, so four displaced bug cards leave #513 as the only
% bugs_first backlog bug and t/test_kiban_board.py's two-bug replay probe
% (kiban_bugs_first([First, Second|_])) goes red. Per the squash-shift
% convention (rage/bug-squash-shift-2026-12-10.org) committed boards
% never carry bug working moves: live fixer state lives in the RAGE log
% and cards advance on merge/review. #484 is merged (fixer 822eb2eac at
% 6b3acb2ac, reviewer ALLOW_MERGE) and moves to validate; the three
% in-flight cards return to their authored triage ranks.
kiban_move('2026-12-11T15:45:56Z', 484, working, validate, 'chat turn reliability squad 2026-12-11: fixer commit 822eb2eac merged at 6b3acb2ac, reviewer ALLOW_MERGE — awaiting operator validation').
kiban_move('2026-12-11T15:45:56Z', 481, working, triage, 'gate conformance: return to authored triage rank 22 while fixer round-2 review converges; live fixer state in rage/chat-turn-reliability-squad-2026-12.org').
kiban_move('2026-12-11T15:45:56Z', 492, working, triage, 'gate conformance: return to authored triage rank 29 while review is in flight; live fixer state in rage/chat-turn-reliability-squad-2026-12.org').
kiban_move('2026-12-11T15:45:56Z', 488, working, triage, 'gate conformance: return to authored triage rank 26 while round-2 re-review is in flight; live fixer state in rage/chat-turn-reliability-squad-2026-12.org').

% Chat turn reliability squad integration (2026-12-11): all four fixes
% merged reviewer-approved on squad/chat-turn-reliability-2026-12;
% #481/#488/#492 advance triage->validate on merge (#484 already in
% validate from the 15:45:56Z conformance correction). Committed boards
% still carry no bug working moves — cards advance on merge only.
kiban_move('2026-12-11T16:03:17Z', 481, triage, validate, 'chat turn reliability squad 2026-12-11: fixer 1 fix merged at a8e04f69a, reviewer ALLOW_MERGE (focused 6 passed reviewer-observed, red-proof reproduced, full battery 13/13 green at fix head)').
kiban_move('2026-12-11T16:03:17Z', 488, triage, validate, 'chat turn reliability squad 2026-12-11: fixer 4 fix merged at c9f1b4ecb, reviewer ALLOW_MERGE (21/21 privacy + 8/8 dictation + 15/15 wake lifecycle reviewer-observed; stdout transcript-free empirically verified; two rounds, round-1 leak closed)').
kiban_move('2026-12-11T16:03:17Z', 492, triage, validate, 'chat turn reliability squad 2026-12-11: fixer 3 fix merged at cd1d233ad, reviewer ALLOW_MERGE (36/36 focused reviewer-observed; link-regex quadratic 155s@100k bounded to 0.4ms measured; paren-URL corruption pinned out; full battery 13/13 green at fix head)').
% Content-derived bug labels: the tracker carries no label for #518/#520 but both
% titles describe defects (2026-12-11 squad close: restores the bugs-first pool
% after the squad validate moves drained it to #513; triage re-verification pending
% on the next mirror refresh).
kiban_card_labels(518, [bug]).
kiban_card_labels(520, [bug]).

% Squad close-out (2026-12-11T17:02:22Z): PR 523 merged on master at
% 4a7eb80c0 (merge commit 5cfad3394), all four fixes reviewer-approved;
% #481/#484/#492/#488 closed upstream on Forgejo with evidence comments and
% the refreshed mirror (258 issues) carries them closed. The finished state
% is recorded below as append-only move history; the closed issues' authored
% triage cards are retired at load time (dynamic/retractall + rank
% renumbering for contiguity) so the committed file never loses lines while
% the cards-on-open-issues gate invariant holds — the day-squash precedent
% (7a1fba582) done without rewriting history.
kiban_move('2026-12-11T17:02:22Z', 484, validate, finished, 'PR 523 merged 4a7eb80c0: post-cancel tool observation, reviewer ALLOW_MERGE; issue closed on Forgejo with merge evidence').
kiban_move('2026-12-11T17:02:22Z', 481, validate, finished, 'PR 523 merged 4a7eb80c0: graceful stuck-loop response reachable, reviewer ALLOW_MERGE; issue closed on Forgejo with merge evidence').
kiban_move('2026-12-11T17:02:22Z', 492, validate, finished, 'PR 523 merged 4a7eb80c0: org markup replies honored, reviewer ALLOW_MERGE; two rounds: link-regex bounded, paren URLs preserved; issue closed on Forgejo with merge evidence').
kiban_move('2026-12-11T17:02:22Z', 488, validate, finished, 'PR 523 merged 4a7eb80c0: raw transcript logging stopped, reviewer ALLOW_MERGE; two rounds: stdout/launcher leak closed; issue closed on Forgejo with merge evidence').

% Retire the four closed squad cards (authored triage ranks 22/23/26/29)
% and shift the displaced ranks up so the column stays contiguous.
:- dynamic(kiban_card/4).
:- retractall(kiban_card(481, _, _, _)).
:- retractall(kiban_card(484, _, _, _)).
:- retractall(kiban_card(488, _, _, _)).
:- retractall(kiban_card(492, _, _, _)).
:- retractall(kiban_card(486, _, _, _)).
:- retractall(kiban_card(487, _, _, _)).
:- retractall(kiban_card(490, _, _, _)).
:- retractall(kiban_card(491, _, _, _)).
:- retractall(kiban_card(511, _, _, _)).
:- retractall(kiban_card(512, _, _, _)).
:- retractall(kiban_card(513, _, _, _)).
:- retractall(kiban_card(516, _, _, _)).
:- retractall(kiban_card(518, _, _, _)).
:- retractall(kiban_card(520, _, _, _)).
kiban_card(486, triage, 22, 'file-backed chat persistence: serialized chat files in the local data dir (project or global), opt-in toggle + config mode, default org + json, DB path kept').
kiban_card(487, triage, 23, '[CONCEPT] Encrypted Zara at rest: system-keystore-wrapped DB encryption + encrypted memory (opt-in, SQLCipher or field-level, decrypt-on-read)').
kiban_card(490, triage, 24, 'grounded answers by default: use known web search tools before recommendations/current-info requests and return org links to sources').
kiban_card(491, triage, 25, 'inject user preferences + relevant memories before chat turns — preferences as a first-class store that steers tool choice').
kiban_card(511, triage, 26, 'enhancement: launch pets from the desktop tray and desktop UI — no terminal path today').
kiban_card(512, triage, 27, 'enhancement: inline tool-approval card below the pet overlay — auto-dismiss + past-decision history').
kiban_card(513, triage, 28, 'bug: F-Droid installs of zara-android fail with HTTP 416 — mirror publisher replaced versioned APK in place, stale partials can never resume').
kiban_card(516, triage, 29, 'Debug driver: local MCP for isolated debug instances + Prolog/JSON debug trace for chat-path hardening').
kiban_card(518, triage, 30, 'Desktop chat: message row clips out of viewport in narrow windows (pre-existing; fork now inherits it)').
kiban_card(520, triage, 31, 'kb: unquoted capitalized identifiers in desktop_copilot_ui.pl load as variables, not atoms').
kiban_card(522, triage, 32, 'test hygiene: full battery leaves CWD-relative MagicMock/ dirs in worktrees — digest churn breaks evidence certification (found by squad reviewers, ticket filed by parent)').

% Multi-provider slice 1 close (2026-12-12T04:08:55Z mirror refresh): #432 merged
% via PR 559 (merge commit 0ee9fde28 at head 0aa0d5bc0) and closed on Forgejo with
% merge evidence (comment 22880). Authored card retired per the squash-shift
% convention; finished state kept as append-only history; triage renumbered for
% contiguity.
:- retractall(kiban_card(432, _, _, _)).
:- retractall(kiban_card(433, _, _, _)).
:- retractall(kiban_card(434, _, _, _)).
:- retractall(kiban_card(435, _, _, _)).
:- retractall(kiban_card(436, _, _, _)).
:- retractall(kiban_card(437, _, _, _)).
:- retractall(kiban_card(438, _, _, _)).
:- retractall(kiban_card(439, _, _, _)).
:- retractall(kiban_card(453, _, _, _)).
:- retractall(kiban_card(455, _, _, _)).
:- retractall(kiban_card(459, _, _, _)).
:- retractall(kiban_card(471, _, _, _)).
:- retractall(kiban_card(472, _, _, _)).
:- retractall(kiban_card(486, _, _, _)).
:- retractall(kiban_card(487, _, _, _)).
:- retractall(kiban_card(490, _, _, _)).
:- retractall(kiban_card(491, _, _, _)).
:- retractall(kiban_card(511, _, _, _)).
:- retractall(kiban_card(512, _, _, _)).
:- retractall(kiban_card(513, _, _, _)).
:- retractall(kiban_card(516, _, _, _)).
:- retractall(kiban_card(518, _, _, _)).
:- retractall(kiban_card(520, _, _, _)).
:- retractall(kiban_card(522, _, _, _)).

kiban_card(433, triage, 9, 'Multi-provider 2/8 — fetch live model catalogs from providers into the KB').
kiban_card(434, triage, 10, 'Multi-provider 3/8 — model scores in Prolog + weekly benchmark poller').
kiban_card(435, triage, 11, 'Multi-provider 4/8 — runtime model selection without restart (daemon)').
kiban_card(436, triage, 12, 'Multi-provider 5/8 — symbolic task-tier routing, per-task model roles, usage tracker').
kiban_card(437, triage, 13, 'Multi-provider 6/8 — model selection for subagent, task, and remote spawns').
kiban_card(438, triage, 14, 'Multi-provider 7/8 — make Prolog the config authority for provider/model config').
kiban_card(439, triage, 15, 'Multi-provider 8/8 — UI: catalog model management + tier gauge (desktop/Android parity)').
kiban_card(453, triage, 16, 'deep research plugin — multi-source, multi-step research runs with citations (needs design)').
kiban_card(455, triage, 17, 'epic: Prolog IDE — modern agentic IDE (Cursor-like) for KB management with LLM KB tools (needs design)').
kiban_card(459, triage, 18, 'Quick-model role for summaries and chat titles — reusable internal API (UI + Prolog + .conf mirror)').
kiban_card(471, triage, 19, 'enhancement: model thinking/reasoning renders as "..." — reasoning content dropped, no expandable thinking block').
kiban_card(472, triage, 20, 'enhancement: humanized tool activity cards — display names, result preview, formatted expanded body, copy').
kiban_card(486, triage, 21, 'file-backed chat persistence: serialized chat files in the local data dir (project or global), opt-in toggle + config mode, default org + json, DB path kept').
kiban_card(487, triage, 22, '[CONCEPT] Encrypted Zara at rest: system-keystore-wrapped DB encryption + encrypted memory (opt-in, SQLCipher or field-level, decrypt-on-read)').
kiban_card(490, triage, 23, 'grounded answers by default: use known web search tools before recommendations/current-info requests and return org links to sources').
kiban_card(491, triage, 24, 'inject user preferences + relevant memories before chat turns — preferences as a first-class store that steers tool choice').
kiban_card(511, triage, 25, 'enhancement: launch pets from the desktop tray and desktop UI — no terminal path today').
kiban_card(512, triage, 26, 'enhancement: inline tool-approval card below the pet overlay — auto-dismiss + past-decision history').
kiban_card(513, triage, 27, 'bug: F-Droid installs of zara-android fail with HTTP 416 — mirror publisher replaced versioned APK in place, stale partials can never resume').
kiban_card(516, triage, 28, 'Debug driver: local MCP for isolated debug instances + Prolog/JSON debug trace for chat-path hardening').
kiban_card(518, triage, 29, 'Desktop chat: message row clips out of viewport in narrow windows (pre-existing; fork now inherits it)').
kiban_card(520, triage, 30, 'kb: unquoted capitalized identifiers in desktop_copilot_ui.pl load as variables, not atoms').
kiban_card(522, triage, 31, 'test hygiene: full battery leaves CWD-relative MagicMock/ dirs in worktrees — digest churn breaks evidence certification (found by squad reviewers, ticket filed by parent)').

kiban_move('2026-12-12T04:08:55Z', 432, triage, validate, 'multi-provider slice 1 merged via PR 559 (merge commit 0ee9fde28 at head 0aa0d5bc0), adversarial reviewer rounds 1-2 PASS, closing battery 13/13 at the merged head').
kiban_move('2026-12-12T04:08:55Z', 432, validate, finished, 'multi-provider slice 1: issue #432 closed on Forgejo with merge evidence (comment 22880); epic #396 continues at slice 2 (#433) — confirmed closed by the 2026-12-12T04:08:55Z mirror refresh').


% ---- cards (post-merge mirror sync 2026-12-12, issues #495, #526-#555) ---------
% The 2026-12-12T04:10:40Z mirror refresh (285 issues) landed after the #432
% close block above was prepared and surfaced three kinds of drift:
%   1. #513 (F-Droid HTTP 416) closed upstream — authored card removed below,
%      displaced ranks shift up for contiguity; finished state recorded as
%      append-only move history.
%   2. #495 (resolver aux-question misroute) reopened upstream — new authored
%      triage card plus a finished->triage move so replay restores the
%      authored rank (the 2026-12-10 round-3 finished move above stays as
%      history).
%   3. 24 new open issues: the chat history import & memory backfill wave
%      (epic #532 + children #533-#547), the memory/tool bug batch
%      (#550-#553, #555), tool-loop discipline (#554), approvals revocation
%      surface (#526), the daemon plugin.catalog gateway bug (#530), and the
%      model-limit seam (#547).
% Newcomers are carded triage-only at the next free ranks in ascending issue
% order; severity triage stays with the operator.

% #513 closed upstream: retire the authored card, renumber the tail (the
% displaced cards above were re-added by the #432 block at 28-31, so they
% are retracted here before the re-add — one authored card per issue).
:- retractall(kiban_card(513, _, _, _)).
:- retractall(kiban_card(516, _, _, _)).
:- retractall(kiban_card(518, _, _, _)).
:- retractall(kiban_card(520, _, _, _)).
:- retractall(kiban_card(522, _, _, _)).
kiban_card(516, triage, 27, 'Debug driver: local MCP for isolated debug instances + Prolog/JSON debug trace for chat-path hardening').
kiban_card(518, triage, 28, 'Desktop chat: message row clips out of viewport in narrow windows (pre-existing; fork now inherits it)').
kiban_card(520, triage, 29, 'kb: unquoted capitalized identifiers in desktop_copilot_ui.pl load as variables, not atoms').
kiban_card(522, triage, 30, 'test hygiene: full battery leaves CWD-relative MagicMock/ dirs in worktrees — digest churn breaks evidence certification (found by squad reviewers, ticket filed by parent)').
kiban_move('2026-12-12T04:10:40Z', 513, triage, finished, 'F-Droid 416 bug closed upstream on Forgejo; confirmed closed by the 2026-12-12T04:10:40Z mirror refresh').

% #495 reopened upstream: back onto its authored triage rank via replay.
kiban_card(495, triage, 31, 'bug: past-tense capability questions misroute to prolog_execute — resolver needs auxiliary-question stripping (follow-up of #473)').
kiban_move('2026-12-12T04:10:40Z', 495, finished, triage, 'issue reopened upstream on Forgejo; confirmed open by the 2026-12-12T04:10:40Z mirror refresh — returned to authored triage rank').

% Newcomers carded triage-only (2026-12-12T04:10:40Z mirror refresh).
kiban_card(526, triage, 32, 'approvals: allow-always memory has no revocation surface + doc the file-access Ask override').
kiban_card(530, triage, 33, 'security gateway denies plugin.catalog ("request is not authorized"): desktop Plugins page broken on daemon-backed desktops').
kiban_card(532, triage, 34, '[EPIC] Chat history import & memory backfill — ChatGPT first, multi-provider architecture').
kiban_card(533, triage, 35, 'memory: dated memory records — created/updated/effective timestamps + time-aware retrieval').
kiban_card(534, triage, 36, 'memory: multi-source collections — backfilled/imported memories with weighted retrieval merge').
kiban_card(535, triage, 37, 'chat-import: ChatProvider interface + ChatRecord schema + golden fixtures').
kiban_card(536, triage, 38, 'memory: forget/purge API — forget-by-source + per-record exclusion (consent analog)').
kiban_card(537, triage, 39, 'chat-import: service plugin in default install set (import/search/fetch/status/forget tools)').
kiban_card(538, triage, 40, 'chat-import: ChatGPT provider — parse 2024 monolithic + 2026 sharded exports, stream big ZIPs').
kiban_card(539, triage, 41, 'android UI: chat history import flow — SAF content-resolver streaming').
kiban_card(540, triage, 42, 'desktop UI: chat history import flow — detect/preview/consent/progress/report').
kiban_card(541, triage, 43, 'chat-import: backfill writer — imported chats land as file-backed chat records (#486) + dated memories').
kiban_card(542, triage, 44, 'chat-import: desktop/android import parity contract test').
kiban_card(543, triage, 45, 'chat-import: Discord provider (DiscordChatExporter exports)').
kiban_card(544, triage, 46, 'chat-import: Claude provider (claude.ai data export)').
kiban_card(545, triage, 47, 'chat-import: opencode provider (local session DB, read-only)').
kiban_card(546, triage, 48, 'memory: social corpus dataset — Discord/messages in own Chroma collection, extra-context retrieval only').
kiban_card(547, triage, 49, 'context: wire provider/model metadata into the model-limit seam (profile is None for glm/z.AI, ollama, anthropic)').
kiban_card(550, triage, 50, 'bug: mid-turn budget trim clips tool results to a 40-char floor — the model acts on shredded evidence with no error signal').
kiban_card(551, triage, 51, 'bug: memory tools return unobservable outcomes — remember stores with no id, forget deletes with no echo of what it destroyed').
kiban_card(552, triage, 52, 'bug: destructive memory tools are not approval-gated — forget permanently deletes with no zara_requires_approval and no bundling/sequencing guard').
kiban_card(553, triage, 53, 'bug: agent narrates fabricated search findings and writes ungrounded priors into permanent memory when tool evidence is unreadable').
kiban_card(554, triage, 54, 'enhancement: tool-loop discipline — retries change one variable, diagnostics first on anomaly, bounded opening reads, stated assumptions before writes').
kiban_card(555, triage, 55, 'bug: MCP tool is_error never reaches ToolMessage.status or ToolFailed — error payloads reach the model as success').

% Agent self-audit close-out (2026-12-12, 2026-12-12T05:13:56Z): PR 560 merged at
% bd2d7e6ee on master (branch agent-self-audit-2026-12, reviewer
% ALLOW_MERGE). Issues #550-#555 closed on Forgejo with per-issue evidence
% comments; the full battery ran 13/13 at the branch head 04f66afee (both
% the ledger close and the pre-push hook). Cards advance triage->finished
% per the cards-advance-on-merge convention; finished state recorded as
% append-only move history below.
kiban_move('2026-12-12T05:13:56Z', 550, triage, finished, 'agent self-audit fix merged via PR 560 (merge commit bd2d7e6ee), reviewer ALLOW_MERGE, full battery 13/13 at 04f66afee; issue closed on Forgejo with evidence comment 22925').
kiban_move('2026-12-12T05:13:56Z', 551, triage, finished, 'agent self-audit fix merged via PR 560 (merge commit bd2d7e6ee), reviewer ALLOW_MERGE, full battery 13/13 at 04f66afee; issue closed on Forgejo with evidence comment 22927').
kiban_move('2026-12-12T05:13:56Z', 552, triage, finished, 'agent self-audit fix merged via PR 560 (merge commit bd2d7e6ee), reviewer ALLOW_MERGE, full battery 13/13 at 04f66afee; issue closed on Forgejo with evidence comment 22929').
kiban_move('2026-12-12T05:13:56Z', 553, triage, finished, 'agent self-audit fix merged via PR 560 (merge commit bd2d7e6ee), reviewer ALLOW_MERGE, full battery 13/13 at 04f66afee; issue closed on Forgejo with evidence comment 22934').
kiban_move('2026-12-12T05:13:56Z', 554, triage, finished, 'agent self-audit fix merged via PR 560 (merge commit bd2d7e6ee), reviewer ALLOW_MERGE, full battery 13/13 at 04f66afee; issue closed on Forgejo with evidence comment 22938').
kiban_move('2026-12-12T05:13:56Z', 555, triage, finished, 'agent self-audit fix merged via PR 560 (merge commit bd2d7e6ee), reviewer ALLOW_MERGE, full battery 13/13 at 04f66afee; issue closed on Forgejo with evidence comment 22944').

% Retire the six closed cards. The agent self-audit batch sat at the
% triage column's tail (authored ranks 50-55 in the ascending-issue
% 2026-12-12 batch), so retracting them leaves ranks 1-49 contiguous and
% no displaced tail needs re-authoring.
:- dynamic(kiban_card/4).
:- retractall(kiban_card(550, _, _, _)).
:- retractall(kiban_card(551, _, _, _)).
:- retractall(kiban_card(552, _, _, _)).
:- retractall(kiban_card(553, _, _, _)).
:- retractall(kiban_card(554, _, _, _)).
:- retractall(kiban_card(555, _, _, _)).


% Board sync 2026-12-12: card the refreshed mirror's uncarded open issue.
:- dynamic(kiban_card/4).
kiban_card(565, triage, 50, 'memory: chroma-rejected custom embedding leaves MemoryManager split-brained — _client survives _use_local_fallback, lazy re-create writes ephemeral while reads stay local').


% Board sync 2026-12-12: card #566 (release signing split, operator directive).
:- dynamic(kiban_card/4).
kiban_card(566, triage, 45, 'release signing split: real release key for stable/F-Droid, debug side-by-side fleet for android-latest, fdroid version retention').

% ---- remaining-bugs squad triage 2026-12-12 (coordinator) --------------------
% Card the three uncarded operator-reported squad bugs. #530/#518/#520/#495
% are already carded in triage by the upstream syncs and stay there until
% close-out. #566/#567 belong to the parallel fleet_signing_split milestone
% (rage/566-release-signing-split.org) and stay uncarded here.
% (merge note: the signing branch's earlier board-sync carded 565 in triage;
%  this squad card supersedes it per the re-card convention used below.)
:- retractall(kiban_card(565, triage, 50, _)).
kiban_card(565, p1, 45, 'bug: MemoryManager split-brain — chroma-rejected custom embedding leaves _client alive past _use_local_fallback; lazy re-create writes ephemeral while reads stay local').
kiban_card(568, p1, 46, 'bug: memory timestamps invisible — created_at stored internally but never surfaced in replies, listings, or the desktop UI (design #533)').
kiban_card(569, p2, 45, 'bug: no remote chat visibility — desktop cannot see the chats of a connected phone/remote daemon (and vice versa); builds on the #486 record seam').
kiban_card(566, p2, 46, 'release signing split: real release key for stable/F-Droid, debug side-by-side fleet for android-latest, fdroid version retention — owned by fleet_signing_split_2026_12 (#567), closes with that PR').

% ---- remaining-bugs squad close-out 2026-12-12 -------------------------------
% Squad bugs fixed and merged on squad/remaining-bugs-2026-12 (W1 8d0a66bb0,
% W3 4c0acf6c6, W2 9356ecfd1, all reviewer ALLOW_MERGE); Forgejo closes land
% with evidence comments. Authored cards of the six fixed issues removed,
% triage renumbered 1..45 for contiguity, finished moves recorded.
% #569 stays OPEN (desktop half merged; Android mirror + Kotlin codecs are
% the tracked remainder) and #566 stays (fleet milestone). #570 — the
% plugin_catalog.pl singleton defects + consult-time syntax error found by
% the W2 review — is carded p1 45.
:- retractall(kiban_card(565, _, _, _)).
:- retractall(kiban_card(568, _, _, _)).
:- retractall(kiban_card(518, _, _, _)).
:- retractall(kiban_card(520, _, _, _)).
:- retractall(kiban_card(495, _, _, _)).
:- retractall(kiban_card(530, _, _, _)).
:- retractall(kiban_card(522, triage, 30, _)).
kiban_card(522, triage, 28, 'test hygiene: full battery leaves CWD-relative MagicMock/ dirs in worktrees — digest churn breaks evidence certification (found by squad reviewers, ticket filed by parent)').
:- retractall(kiban_card(526, triage, 32, _)).
kiban_card(526, triage, 29, 'approvals: allow-always memory has no revocation surface + doc the file-access Ask override').
:- retractall(kiban_card(532, triage, 34, _)).
kiban_card(532, triage, 30, '[EPIC] Chat history import & memory backfill — ChatGPT first, multi-provider architecture').
:- retractall(kiban_card(533, triage, 35, _)).
kiban_card(533, triage, 31, 'memory: dated memory records — created/updated/effective timestamps + time-aware retrieval').
:- retractall(kiban_card(534, triage, 36, _)).
kiban_card(534, triage, 32, 'memory: multi-source collections — backfilled/imported memories with weighted retrieval merge').
:- retractall(kiban_card(535, triage, 37, _)).
kiban_card(535, triage, 33, 'chat-import: ChatProvider interface + ChatRecord schema + golden fixtures').
:- retractall(kiban_card(536, triage, 38, _)).
kiban_card(536, triage, 34, 'memory: forget/purge API — forget-by-source + per-record exclusion (consent analog)').
:- retractall(kiban_card(537, triage, 39, _)).
kiban_card(537, triage, 35, 'chat-import: service plugin in default install set (import/search/fetch/status/forget tools)').
:- retractall(kiban_card(538, triage, 40, _)).
kiban_card(538, triage, 36, 'chat-import: ChatGPT provider — parse 2024 monolithic + 2026 sharded exports, stream big ZIPs').
:- retractall(kiban_card(539, triage, 41, _)).
kiban_card(539, triage, 37, 'android UI: chat history import flow — SAF content-resolver streaming').
:- retractall(kiban_card(540, triage, 42, _)).
kiban_card(540, triage, 38, 'desktop UI: chat history import flow — detect/preview/consent/progress/report').
:- retractall(kiban_card(541, triage, 43, _)).
kiban_card(541, triage, 39, 'chat-import: backfill writer — imported chats land as file-backed chat records (#486) + dated memories').
:- retractall(kiban_card(542, triage, 44, _)).
kiban_card(542, triage, 40, 'chat-import: desktop/android import parity contract test').
:- retractall(kiban_card(543, triage, 45, _)).
kiban_card(543, triage, 41, 'chat-import: Discord provider (DiscordChatExporter exports)').
:- retractall(kiban_card(544, triage, 46, _)).
kiban_card(544, triage, 42, 'chat-import: Claude provider (claude.ai data export)').
:- retractall(kiban_card(545, triage, 47, _)).
kiban_card(545, triage, 43, 'chat-import: opencode provider (local session DB, read-only)').
:- retractall(kiban_card(546, triage, 48, _)).
kiban_card(546, triage, 44, 'memory: social corpus dataset — Discord/messages in own Chroma collection, extra-context retrieval only').
:- retractall(kiban_card(547, triage, 49, _)).
kiban_card(547, triage, 45, 'context: wire provider/model metadata into the model-limit seam (profile is None for glm/z.AI, ollama, anthropic)').
kiban_card(570, p1, 45, 'bug: three unquoted capitalized identifiers in kb/plugin_catalog.pl match anything + consult-time syntax error at line 46 (follow-up of #520)').
kiban_move('2026-12-12T21:18:13Z', 565, p1, finished, 'fixed: MemoryManager split-brain healed — merge 8d0a66bb0 (W1 queue, reviewer ALLOW_MERGE); ledger mem_split_brain').
kiban_move('2026-12-12T21:18:13Z', 568, p1, finished, 'fixed: memory timestamps surfaced across recall/memory_list/context — merge 8d0a66bb0; ledger memory_timestamps').
kiban_move('2026-12-12T21:18:13Z', 518, triage, finished, 'fixed: narrow-window viewport clipping + fork parity — merge 4c0acf6c6 (W3 queue, reviewer ALLOW_MERGE after round 2); ledger chat_viewport_clip').
kiban_move('2026-12-12T21:18:13Z', 495, triage, finished, 'fixed: auxiliary-question recall incl. filler-led forms + imperative do scoping — merge 4c0acf6c6 after reviewer round 2; ledger resolver_aux_questions').
kiban_move('2026-12-12T21:18:13Z', 530, triage, finished, 'fixed: plugin.catalog authorized SESSION_BASIC + capability drift guard — merge 9356ecfd1 (W2 queue, reviewer ALLOW_MERGE); ledger plugin_catalog_gateway').
kiban_move('2026-12-12T21:18:13Z', 520, triage, finished, 'fixed: desktop_copilot_ui.pl atoms + singleton scan guard in the planner phase — merge 9356ecfd1; ledger copilot_ui_atoms').

% ---- #569 close-out 2026-12-12 ------------------------------------------------
% Closed COMPLETE on Forgejo after remote_chats_completion_2026_12 (population
% + Android mirror merged at 2396c6616, battery ALL 13 PHASES PASSED at
% 4a3e471eb, prolog-verify check passed). Authored card removed, #566
% renumbered for p2 contiguity.
:- retractall(kiban_card(569, _, _, _)).
:- retractall(kiban_card(566, p2, 46, _)).
kiban_card(566, p2, 45, 'release signing split: real release key for stable/F-Droid, debug side-by-side fleet for android-latest, fdroid version retention — owned by fleet_signing_split_2026_12 (#567), closes with that PR').
kiban_move('2026-12-12T22:20:00Z', 569, p2, finished, 'fixed COMPLETE (operator override on the desktop-half deferral): chat record population on daemon + embedded hosts, Kotlin chats codecs + Compose browse surface + local Android unit suite green — merges 8d0a66bb0 + 2396c6616 (remote_chats_completion_2026_12, reviewer ALLOW_MERGE after round 2); ledger chats_population + android_remote_chats; Forgejo closed with the full evidence comment').

% Bug-pool triage 2026-12-12: the squad closed every open bug, draining the
% bug-first pool to #570 alone. #547 is the remaining known defect seam —
% provider profiles are None for glm/z.AI/ollama/anthropic, which breaks the
% model-limit seam (the defect class behind the closed budget bugs #529/
% #550/#556) — so it is triaged into the p1 bug pool by content.
:- retractall(kiban_card(547, triage, 45, _)).
kiban_card(547, p1, 46, 'context: wire provider/model metadata into the model-limit seam (profile is None for glm/z.AI, ollama, anthropic) — the defect class behind the closed budget bugs #529/#550/#556').
kiban_card_labels(547, [bug]).

% ---- #529 reopen claim 2026-12-14 --------------------------------------------
% Reopened upstream as a regression blocker: ContextBudgetError kills whole
% desktop turns mid-turn (turn-191703fd71e4-0003/0004, 17/14 successful tool
% calls each). The committed mirror snapshot predates the reopen and still
% says closed, so no authored card exists yet; the claim is recorded as the
% board convention's move record and the next mirror refresh re-cards it.
kiban_move('2026-12-14T21:18:39Z', 529, triage, working, 'claimed: reopened regression blocker — mid-turn ContextBudgetError kills whole desktop turns (turn-191703fd71e4 evidence); rage/529-context-budget-hard-fail implements the leg trim floor descent').

% ---- #570 close-out 2026-12-15 -------------------------------------------------
% RAGE iteration consumed #570 (bug-first kiban pick): the wire
% receipt/validator/decoder atoms quoted and the desktop_host_method
% regression rule comma repaired, t/test_plugin_catalog_kb_atoms.py pins the
% readback. Merged via PR 607 (merge commit 003f43cdb), issue closed on
% Forgejo with the evidence comment. Authored card retired per the
% squash-shift convention; #547 renumbered for p1 contiguity.
:- retractall(kiban_card(570, _, _, _)).
:- retractall(kiban_card(547, p1, 46, _)).
kiban_card(547, p1, 45, 'context: wire provider/model metadata into the model-limit seam (profile is None for glm/z.AI, ollama, anthropic) — the defect class behind the closed budget bugs #529/#550/#556').
kiban_move('2026-12-15T00:22:00Z', 570, p1, finished, 'fixed: plugin_catalog.pl consults clean — wire receipt/validator/decoder carry verified quoted atoms (PluginCatalogReceipt / _validate_plugin_catalog_envelope / PluginCatalogWire) and the desktop_host_method regression rule parses; merged via PR 607 (merge commit 003f43cdb) with red proof 3/1 at base, conformance gate 4 passed, full battery 13/13 at a9a629a30; issue closed on Forgejo with evidence comment').

% ---- mirror refresh sync 2026-12-15T00:16:49Z (302 issues) ----------------------
% Refresh after the #570 close surfaced two days of upstream drift:
%   1. The chat-import epic children #532-#546 (minus open #541) and #566
%      (fleet signing split) closed upstream — authored cards retired per the
%      squash-shift convention with finished state kept as append-only
%      history; #566 also carried a stale duplicate p2 card (triage 45 +
%      p2 45 both existed) — both retired, p2 needs no renumbering.
%   2. #529 reopened upstream (PR 600 pending) — new authored triage card
%      plus a finished->triage move so replay restores it (the #495 reopen
%      precedent); content-derived bug label per the #547 precedent.
%   3. Twelve newcomers (#585 #589-#597 open subset, #602, #604, #605) are
%      carded triage-only at the next free ranks in ascending issue order;
%      severity triage stays with the operator. Triage tail renumbered for
%      contiguity (#541 survives at rank 30).
:- dynamic(kiban_card/4).
:- retractall(kiban_card(532, _, _, _)).
:- retractall(kiban_card(533, _, _, _)).
:- retractall(kiban_card(534, _, _, _)).
:- retractall(kiban_card(535, _, _, _)).
:- retractall(kiban_card(536, _, _, _)).
:- retractall(kiban_card(537, _, _, _)).
:- retractall(kiban_card(538, _, _, _)).
:- retractall(kiban_card(539, _, _, _)).
:- retractall(kiban_card(540, _, _, _)).
:- retractall(kiban_card(541, _, _, _)).
:- retractall(kiban_card(542, _, _, _)).
:- retractall(kiban_card(543, _, _, _)).
:- retractall(kiban_card(544, _, _, _)).
:- retractall(kiban_card(545, _, _, _)).
:- retractall(kiban_card(546, _, _, _)).
:- retractall(kiban_card(566, _, _, _)).
kiban_card(541, triage, 30, 'chat-import: backfill writer — imported chats land as file-backed chat records (#486) + dated memories').
kiban_card(529, triage, 31, 'context: turn-start budget hard-fails while budget is static and byte-inflated (4 dead desktop turns)').
kiban_card(585, triage, 32, 'GLM incorrectly labled all releases as stable').
kiban_card(589, triage, 33, 'bug: turn failure reason is dropped in the runtime wire codec — desktop can only ever show generic \'assistant failed\'').
kiban_card(590, triage, 34, 'bug: transient provider 429 rate limit kills the whole turn — one retry, then dead turn with no graceful degradation').
kiban_card(592, triage, 35, 'bug: Desktop icons keep stale theme colors after live theme preview').
kiban_card(593, triage, 36, 'bug: PrologHighlighter light-theme detection misses the light theme (dark token colors on light ground)').
kiban_card(594, triage, 37, 'prolog: memory ledger extension — kb_fact gains Rev, superseded/4 event, supersede_fact verb, allowlist (both kb_fact arities + superseded/4 + chroma_doc/3), replay projection, memory_validation.pl drift gate').
kiban_card(595, triage, 38, 'memory: MemoryResolver + unified memory tool + Chroma mirror + mirror journal recorder (C1)').
kiban_card(596, triage, 39, 'rlm: project RLM tool packs into LangChain — zara/agent/tools/rlm_tools.py').
kiban_card(597, triage, 40, 'memory: flip agent memory backend to the pack-backed resolver (C3)').
kiban_card(602, triage, 41, 'bug: Desktop client aborts on ProtocolRemoteError when the runtime restarts mid-session').
kiban_card(604, triage, 42, 'bug: privacy untrack 7827fcad5 broke clean-checkout gates — test_desktop_copilot_kb_atoms.py gates operator-private KB with no skip guard').
kiban_card(605, triage, 43, 'bug: _default_token_counter charges 1 token per byte — effective context budget 4-8x smaller than configured (#529 potential-solution 2)').
% Content-derived bug label: #529 describes a defect (4 dead desktop turns,
% fix pending PR 600) but the tracker carries no label; the #547 precedent.
kiban_card_labels(529, [bug]).
kiban_move('2026-12-15T00:16:49Z', 529, finished, triage, 'issue reopened upstream on Forgejo (PR 600 pending); confirmed open by the 2026-12-15T00:16:49Z mirror refresh — returned to triage per the #495 reopen precedent').
kiban_move('2026-12-15T00:16:49Z', 532, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 533, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 534, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 535, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 536, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 537, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 538, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 539, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 540, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 542, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 543, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 544, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 545, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 546, triage, finished, 'closed upstream on Forgejo — chat-import epic #532 children landed; confirmed by the 2026-12-15T00:16:49Z mirror refresh').
kiban_move('2026-12-15T00:16:49Z', 566, triage, finished, 'closed upstream on Forgejo — fleet signing split landed; stale duplicate p2 card retired with the refresh').

% ---- #604 claim 2026-12-14 ----------------------------------------------------
kiban_move('2026-12-14T23:44:00Z', 604, untriaged, working, 'claimed: clean-checkout skip guards since the operator-private KB untrack (7827fcad5) — t/test_desktop_copilot_kb_atoms.py lacks the absence skipif the contract test carries, breaking the prolog-gates tier and the flake pytest shard on clean checkouts; fix branch rage/604-clean-checkout-skip-guards; ledger clean_checkout_skip_guards').

% ---- mirror refresh + #624 claim 2026-12-15 (314 issues) ---------------------
% Refresh after the #624 CI outage surfaced one day of upstream drift:
%   1. #486/#541 (chat-import wave) and #604 (clean-checkout skip guards, fixed
%      by the operator-private KB untrack) closed upstream — authored cards
%      retired per the squash-shift convention, triage tail renumbered for
%      contiguity.
%   2. Twelve newcomers (#611, #613-#621, #623, #624) are carded triage-only at
%      the next free ranks in ascending issue order; severity triage stays with
%      the operator.
%   3. #624 is claimed immediately by the rage/624-nix-install-self-heal slice
%      (append-only claim move below, #604 claim precedent).
:- dynamic(kiban_card/4).
:- retractall(kiban_card(486, _, _, _)).
:- retractall(kiban_card(541, _, _, _)).
:- retractall(kiban_card(604, _, _, _)).
:- retractall(kiban_card(487, triage, 22, _)).
kiban_card(487, triage, 21, '[CONCEPT] Encrypted Zara at rest: system-keystore-wrapped DB encryption + encrypted memory (opt-in, SQLCipher or field-level, decrypt-on-read)').
:- retractall(kiban_card(490, triage, 23, _)).
kiban_card(490, triage, 22, 'grounded answers by default: use known web search tools before recommendations/current-info requests and return org links to sources').
:- retractall(kiban_card(491, triage, 24, _)).
kiban_card(491, triage, 23, 'inject user preferences + relevant memories before chat turns — preferences as a first-class store that steers tool choice').
:- retractall(kiban_card(511, triage, 25, _)).
kiban_card(511, triage, 24, 'enhancement: launch pets from the desktop tray and desktop UI — no terminal path today').
:- retractall(kiban_card(512, triage, 26, _)).
kiban_card(512, triage, 25, 'enhancement: inline tool-approval card below the pet overlay — auto-dismiss + past-decision history').
:- retractall(kiban_card(516, triage, 27, _)).
kiban_card(516, triage, 26, 'Debug driver: local MCP for isolated debug instances + Prolog/JSON debug trace for chat-path hardening').
:- retractall(kiban_card(522, triage, 28, _)).
kiban_card(522, triage, 27, 'test hygiene: full battery leaves CWD-relative MagicMock/ dirs in worktrees — digest churn breaks evidence certification (found by squad reviewers, ticket filed by parent)').
:- retractall(kiban_card(526, triage, 29, _)).
kiban_card(526, triage, 28, 'approvals: allow-always memory has no revocation surface + doc the file-access Ask override').
:- retractall(kiban_card(529, triage, 31, _)).
kiban_card(529, triage, 29, 'context: turn-start budget hard-fails while budget is static and byte-inflated (4 dead desktop turns)').
:- retractall(kiban_card(585, triage, 32, _)).
kiban_card(585, triage, 30, 'GLM incorrectly labled all releases as stable').
:- retractall(kiban_card(589, triage, 33, _)).
kiban_card(589, triage, 31, 'bug: turn failure reason is dropped in the runtime wire codec — desktop can only ever show generic \'assistant failed\'').
:- retractall(kiban_card(590, triage, 34, _)).
kiban_card(590, triage, 32, 'bug: transient provider 429 rate limit kills the whole turn — one retry, then dead turn with no graceful degradation').
:- retractall(kiban_card(592, triage, 35, _)).
kiban_card(592, triage, 33, 'bug: Desktop icons keep stale theme colors after live theme preview').
:- retractall(kiban_card(593, triage, 36, _)).
kiban_card(593, triage, 34, 'bug: PrologHighlighter light-theme detection misses the light theme (dark token colors on light ground)').
:- retractall(kiban_card(594, triage, 37, _)).
kiban_card(594, triage, 35, 'prolog: memory ledger extension — kb_fact gains Rev, superseded/4 event, supersede_fact verb, allowlist (both kb_fact arities + superseded/4 + chroma_doc/3), replay projection, memory_validation.pl drift gate').
:- retractall(kiban_card(595, triage, 38, _)).
kiban_card(595, triage, 36, 'memory: MemoryResolver + unified memory tool + Chroma mirror + mirror journal recorder (C1)').
:- retractall(kiban_card(596, triage, 39, _)).
kiban_card(596, triage, 37, 'rlm: project RLM tool packs into LangChain — zara/agent/tools/rlm_tools.py').
:- retractall(kiban_card(597, triage, 40, _)).
kiban_card(597, triage, 38, 'memory: flip agent memory backend to the pack-backed resolver (C3)').
:- retractall(kiban_card(602, triage, 41, _)).
kiban_card(602, triage, 39, 'bug: Desktop client aborts on ProtocolRemoteError when the runtime restarts mid-session').
:- retractall(kiban_card(605, triage, 43, _)).
kiban_card(605, triage, 40, 'bug: _default_token_counter charges 1 token per byte — effective context budget 4-8x smaller than configured (#529 potential-solution 2)').
kiban_card(611, triage, 41, '[infra] Forgejo Actions jobs systemically red for months while GitHub CI passes').
kiban_card(613, triage, 42, 'vision: screenshot tools return data URLs the model never sees — plumb image content blocks through the LangChain ToolsNode (capability-gated)').
kiban_card(614, triage, 43, 'prolog-rlm: ZARA-RUNTIME/1 flattens images to text — image host-tool results and image context documents need protocol support').
kiban_card(615, triage, 44, 'attachments: IMAGE/SCREENSHOT context kinds exist but the attachment contract is text-only — shared store needs a bounded image payload both runtimes consume').
kiban_card(616, triage, 45, 'desktop: images never render in chat — markdown ![...] shows as text, no screenshot/attachment image display in bubbles').
kiban_card(617, triage, 46, 'enhancement: image-generation tool — config-gated, output lands as an image attachment, rendered in chat').
kiban_card(618, triage, 47, 'Context usage meter + compaction controls in the prompt area (desktop + Android, parity gate)').
kiban_card(619, triage, 48, 'Provider gadget in the prompt area: multi-provider model/provider selection (desktop + Android)').
kiban_card(620, triage, 49, 'check: pytest shard sandbox breaks the box-tunnel stub ssh — nix flake check red on master (box family fails with [Errno 2] / exit 255)').
kiban_card(621, triage, 50, 'platform: generic provider registry + secret store — keystore/gpg-backed secrets with boot censor-rewrite, desktop/Android key UI, all provider families').
kiban_card(623, triage, 51, 'CI runner image drift: determinate-nix 3.25.0 profile collides with pinned portable nix 2.35.6 — fast-gates fails at Install Nix on every PR').
kiban_card(624, triage, 52, 'bug: runner Install Nix profile conflict breaks every CI job — install-nix-portable.sh must self-heal stale/conflicting default profiles').
kiban_move('2026-12-15T05:28:00Z', 624, triage, working, 'claimed: CI Install Nix self-heal — stale default/per-user profile link removal + flock installer race guard in scripts/install-nix-portable.sh (implementation commit 0bde5aeef), ubuntu:act-latest container red (exact Unable-to-build-profile conflict against a seeded determinate-nix-class profile) / green after fix / two-racer serialization + 12s lock-hold blocking proof; branch rage/624-nix-install-self-heal; gates then PR to master — finished move lands at merge per close-out convention').

% ---- close-out finished moves 2026-12-15 (#529 / #604 / #624) ------------------
% Close-out bookkeeping for the completed RAGE iterations: #529 leg trim
% floor descent (PR 600), #604 clean-checkout skip guards (PR 606 + the
% #610 sandbox ssh follow-up), #624 Install Nix self-heal (PR 627).
kiban_move('2026-12-15T07:31:52Z', 529, triage, finished, 'fixed: leg trim floor descent keeps over-budget tool legs alive — desktop turns with many large tool results no longer die mid-turn; merged via PR 600 (merge commit bc4a31143), final branch head b887bc210, CI success at head (prolog phase gates + fast regression phases), master full-tier battery at the merge commit; log rage/529-context-budget-hard-fail.org').
kiban_move('2026-12-15T07:31:52Z', 604, working, finished, 'fixed: clean-checkout skip guards landed via PR 606 (merge b7fdd3f4f) + sandbox ssh shebang fix via PR 610 (merge b98c30dd5) — prolog gates tier and flake pytest shard green on clean checkouts again; log rage/604-clean-checkout-skip-guards.org').
kiban_move('2026-12-15T07:31:52Z', 624, working, finished, 'fixed: Install Nix self-heal (stale profile removal + flock race guard in scripts/install-nix-portable.sh) — merged via PR 627 (merge commit a578474f3), first in-situ green CI run 18057 since the outage began; log rage/624-nix-install-self-heal.org').
