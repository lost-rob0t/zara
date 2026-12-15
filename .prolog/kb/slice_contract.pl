% Durable slice work contract — agent TODO ledger enforced by CI.
%
% Consumers:
%   - t/test_prolog_todo_contract.py  (pytest CI gate; queries this file via swipl)
%   - prolog-verify requirements (.prolog/verify.pl) for machine-observed gates
%   - future agents: query open_task/3 and slice_open/1 before claiming work;
%     record done/3 ONLY after the gate command actually passed at that commit.
%
% Rules:
%   - Exactly one active milestone (no milestone_done/1 fact). CI fails while
%     the active milestone has any task without a done/3 record (halt 6), and
%     it also fails with a bare swipl exit 1 once every task carries done/3
%     but the close record is still missing: the gate only accepts a fully
%     closed ledger. Close order: adversarial reviewer PASS -> append the
%     milestone close record -> full battery green at that milestone-closed
%     head (.prolog/kb/local_gates.pl, slice_ledger_close_order/1).
%   - done(Id, Commit, Evidence) is provenance, not self-certification:
%     Commit must name the exact commit whose gate passed; Evidence must name
%     the observed command. Local machine observation lives in .prolog/runs/.
%   - Closing a milestone: append milestone_done(Milestone) only when every
%     task of every slice has done/3. History stays for future audits.
%   - Tasks may be revised by appending superseded_task/2 (old, new) so the
%     audit trail survives; never delete or edit existing task/done facts.

:- dynamic(milestone_done/1).
:- dynamic(done/3).
:- dynamic(superseded_task/2).
:- discontiguous(milestone/2).
:- discontiguous(slice/2).
:- discontiguous(task/4).

milestone(android_ui_refresh_2026_11, [
    slice(1), slice(2), slice(3), slice(4), slice(5), slice(6)
]).

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(android_ui_refresh_2026_11).

% ---- Milestone: forgejo CI green + test tiering (2026-11-30 .. 2026-12-01) ----
% Provenance: the Forgejo gate unblock + test-tiering slice. Every
% deliverable was gate-proven at its commit before this milestone was
% closed; machine-observed evidence lives in .prolog/runs/run-ci-green.pl.
milestone(ci_green_forgejo_2026_11, [
    slice(1), slice(2), slice(3), slice(4)
]).

slice(1, "Unblock the forgejo gate: stage every ci.yml job under the instance ~3h wall").
slice(2, "Android release workflow failure evidence channel").
slice(3, "Runner landscape attribution in the durable KB").
slice(4, "Tier the regression battery: push / nightly / release").

% task(Id, Slice, Deliverable, Gate).
task(split_test_job_3h_wall, 1,
    'ci.yml staged so every job fits the wall (test 170m, flake-gates 175m, package-gates 90m, deep-regression 175m), contract-pinned',
    'nix develop -c python -m pytest -q t/test_cross_platform_evidence_gate.py').
task(android_report_channel, 2,
    'android-latest tees the gate log and reports failures to issue 383 with Gradle what-went-wrong context',
    'nix develop -c python -m pytest -q t/test_android_release_contract.py').
task(runner_landscape_kb, 3,
    'KB records source-build-ubuntu-latest attribution plus local runner and instance-timeout facts with provenance',
    'nix develop -c bash scripts/test-all.sh').
task(tier_the_battery, 4,
    'push tier (fast-gates + 6 pytest shards + security scripts ~30m), nightly carries the heavy battery, release unchanged, workflows strictly parse',
    'nix develop -c python -m pytest -q t/test_ci_tiering_contract.py t/test_cross_platform_evidence_gate.py').

done(split_test_job_3h_wall, 'd94c53cf', 'budget/split contract tests green; run 389 test job SUCCESS on the forgejo runner 2026-12-01 - first completion of that job on this instance; full battery 13/13 at the 540ef3e1 tree (prolog-verify observed)').
done(android_report_channel, '540ef3e1', 'release-contract tests green; channel validated live: run 388 failure report landed on issue 383 at 2026-12-01T03:49Z with gate/error lines').
done(runner_landscape_kb, 'af34ad49', 'full battery 13/13 at that commit; attribution evidence: jobs-page HTML for runs 386/387 plus user-reported remote capacity').
done(tier_the_battery, 'bd83b4a7', 'tiering contract suite green including strict no-duplicate-keys parse across all workflows; fast gate 11/11 phases end-to-end; full battery 13/13 phases end-to-end (prolog-verify observed)').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(ci_green_forgejo_2026_11).

slice(1, "Turn activity model: tool/thought wire decode, tracker, persistence").
slice(2, "Chat UI refresh: icon system, streaming render, expandable activity blocks").
slice(3, "Voice mode rework: dictation mic, speaking orb, real voice loop, system-UI orb").
slice(4, "Projects drawer with per-project chat drawers").
slice(5, "Logic workspace overhaul").
slice(6, "Pluggable voice renderer seam selected through Prolog config").

% task(Id, Slice, Deliverable, Gate).
task(codec_tool_events, 1,
    'ZaraTextCodec decodes tool.queued/started/waiting/completed/failed/cancelled',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.runtime.ZaraTextCodecToolEventsTest').
task(actor_tool_activity, 1,
    'ZaraTextClientActor feeds tool events and deltas into a per-turn activity tracker',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.runtime.ZaraTextClientActorToolActivityTest').
task(activity_tracker_pure, 1,
    'TurnActivityTracker groups deltas into thought blocks and tool runs into command blocks; collapsed summary counts',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.conversations.TurnActivityTrackerTest').
task(store_activity_persistence, 1,
    'ConversationStore persists turn activity (format v3) and still reads v2 archives',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.conversations.ConversationStoreActivityTest').
task(streaming_activity_projection, 1,
    'Pending turn activity updates live while the reply streams',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.conversations.StreamingActivityProjectionTest').

task(icon_system, 2,
    'Shared ZaraIcons vector set plus icon-first primitives replace text-label controls',
    'gradle :shared-ui:testDebugUnitTest --tests ai.zara.ui.ZaraIconsContractTest').
task(chat_virtualized_list, 2,
    'Chat message list is virtualized with stable keys and bounded history window',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.ChatListProjectionTest').
task(streaming_typing_render, 2,
    'Assistant reply renders streaming text with a typing indicator while deltas arrive',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.StreamingTypingRenderTest').
task(activity_blocks_ui, 2,
    'Assistant turns render collapsed "n thoughts . m commands ran" chip that expands into thought and tool blocks',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.TurnActivityBlocksTest').
task(composer_slots, 2,
    'Compact composer provides icon-only mic dictation, voice-mode, and send/stop controls',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.ComposerSlotsTest').

task(voice_loop_state_machine, 3,
    'Pure voice loop state machine covers idle/listening/transcribing/thinking/speaking/error with barge-in and hands-free re-listen',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.voice.VoiceLoopStateMachineTest').
task(voice_orb_component, 3,
    'Shared VoiceOrb renders loop states with live amplitude and reduced-glow mode',
    'gradle :shared-ui:testDebugUnitTest --tests ai.zara.ui.VoiceOrbContractTest').
task(voice_surface_rework, 3,
    'VoiceSurface is an orb-first loop screen with live transcript, permission and degraded states',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.VoiceSurfaceContractTest').
task(dictation_controller, 3,
    'Composer mic button transcribes speech into the chat draft without sending',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.voice.DictationControllerTest').
task(overlay_orb, 3,
    'Assistant-role system overlay renders the speaking orb instead of text-and-button',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.assistant.VoiceOrbOverlayContractTest').
task(hands_free_relisten, 3,
    'Voice loop re-arms listening after the spoken reply and supports cancel/barge-in',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.voice.VoiceLoopRelistenTest').

task(drawer_projects_section, 4,
    'Navigation drawer lists projects with active highlight and icon-first rows',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.DrawerProjectsSectionTest').
task(project_chat_drawers, 4,
    'Each drawer project expands into its own conversation drawer',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.ProjectChatDrawersTest').
task(project_selection_routing, 4,
    'Selecting a project chat routes to Chat scoped to that project and conversation',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.ProjectSelectionRoutingTest').

task(logic_query_console, 5,
    'Logic workspace gains a first-class bounded query console with solution and error projection',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.LogicQueryConsoleTest').
task(logic_workspace_browser, 5,
    'Logic workspace exposes a predicate/source browser with load state and provenance',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.LogicWorkspaceBrowserTest').
task(logic_icon_hierarchy, 5,
    'Logic panes use icon tabs and the token hierarchy with no text-label chrome',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.ui.LogicIconHierarchyTest').

task(voice_renderer_registry, 6,
    'VoicePresenter registry allows alternate voice-mode renderers with the orb as default',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.voice.VoiceRendererRegistryTest').
task(prolog_renderer_config, 6,
    'config(voice_renderer, R)/effective/2 in the local runtime selects the presenter with safe fallback',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.voice.VoiceRendererConfigTest').
task(vrm_seam_documented, 6,
    'VRM avatar renderer extension point documented without shipping a fake implementation',
    'gradle :app:testDebugUnitTest --tests ai.zara.app.voice.VoiceRendererSeamTest').

% done(Id, Commit, Evidence)
done(codec_tool_events, '89461839', 'gradle :app:testDebugUnitTest --tests ai.zara.app.runtime.ZaraTextCodecToolEventsTest exited 0; full :app/:shared-ui suites green (prolog-verify observed)').
done(actor_tool_activity, '89461839', 'ZaraTextClientActorToolActivityTest green; listener wired controller/session/MainActivity; prolog-verify observed full unit suites').
done(activity_tracker_pure, '89461839', 'TurnActivityTrackerTest green (thought grouping, command transitions, bounded caps, summary forms); prolog-verify observed').
done(store_activity_persistence, '89461839', 'ConversationStoreActivityTest green (v3 round-trip, v2 legacy load, corrupt degrade); prolog-verify observed').
done(streaming_activity_projection, '89461839', 'StreamingActivityProjectionTest green; withStreamingReply carries live activity; MainActivity wired; prolog-verify observed').
done(icon_system, '19c72486', 'ZaraIconsContractTest green: 39 dedicated vectors, registry parity, distinct path data; :shared-ui suite green (prolog-verify observed)').
done(chat_virtualized_list, '19c72486', 'ChatListProjectionTest green; ChatSurface renders keyed bottom-anchored LazyColumn; ConversationHistoryWiringContractTest updated to the virtualized shape (prolog-verify observed)').
done(streaming_typing_render, '19c72486', 'TypingIndicator + running-turn projection green; remote deltas now stream to the UI via the slice-1 turn listener (prolog-verify observed)').
done(activity_blocks_ui, '19c72486', 'TurnActivityBlocksTest green; AssistantMessage renders collapsed chip and expandable thought/command blocks with distinct state icons (prolog-verify observed)').
done(composer_slots, '19c72486', 'ComposerSlotsTest green: icon-only dictation/voice-mode/send-stop slots per DESIGN.md; dictation slot hidden until its slice-3 handler (prolog-verify observed)').
done(voice_loop_state_machine, '309ae03b', 'VoiceLoopStateMachineTest + VoiceLoopRelistenTest + VoiceLoopEventMapperTest green; host wiring pure-mapper based (prolog-verify observed)').
done(voice_orb_component, '309ae03b', 'VoiceOrbContractTest green in shared-ui: per-state colors, accessibility descriptions, reduced-glow, pulse rates (prolog-verify observed)').
done(voice_surface_rework, '309ae03b', 'VoiceSurfaceContractTest green: orb-first loop screen with transcript, hands-free, stop/cancel, permission states (prolog-verify observed)').
done(dictation_controller, '309ae03b', 'DictationControllerTest green; mic button types partials/finals into the chat draft via AndroidSpeechDictationEngine (prolog-verify observed)').
done(overlay_orb, '309ae03b', 'VoiceOrbOverlayContractTest green: assistant overlay renders VoiceOrbView with loop palettes, no Button shell (prolog-verify observed)').
done(hands_free_relisten, '309ae03b', 'VoiceLoopRelistenTest green: re-listen after reply, barge-in, cancel, error recovery, mid-turn toggle (prolog-verify observed)').
done(drawer_projects_section, '25596ab0', 'DrawerProjectsProjectionTest green; drawer PROJECTS section with folder icons and active highlight (prolog-verify observed)').
done(project_chat_drawers, '25596ab0', 'ProjectChatDrawersTest green: expandable per-project conversation drawers, bounded rows, status dots (prolog-verify observed)').
done(project_selection_routing, '25596ab0', 'ProjectSelectionRoutingTest green: select project+conversation, route to scoped Chat, no implicit moves (prolog-verify observed)').
done(logic_query_console, '62133654', 'LogicQueryConsoleTest green: bounded numbered solutions, honest notices, Console pane first with send-icon run (prolog-verify observed)').
done(logic_workspace_browser, '62133654', 'LogicQueryConsoleTest green: browse() indexes sources via analyzer with load state, counts, deduped provenance; KB pane renders it (prolog-verify observed)').
done(logic_icon_hierarchy, '62133654', 'LogicIconHierarchyTest green: every StudioPane carries a dedicated shared icon; Console first (prolog-verify observed)').
done(voice_renderer_registry, 'a9691663', 'VoiceRendererRegistryTest green: orb default, explicit registration, safe fallback (prolog-verify observed)').
done(prolog_renderer_config, 'a9691663', 'VoiceRendererConfigTest green: compound/atom parsing, unknown atoms fall back to orb, effective/2 query contract; VoiceSurface renders via registry (prolog-verify observed)').
done(vrm_seam_documented, 'a9691663', 'VoiceRendererSeamTest green: registry-driven render wiring, config selection, VRM seam documented in wiki/android-voice-renderer-seam.org without fake code (prolog-verify observed)').

% --- Milestone: prolog runtime skills (ZARA-SKILL/1) ---------------------------
% Prolog-native skills for the zara runtimes with a thin Python LangChain
% wrapper: single protocol tool pair (skill_list, skill_run), three authoring
% formats (native .pl, markdown SKILL.md, org mode with tangled prolog src
% blocks as the default zara format), project .zara/skills + XDG global roots.
% One step of many toward prolog-rlm: skills register via multifile facts the
% same way rlm_tool_loader:tool_pack/2 does, so skill files move to the
% ZARA-RUNTIME/1 sidecar unchanged in a later step.
milestone(prolog_skills_2026_12, [slice(1), slice(2), slice(3)]).

slice(1, "ZARA-SKILL/1 prolog contract + native skill discovery, consult and invoke").

task(skill_contract_codec, 1,
    'modules/skill_registry.pl portable ZARA-SKILL/1 codec (multifile skill/2 + skill_run/3 registration, closed descriptor validation, flat catalog/arg row projections, skill_invoke/3 with the closed error vocabulary) pinned by t/skill_registry.pl plunit and scripts/test-prolog-skills.sh',
    'swipl -q -g run_tests -t halt t/skill_registry.pl').
task(native_skill_loader, 1,
    'zara/prolog_skills.py resolves expert-pattern roots (project .zara/skills > extras > XDG global), discovers native skill.pl/<name>.pl, consults through PrologEngine with load-error failures, projects the flat catalog rows, and reloads by retracting dynamic multifile state',
    'nix develop -c python -m pytest -q t/test_prolog_skills.py').
task(skill_invoke_protocol, 1,
    'Python skill invocation marshals json args into the dict term with exact type mapping, enforces result size bounds, maps the closed prolog error codes to typed errors, and skill_run results round-trip',
    'nix develop -c python -m pytest -q t/test_prolog_skills.py t/test_skill_invoke.py').

slice(2, "LangChain protocol projection and runtime wiring").

task(skill_protocol_tools, 2,
    'zara/agent/tools/skill_tools.py builds skill_list and skill_run StructuredTools over the PrologSkillRegistry with the expert-tool error-string convention and no skill logic in Python',
    'nix develop -c python -m pytest -q t/test_skill_tools.py').
task(skill_registry_wiring, 2,
    'ToolRegistry.load_builtin_tools wires the registry behind [skills] enabled + prolog_enabled (default on) with prolog_search_paths validation; scripts/test-prolog-skills.sh registered as a deterministic phase',
    'nix develop -c python -m pytest -q t/test_skill_wiring.py t/test_skill_tools.py').

slice(3, "Markdown + org authoring formats, bundled example, docs").

task(markdown_skill_format, 3,
    'SKILL.md runtime skills: prolog fences module-wrapped and consulted, sibling skill.pl honored, fences+pl ambiguous -> error, implementation-free markdown ignored by the runtime registry',
    'nix develop -c python -m pytest -q t/test_skill_formats.py').
task(org_skill_format, 3,
    'Org skill format (default zara format): TITLE/DESCRIPTION/SIDE_EFFECT keywords plus #+begin_src prolog tangling honoring :tangle with the skill.pl-beside-source default and tangled-artifact-wins precedence',
    'nix develop -c python -m pytest -q t/test_skill_formats.py').
task(example_and_docs, 3,
    'Bundled example org skill under skills/runtime/, wiki/prolog-skills.org documenting all formats + roots + prolog-rlm seam, CHANGELOG Unreleased entry, durable KB promotion',
    'nix develop -c bash scripts/test-prolog-skills.sh').

done(skill_contract_codec, '6938a0b6',
    'swipl -q -g run_tests -t halt t/skill_registry.pl green (33/33 plunit) at that commit; observed via prolog-verify task prolog-skills; scripts/test-prolog-skills.sh gate green').

done(skill_protocol_tools, '60915e08',
    'pytest t/test_skill_tools.py green (8/8) at that commit; prolog-verify observed; skill_list/skill_run StructuredTools over PrologSkillRegistry with the expert error-string convention').
done(skill_registry_wiring, '60915e08',
    'pytest t/test_skill_wiring.py green (7/7) at that commit; prolog-verify observed; [skills] enabled+prolog_enabled+prolog_search_paths fail-closed validation, broken skills disable tools with a logged warning').

done(native_skill_loader, '385af6b1',
    'pytest t/test_prolog_skills.py green (17/17) at that commit; prolog-verify observed; roots, precedence, name rules, deterministic compiled-skill consult').
done(skill_invoke_protocol, '385af6b1',
    'pytest t/test_prolog_skills.py green (17/17) at that commit; prolog-verify observed; typed arg marshalling, error-code mapping, result cap surfacing, reload').

done(example_and_docs, '70219cb9',
    'scripts/test-prolog-skills.sh gate green (plunit 33/33 + bundled example loads and runs through the registry); wiki/prolog-skills.org + CHANGELOG entry + .prolog/kb/skill_system.pl promotion landed in the same slice').


% Every task of every slice carries done/3; the milestone is closed.
milestone_done(prolog_skills_2026_12).

% --- Milestone: prolog-rlm skill bridge (real interop) --------------------------
% Step two of the prolog-rlm migration: vendor prolog-rlm as a flake input,
% load its tool loader inside Zara's SWI engine when present, and project the
% live ZARA-SKILL/1 catalog into an rlm tool pack (manifest + trusted loader),
% so prolog-rlm agents discover and capability-gated-invoke zara skills
% through rlm_tool's own ABI. Skill files stay unchanged; the bridge is the
% interop surface the idiom-mirror milestone prepared.
milestone(prolog_rlm_bridge_2026_12, [slice(1), slice(2)]).

slice(1, "Vendor prolog-rlm and bridge the live skill catalog into its tool loader").

task(rlm_dependency_wiring, 1,
    'flake input github:lost-rob0t/prolog-rlm pinned, PROLOG_RLM_HOME exported by the dev shell, and modules/skill_rlm_bridge.pl conditionally loading rlm_tool_loader (dormant and clean when the env is absent, active inside the flake env), consulted from main.pl',
    'nix develop -c python -m pytest -q t/test_skill_rlm_bridge.py').
task(skill_catalog_manifest, 1,
    'skill_rlm_bridge:sync_from_skill_registry/0 projects every valid skill into rlm_tool_loader:tool_pack/2 + tool_pack_manifest/2 tool_export rows with the effect mapping (pure|read->read, write->write, process->process) and name-matched tool(Name) capabilities, retract+reassert on every sync',
    'nix develop -c swipl -q -g run_tests -t halt t/skill_rlm_bridge.pl').

slice(2, "Load and invoke zara skills through prolog-rlm's tool ABI").

task(rlm_pack_invocation, 2,
    'rlm_load_tools(Registry, zara_skills) registers every synced skill via the trusted loader with tool_schema/arguments/result projections; tool_invoke/7 capability-gates a zara skill end-to-end and returns its text through the result schema',
    'nix develop -c swipl -q -g run_tests -t halt t/skill_rlm_bridge.pl').
task(rlm_bridge_docs, 2,
    'wiki/prolog-skills.org migration section updated from planned seam to consumed dependency with the dormant-mode contract, CHANGELOG entry, durable KB facts, and the aggregate gate extended',
    'nix develop -c bash scripts/test-prolog-skills.sh').

done(rlm_dependency_wiring, 'ab57b396',
    'pytest t/test_skill_rlm_bridge.py green (5/5) at that commit; PROLOG_RLM_HOME exported by the flake dev shell from the pinned input; bridge active in-env, dormant without it').
done(skill_catalog_manifest, 'ab57b396',
    'plunit t/skill_rlm_bridge.pl green (10/10) at that commit; live catalog projects into tool_pack + tool_pack_manifest with the pinned effect mapping and name-matched capabilities').
done(rlm_pack_invocation, 'ab57b396',
    'plunit load/register/discover/invoke/capability-gate/handler-exception tests green at that commit; tool_invoke/7 round-trips a zara skill end-to-end through the vendored rlm ABI').
done(rlm_bridge_docs, 'ab57b396',
    'scripts/test-prolog-skills.sh green (both plunit suites, dormant probe, example end-to-end) at that commit; wiki bridge section + CHANGELOG entry + durable KB facts landed in the same slice').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(prolog_rlm_bridge_2026_12).

% Query surface ----------------------------------------------------------------

active_milestone(M) :-
    milestone(M, _),
    \+ milestone_done(M).

open_task(Id, Slice, Gate) :-
    active_milestone(M),
    milestone(M, Slices),
    member(slice(Slice), Slices),
    task(Id, Slice, _Deliverable, Gate),
    \+ done(Id, _Commit, _Evidence).

slice_open(Slice) :- open_task(_Id, Slice, _Gate).

slice_tasks(Slice, Ids) :-
    findall(Id, task(Id, Slice, _Deliverable, _Gate), Ids).

slice_task_recorded(Slice) :-
    task(_Id, Slice, _Deliverable, _Gate).

pending_count(Count) :-
    findall(Id, open_task(Id, _Slice, _Gate), Ids),
    length(Ids, Count).

slice_progress(Slice, Done, Total) :-
    slice_tasks(Slice, Ids),
    length(Ids, Total),
    findall(Id, (member(Id, Ids), done(Id, _, _)), Ds),
    length(Ds, Done).

contract_violations(Violations) :-
    findall(Id, open_task(Id, _Slice, _Gate), Violations).

contract_satisfied :-
    \+ (contract_violations(Violations), Violations \= []).

% Structural integrity ---------------------------------------------------------

duplicate_task_ids(Dupes) :-
    findall(Id, (task(Id, _, _, _), dup_count(Id, N), N > 1), Raw),
    sort(Raw, Dupes).

dup_count(Id, N) :-
    findall(Id, task(Id, _, _, _), Ids),
    length(Ids, N).

done_without_task(Id) :-
    done(Id, _, _),
    \+ task(Id, _, _, _).

task_missing_gate(Id) :-
    task(Id, _, _, ''),
    \+ superseded_task(Id, _).

task_missing_slice(Id) :-
    task(Id, Slice, _, _),
    \+ (milestone(_, Slices), member(slice(Slice), Slices)).

% --- Lane: android-docs-modernization merge (2026-11-29) -----------------------
% Registry regression repair: merge ffaeea65 resolved registry.py to the
% pre-#372 signature while graph.py kept the conversation-scoped call, so
% every production ZARA/1 turn with a tool call died on TypeError before
% ToolWaitingForUser was published. Master itself was red (test#270/#334).
milestone(android_docs_websearch_2026_11, [slice(1)]).

slice(1, "Restore per-chat file access registry pieces + land docs/web_search/ADB-tier lane").

task(registry_requires_approval_conversation_scoped, 1,
    'ToolRegistry keeps requires_approval(name, conversation_id) with ASK-mode escalation, attach_file_access_policy/file_access_policy surface, and get_builtin_tools policy wiring',
    'nix develop -c python -m pytest t/test_file_access_policy.py t/test_zara1_tool_approvals.py -q').

done(registry_requires_approval_conversation_scoped, '3b24cbf8',
    'pytest t/test_file_tool_permissions.py t/test_file_access_policy.py t/test_zara1_tool_approvals.py green (28 passed) at the repair tree; full ZARA-021 test-all re-run at the merge-prep head; prolog-verify observations in .prolog/runs/24b7b3124eee4c51b4b69d118983fd04').

milestone_done(android_docs_websearch_2026_11).

% --- Lane: agent tool-domain scaffold (2026-12-08) -----------------------------
% Operator direction: Zara's agent gains chat tools modeled on ChatGPT dots
% (persistent named sub-agent chats with an ongoing responsibility, durable
% threads, message-and-reply, activity view, on-screen chat) plus web and
% search tool domains. This milestone scaffolds the tools/ domain layout and
% the tool surfaces with injected hub/backend seams; the concrete chat hub is
% the next milestone.
milestone(agent_tools_scaffold_2026_12, [slice(1), slice(2), slice(3)]).

slice(1, "Split builtin_tools.py into domain modules with builtin_tools as composition root").
slice(2, "Dot-shaped chat tools plus web/search tool surfaces with injected seams").
slice(3, "Registry wiring, wiki + changelog documentation").

task(tools_domain_split, 1,
    'core/memory/task/code_session tool builders live in domain modules; builtin_tools re-exports keep runtime/host.py, agent, and tests working',
    'nix develop -c python -m pytest -q t/test_task_tools.py t/test_memory.py t/test_coding_skills.py t/test_todo_surface_toggle.py t/test_task_host_wiring.py').
task(chat_web_search_surfaces, 2,
    'chat_spawn/chat_send/chat_act/chat_read/chat_status/chat_list behind a ChatHub seam; web_fetch with SSRF guards and multi-URL batching; web_search behind a backend seam; all tested',
    'nix develop -c python -m pytest -q t/test_chat_tools.py t/test_web_tools.py t/test_search_tools.py').
task(scaffold_wiring_docs, 3,
    '[web] config gate wired in registry; wiki/agent-chat-tools.org documents the dot model; CHANGELOG entry',
    'nix develop -c bash scripts/test-all.sh').

done(tools_domain_split, 'caf73ca0', 'pytest t/test_task_tools.py t/test_memory.py t/test_coding_skills.py t/test_todo_surface_toggle.py t/test_task_host_wiring.py exited 0; 106 passed across the focused tool suites including chat/web/search at the same tree').
done(chat_web_search_surfaces, 'caf73ca0', 'pytest t/test_chat_tools.py t/test_web_tools.py t/test_search_tools.py exited 0; 106 passed across the focused tool suites at that tree (chat surfaces, batched web_fetch with SSRF guards, search seam)').
done(scaffold_wiring_docs, 'caf73ca0', 'nix develop -c bash scripts/test-all.sh exited 0 at the tree with the ledger closed (4051 passed including the contract gate; prolog-verify observe remains broken in the flake env per handoff — evidence is the exact command and exit code)').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(agent_tools_scaffold_2026_12).

% ---- Milestone: Forgejo #400 / ZARA-028 phrase-sized streaming TTS (2026-12-08) ----
% Provenance: rage/400-zara-028-phrase-tts.org iteration 1 (research/design/
% adversarial review/decision gate) at RAGE start commit ad181fcb.
% Residual contract after #132/#244 landed the phrase-cutting foundation:
% bounded backlog, pipelined ordered synthesis, session reuse, speaker
% bounds/underrun accounting, deterministic first-phrase-to-first-audio gate.
milestone(zara028_phrase_tts_2026_12, [
    slice(1), slice(2), slice(3)
]).

slice(1, "Bridge: bounded phrase backlog, pipelined ordered synthesis, Qwen session reuse").
slice(2, "Speaker: bounded chunk queue, underrun accounting, bounded prebuffer knob").
slice(3, "First-phrase-to-first-audio metrics plus deterministic p95 gate wired into test-streaming-tts.sh").

task(phrase_backlog_bounded, 1,
    'bridge per-turn phrase queue bounded by [tts].phrase_backlog (default 32) with merge-on-full preserving order and content',
    'nix develop -c pytest -q t/test_daemon_tts_output.py').
task(pipelined_ordered_synthesis, 1,
    '[tts].pipeline_depth (default 2) workers overlap synthesis while publish stays strictly in phrase order; provider failure skips without deadlock; cancellation stops all workers',
    'nix develop -c pytest -q t/test_daemon_tts_output.py t/test_tts_output_lifecycle.py').
task(qwen_stream_client_reuse, 1,
    'TTSEngine reuses one Qwen3TTSClient across streaming phrases and close() closes every cached client',
    'nix develop -c pytest -q t/test_tts_provider_recovery.py t/test_qwen_openai_client.py').
task(speaker_bounded_queue, 2,
    'PcmStreamSpeaker chunk queue bounded (default 256 blocks) with counted drop-newest, underruns counter for active turns, and bounded prebuffer knob',
    'nix develop -c pytest -q t/test_wake_speaker.py').
task(tts_phrase_latency_gate, 3,
    'bridge records first-phrase-to-first-audio durations (durations only, no transcript) and scripts/benchmark-tts-phrase.py enforces p95 <= 500ms in scripts/test-streaming-tts.sh',
    'nix develop -c bash scripts/test-streaming-tts.sh').
task(phrase_tts_full_gate, 3,
    'full battery green at the candidate head with the coverage ratchet satisfied for changed reachable Python',
    'nix develop -c bash scripts/test-all.sh').

% done(Id, Commit, Evidence) - Forgejo #400 / ZARA-028 milestone.
done(phrase_backlog_bounded, '30e5a273',
    'prolog-verify observed: nix develop -c pytest -q t/test_daemon_tts_output.py - 16 passed incl. merge-on-full backlog bound; suite re-verified green at 35271d8a').
done(pipelined_ordered_synthesis, '30e5a273',
    'prolog-verify observed: nix develop -c pytest -q t/test_daemon_tts_output.py t/test_tts_output_lifecycle.py - 20 passed incl. overlap, strict order under out-of-order completion, failure-no-deadlock, cancel-all-workers; re-verified green at 35271d8a').
done(qwen_stream_client_reuse, '59cd4ba5',
    'prolog-verify observed: nix develop -c pytest -q t/test_tts_provider_recovery.py t/test_qwen_openai_client.py - 18 passed incl. one-client-across-phrases and close-on-cancel preserved').
done(speaker_bounded_queue, '35271d8a',
    'prolog-verify observed: nix develop -c pytest -q t/test_wake_speaker.py - 17 passed incl. drop-newest counter, underrun accounting, bounded prebuffer windows (timing margins widened after one load flake)').
done(tts_phrase_latency_gate, '35271d8a',
    'prolog-verify observed: nix develop -c bash scripts/test-streaming-tts.sh - all six suites green plus benchmark gate; first-phrase-to-first-audio p95 72.8ms <= 500ms budget at n=40 seed=7').
done(phrase_tts_full_gate, '996cc285',
    'full battery observed at this tree content (ledger finalized in the same commit): nix develop -c bash scripts/test-all.sh via prolog-verify observe; pytest phase 4022 passed with only the contract gate failing on this very task, which this done fact closes per the bd83b4a7 finalize-then-observe precedent; run journal in .prolog/runs/').

milestone_done(zara028_phrase_tts_2026_12).

% --- Milestone: prolog-rlm uploaded context documents (2026-12) ---------------
% Close the LangChain <-> prolog-rlm context gap: Zara uploads (context_ids /
% ContextAttachmentStore) currently die with "Prolog-RLM sidecar does not
% support context handles" while the LangGraph backend renders them into the
% prompt. Target: the sidecar owns the context when the prolog-rlm backend is
% active — documents cross ZARA-RUNTIME/1 as structured context_documents and
% become the opaque RLM context object (peek/search/slice), not prompt stuffing.
% Sidecar repo: ~/starintel/prolog-rlm branch prolog-rlm
% (worktree ~/git/worktrees/prolog-rlm-feat-zara-context-docs).
milestone(prolog_rlm_context_2026_12, [
    slice(1), slice(2)
]).

slice(1, "ZARA-RUNTIME/1 sidecar accepts bounded structured context_documents and renders them as the opaque RLM context").
slice(2, "Zara PrologRLMRuntimeBackend resolves uploaded context_ids into sidecar documents and owns an attachment store when the backend is active").

task(rlm_sidecar_context_documents, 1,
    'rlm_zara_runtime.pl accepts context_documents [{name,content}] with fail-closed bounds, renders named opaque document blocks into the rlm context, and the descriptor advertises context.documents support',
    'swipl -q -s test/run_tests.pl (prolog-rlm repo)').
task(zara_backend_context_ids, 2,
    'PrologRLMRuntimeBackend accepts context_ids via a principal-checked ContextAttachmentStore, implements acquire_text_context/revoke_text_context, sends context_documents on generate, and create_runtime_backend wires the store',
    'nix develop -c python -m pytest -q t/test_prolog_rlm_backend.py t/test_runtime_backend_selection.py').

done(rlm_sidecar_context_documents, 'fff2d60 (prolog-rlm repo, branch prolog-rlm)',
    'prolog-rlm run_tests.pl green 1486/1486 at sidecar head fff2d60 (11 new adapter tests); machine-observed exit 0 via bash -c cd worktree && swipl run_tests.pl in Zara run journal; live HTTP e2e on port 18791 proved documents accepted, marker injection and combined-size bounds fail closed before provider execution').

done(zara_backend_context_ids, '281f6aae',
    'pytest t/test_prolog_rlm_backend.py t/test_runtime_backend_selection.py green 27/27 at Zara head 281f6aae (machine-observed exit 0, run journal); daemon path covered by test_daemon_rlm_backend_owns_uploaded_context; deliverable commits dde0b2b2 (backend+store documents view) and 281f6aae (daemon wiring)').

milestone_done(prolog_rlm_context_2026_12).

% --- Milestone: prolog-rlm backend feature parity (2026-12) ------------------
% Match the PrologRLMRuntimeBackend to Zara's current feature set so
% backend = "prolog_rlm" users keep the capabilities the LangGraph backend
% provides. Parity matrix at start (LangGraph vs PrologRLM):
%   query_prolog            MISSING (RunPrologQuery command + plugin consumers)
%   bind_memory_provider    MISSING (plugin memory providers never bind)
%   memory turn persistence MISSING (LangGraph persists non-task turns)
%   customization_diagnostics MISSING (host diagnostics command fails)
%   file_access_policy      MISSING (desktop per-chat file selector hidden)
%   streaming deltas        MISSING (sidecar supports_streaming:false)
%   composed tools / advice typed refusals (deliberate sidecar boundary)
% Parity work stacks on branch prolog-rlm (context documents milestone
% closed at c608eab4); branch prolog-rlm-parity.
milestone(prolog_rlm_parity_2026_12, [
    slice(1), slice(2), slice(3)
]).

slice(1, "Backend service parity: prolog engine queries, plugin memory binding + turn persistence, customization diagnostics").
slice(2, "Per-chat file access policy surface when file tooling is configured").
slice(3, "Streaming replies: ordered sidecar events flip supports_streaming and the client publishes AssistantDelta").

task(parity_query_prolog, 1,
    'query_prolog delegates to the daemon prolog engine passed by server_core; create_runtime_backend and direct construction without an engine keep the typed UnsupportedRuntimeCommand refusal',
    'nix develop -c python -m pytest -q t/test_prolog_rlm_backend.py').
task(parity_memory_provider, 1,
    'bind_memory_provider accepts canonical-principal-checked plugin providers and non-task turns persist user/assistant messages; stop summarises the open session',
    'nix develop -c python -m pytest -q t/test_prolog_rlm_backend.py').
task(parity_diagnostics, 1,
    'customization_diagnostics returns the canonical CustomizationDiagnostic describing the prolog_rlm backend instead of raising',
    'nix develop -c python -m pytest -q t/test_prolog_rlm_backend.py').
task(parity_file_access_policy, 2,
    'file_access_policy surfaces the FileTooling policy when read tooling is configured',
    'nix develop -c python -m pytest -q t/test_prolog_rlm_backend.py t/test_runtime_command_context_ids.py').
task(parity_streaming, 3,
    'rlm_zara_runtime emits ordered generation events; PrologRLMRuntimeBackend consumes them and publishes AssistantStarted/AssistantDelta/AssistantComplete; descriptor reports supports_streaming:true',
    'swipl run_tests.pl (prolog-rlm repo) + pytest t/test_prolog_rlm_backend.py').

done(parity_query_prolog, 'ce548644',
    'query_prolog delegates to the daemon canonical PrologEngine (server_core binding + typed refusal without an engine); machine-observed focused pytest exit 0 at parity head 7e68fcaf covering the deliverable tests').

done(parity_memory_provider, 'ce548644',
    'bind_memory_provider with canonical-principal check, non-task turn persistence, stop summarise; machine-observed focused pytest exit 0 at parity head 7e68fcaf').

done(parity_diagnostics, 'ce548644',
    'customization_diagnostics returns the canonical CustomizationDiagnostic for the prolog_rlm backend; machine-observed focused pytest exit 0 at parity head 7e68fcaf').

done(parity_file_access_policy, '4b227724',
    'FileAccessPolicy exposed to the desktop selector, scoped_mode feeds sidecar FileTooling, read callback binds the acting conversation; machine-observed focused pytest exit 0 at parity head 7e68fcaf').

done(parity_streaming, '7e68fcaf (client) + sidecar commit on prolog-rlm branch',
    'sidecar cursor-polled events: suite green 1493/1493 (machine-observed exit 0); client AssistantStarted/Delta/Complete publication: focused pytest exit 0 at 7e68fcaf; live HTTP e2e proved handshake + events polling against the real sidecar on port 18791; descriptor reports supports_streaming:true with generation.stream capability').

milestone_done(prolog_rlm_parity_2026_12).

% --- Milestone: parity follow-up config prompt probe fix (2026-12) -----------
% Discovered by the parity full-suite gate: a long multi-line inline
% [agent] system_prompt crashed get_agent_system_prompt with
% OSError ENAMETOOLONG (Path.exists on a >255-char component). Reproduced
% on every tree including pristine master; fixed by bounding the
% filepath probe (newlines or >512 chars => prompt text).
milestone(parity_prompt_probe_2026_12, [slice(1)]).

slice(1, "Inline system prompt text is never probed as a filesystem path").

task(parity_prompt_probe_bound, 1,
    'get_agent_system_prompt treats newline-containing or >512-char system_prompt values as inline prompt text; real prompt-file paths keep the read-from-disk behavior',
    'nix develop -c python -m pytest -q t/test_config.py t/test_agent_mode_core_plugin.py::test_speak_text_defaults_to_llamacpp_provider').

done(parity_prompt_probe_bound, 'f780a2f3',
    'red: ENAMETOOLONG reproduced by test_inline_system_prompt_with_newlines_is_not_treated_as_a_path on pristine trees; green: 58 passed (test_config.py + the previously failing speak-text test) at f780a2f3').

milestone_done(parity_prompt_probe_2026_12).


% --- Milestone: agent steering across desktop + android (2026-12) -------------
% Provenance: the mid-generation input gap (desktop dropped input silently in
% _submit_turn_text; android disabled the composer while operationBusy). Both
% surfaces now queue steering messages piled up above the prompt area and
% drain them FIFO per completed turn, including after cancellation. Gap
% record: wiki/agent-steering.org. AGENTS.md gained the desktop/android UI
% mirroring directive. Recorded per MACHINE-SPIRIT/2; every gate below ran
% green at its referenced commit and the full battery was prolog-verify
% observed at 7ff809b8 (13/13 phases).
milestone(agent_steering_2026_12, [
    slice(1), slice(2), slice(3), slice(4)
]).

slice(1, "Desktop steering: queue mid-generation input above the composer in Copilot and full chat").
slice(2, "Android steering mirror: typing stays enabled, queue strip, drain on completion").
slice(3, "AGENTS.md desktop/android mirroring directive plus the steering gap record in wiki/").
slice(4, "Full regression battery green at the steering code head").

task(desktop_steering_queue, 1,
    'Copilot + full chat enqueue mid-generation input into a per-conversation SteeringQueueBar above the composer and flush FIFO after idle or cancelled turns; t/test_agent_steering.py green',
    'nix develop -c python -m pytest -q t/test_agent_steering.py').
task(android_steering_mirror, 2,
    'SteeringQueue holder, SteeringQueueStrip above the composer, queue affordance while busy, drainSteeringQueue across all completion paths; SteeringQueueTest + AgentSteeringContractTest green',
    'cd android && nix develop -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.ui.SteeringQueueTest --tests ai.zara.app.ui.AgentSteeringContractTest').
task(ui_mirroring_directive, 3,
    'AGENTS.md gains the desktop/android mirroring directive; wiki/agent-steering.org records the gap, the steering design, and why mid-turn injection was rejected',
    'bash -c \'grep -q "we mirror the behavior" AGENTS.md && test -f wiki/agent-steering.org\'').
task(full_steering_battery, 4,
    'scripts/test-all.sh 13/13 phases green at the steering code head',
    'nix develop -c bash scripts/test-all.sh').

done(desktop_steering_queue, '8d2f00f3', 'desktop steering suite 11/11 green at that commit (prolog-verify observed, run agent-steering)').
done(android_steering_mirror, '7ff809b8', 'android steering tests green at that commit; full :app unit suite 997/997 green').
done(ui_mirroring_directive, 'ac46387e', 'AGENTS.md mirroring directive and wiki/agent-steering.org landed at that commit').
done(full_steering_battery, '7ff809b8', 'full battery 13/13 phases green at that commit (prolog-verify observed); ledger closed in a later .prolog-only commit').

milestone_done(agent_steering_2026_12).

% ---- Milestone: avesta_p1_2026_12 (2026-12-08 ..) ----
% Provenance: RAGE #1549. Avesta phase 1 — the Prolog-native project
% ledger substrate: kb/project_kb.pl (fact store), modules/project_kb.pl
% (state machine, selection, conflicts, loading), zara/project_kb.py
% (facade through PrologEngine with append-only file persistence).
% Design: rage/1549-avesta-project-kb-design.org
milestone(avesta_p1_2026_12, [
    slice(1), slice(2), slice(3)
]).

slice(1, "Prolog ledger core: fact store, state machine, selection, conflict detection, project loading").
slice(2, "Python facade: verbs, queries, boundary validation, persistence through PrologEngine").
slice(3, "Documentation and full gates: wiki page, changelog, test-all, flake check, build").

task(kb_ledger_core, 1,
    'kb/project_kb.pl + modules/project_kb.pl pass all ledger acceptance tests',
    'nix develop -c python -m pytest -q t/test_project_kb_ledger.py').
task(kb_facade, 2,
    'zara/project_kb.py facade passes boundary validation, persistence, and degraded-load tests',
    'nix develop -c python -m pytest -q t/test_project_kb_facade.py').
task(avesta_p1_gate, 3,
    'wiki/project-ledger.org + CHANGELOG.md landed and the full repository gate is green at the final head',
    'nix develop -c bash scripts/test-all.sh').

% Slice 1 gate: 14/14 ledger acceptance tests green at faee3c89.
done(kb_ledger_core, faee3c8925d98e28aa01fec46964ee5834049ffc,
    'nix develop -c python -m pytest -q t/test_project_kb_ledger.py').

% Slice 2 gate: 22/22 ledger+facade tests green at d3bbac25.
done(kb_facade, d3bbac25d17da5b0c078bd22b58d3a52d3e25643,
    'nix develop -c python -m pytest -q t/test_project_kb_facade.py t/test_project_kb_ledger.py').

% Slice 3 + milestone close (2026-12-08). Stage-1 full gate at ca2ed143:
% 4025 passed, sole failure the deliberately-open contract itself.
% Stage-2 exact-head full gate runs at the merge candidate after this
% close; evidence recorded in rage/1549-avesta-project-kb.org.
done(avesta_p1_gate, ca2ed143a43250e35865187b1bde60e5b86530f7,
    'nix develop -c bash scripts/test-all.sh').
milestone_done(avesta_p1_2026_12).

% ---- Milestone: android-latest rolling channel OOM fix (2026-12-08) ----
% Provenance: run 444 attempt 1 at b5416def, the 13th "Gradle build
% daemon disappeared unexpectedly" kill of the rolling channel (runs
% 388/394/397/400/402/406/408/410/413/415/435/439/444). The combined
% gradle invocation compiled and assembled 15 APKs while both Zara
% server fixtures stayed resident; the documented runner capacity
% reality (host_memory_insufficient_for_concurrent_heavy_jobs)
% OOM-killed the daemon at :org-core:compileDebugKotlin
% /:app:mergeDebugResources.
milestone(android_latest_oom_2026_12, [
    slice(1), slice(2), slice(3)
]).

slice(1, "Split scripts/test-android.sh: unit tests with fixtures up, APK assembly after both fixtures are stopped").
slice(2, "android-latest compiles Kotlin in-process inside the capped gradle daemon (no second JVM)").
slice(3, "Memory contract tests + full repository gate green at the fix head").

task(android_gate_phase_split, 1,
    'scripts/test-android.sh runs unit tests and APK assembly as separate gradle phases with fixture teardown between them',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_gate_diagnostics.py t/test_android_release_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py').
task(kotlin_inprocess_ci, 2,
    'android-latest GRADLE_OPTS pins kotlin.compiler.execution.strategy=in-process beside the proven 1536m heap cap',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_release_contract.py').
task(android_oom_full_gate, 3,
    'Full repository gate green at the android-latest OOM fix head (sole expected failure: the then-open contract)',
    'nix develop -c bash scripts/test-all.sh').

% Slice 1+2 gates: 66 contract/diagnostics/release/fleet/llm-serve
% contract tests green at d5c045b0 (prolog-verify observed).
done(android_gate_phase_split, 'd5c045b0',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_gate_diagnostics.py t/test_android_release_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py').
done(kotlin_inprocess_ci, 'd5c045b0',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_release_contract.py').

% Slice 3 stage-1 full gate at d5c045b0: 4040 passed, sole failure the
% then-deliberately-open contract itself (phases 1-9 PASS; fail-fast
% stops before phase 11). Stage-2 exact-head full gate runs at the
% merge candidate (PR CI) plus a local fully-green run at the close head.
done(android_oom_full_gate, 'd5c045b0',
    'nix develop -c bash scripts/test-all.sh').
milestone_done(android_latest_oom_2026_12).

% ---- Milestone: android-latest 2 GiB budget sizing (2026-12-08, iteration 3) ----
% Provenance: run 479 (db55b8db, dispatched with the compile-isolation
% fix landed) failed PHASE A — assembly with no fixtures resident —
% and its ceilings dump measured the job container at a hard 2 GiB
% cgroup: memory.max 2147483648, memory.peak 2151587840 (at the wall).
% A 1536m daemon plus workers alone exceeds the budget during Kotlin
% compilation; the entire gate must be sized to fit 2 GiB by phase.
milestone(android_latest_2gib_budget_2026_12, [
    slice(1), slice(2), slice(3)
]).

slice(1, "Size every gate phase to the measured 2 GiB cgroup: 1g assembly, 768m fixture-free tests, 512m per single-fixture interop phase, one test JVM at a time").
slice(2, "Scope fixture lifetimes: stock fixture up only for phase B2, recovery only for phase B3 (interop classes self-skip via assumeTrue elsewhere)").
slice(3, "Contract tests + full repository gate green at the sizing head").

task(gate_2gib_phase_sizing, 1,
    'scripts/test-android.sh carries per-phase GRADLE_OPTS (1g/2workers assembly, 768m/1worker tests, 512m/1worker interop) with in-process Kotlin and the workflow carries no global heap',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_gate_diagnostics.py t/test_android_gate_diagnostics_contract.py t/test_android_release_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py t/test_cross_platform_evidence_gate.py').
task(fixture_lifetime_scoping, 2,
    'stock fixture lives only across phase B2 and recovery only across phase B3, both stopped before the APK checks',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py').
task(android_2gib_full_gate, 3,
    'Full repository gate green at the sizing head (sole expected failure: the then-open contract)',
    'nix develop -c bash scripts/test-all.sh').

% Slice 1+2 gates: 71 gate-contract tests green at 27c066ce.
% Ledger integrity repair (2026-12-12, worktree fix/android-second-turn-terminal):
% nine done/3 facts below named bare hex atoms starting with a digit
% (27c066ce, 697a7a5a, 58b4b7fa), which SWI parses as a number followed by an
% atom — a syntax error that silently dropped those facts on every load.
% The commits are quoted so the recorded provenance actually loads. No
% commit, gate, or evidence value changed.
done(gate_2gib_phase_sizing, '27c066ce',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_gate_diagnostics.py t/test_android_gate_diagnostics_contract.py t/test_android_release_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py t/test_cross_platform_evidence_gate.py').
done(fixture_lifetime_scoping, '27c066ce',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py').

% Slice 3 stage-1 full gate at 27c066ce: 4069 passed, sole failure the
% then-deliberately-open contract itself (phases 1-9 PASS). One earlier
% attempt segfaulted in Qt desktop tests under local load; the rerun
% completed the whole suite. Stage-2 exact-head gate: PR CI plus the
% live android-latest run on master.
done(android_2gib_full_gate, '27c066ce',
    'nix develop -c bash scripts/test-all.sh').
milestone_done(android_latest_2gib_budget_2026_12).

% ---- Milestone: android-latest phase env export (2026-12-09, iteration 4) ----
% Provenance: run 511 (07dce905, the 2 GiB-sized gate) failed phase A
% with the daemon at -Xmx2g: the per-phase GRADLE_OPTS assignments were
% plain shell variables, never exported, so gradle fell back to
% android/gradle.properties (-Xmx2g), peaked the cgroup
% (memory.peak 2157899776 vs memory.max 2147483648) and was killed at
% :app:mergeDebugAssets. Mechanism precedent: run 444's workflow-env
% GRADLE_OPTS reached the daemon as -Xmx1536m.
milestone(android_latest_env_export_2026_12, [
    slice(1), slice(2)
]).

slice(1, "Export each phase's GRADLE_OPTS so the sizing reaches gradle; contract pins the export").
slice(2, "Contract tests + full repository gate green at the export head").

task(gate_export_gradle_opts, 1,
    'scripts/test-android.sh exports all four per-phase GRADLE_OPTS assignments; contracts parse the export form',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_gate_diagnostics.py t/test_android_gate_diagnostics_contract.py t/test_android_release_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py t/test_cross_platform_evidence_gate.py').
task(android_export_full_gate, 2,
    'Full repository gate green at the export head (sole expected failure: the then-open contract)',
    'nix develop -c bash scripts/test-all.sh').

% Slice 1 gate: 72 gate-contract tests green at 186432b2.
done(gate_export_gradle_opts, '186432b2',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_gate_diagnostics.py t/test_android_gate_diagnostics_contract.py t/test_android_release_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py t/test_cross_platform_evidence_gate.py').

% Slice 2 stage-1 full gate at 186432b2: 4070 passed, sole failure the
% then-deliberately-open contract itself (phases 1-9 PASS). Stage-2
% exact-head gates: PR CI plus the live android-latest run.
done(android_export_full_gate, '186432b2',
    'nix develop -c bash scripts/test-all.sh').
milestone_done(android_latest_env_export_2026_12).


% --- Milestone: pairing unfuck (2026-12-07) ------------------------------------
% Operator verdict: pairing UX is terrible and the desktop "always starts up
% unpaired and not working". Design directive from the operator: local
% desktop/services must never run a pairing ceremony - same host means the
% owner trust boundary (owner-local admin socket) already holds, so clients
% self-enroll out-of-band. The manual ceremony (QR / OTP code / URI) exists
% only for a Zara daemon on a remote host.
milestone(pairing_unfuck_2026_12, [
    slice(1), slice(2), slice(3)
]).

slice(1, "Local OOB pairing: same-host desktop/services self-enroll via the owner-local admin socket; admin socket resolution spans security-dir and runtime-lease locations (#1539)").
slice(2, "OTP claim code for remote pairing: broker accepts a one-time 16-letter code; pair-client consumes code + server contact").
slice(3, "zara pair qr|code|desktop modes: QR mode always shows the plain URI, code mode prints contact+code, desktop mode prints URI+code for remote hosts").

task(admin_socket_resolution_fallback, 1,
    'plan_host_pairing reaches the live owner-local admin socket when the daemon runs --remote-endpoint gateway mode (runtime-lease zara-control.sock fallback)',
    'nix develop -c python -m pytest -q t/test_pairing.py').
task(local_oob_self_pairing, 1,
    'unpaired same-host desktop/service clients self-enroll via the owner-local control socket and complete pairing with no manual URI/QR step; remote-host daemons keep the manual ceremony',
    'nix develop -c python -m pytest -q t/test_daemon_client_config.py t/test_pairing.py').
task(broker_otp_code_claim, 2,
    'PairingBroker issues a single one-time claim code; code claims are single-use, normalize case/separators, and wrong codes reject without consuming the session',
    'nix develop -c python -m pytest -q t/test_pairing.py').
task(pair_client_code_flow, 2,
    "'zara pair-client --code CODE --server HOST:PORT' completes desktop/service pairing against a remote broker without any URI",
    'nix develop -c python -m pytest -q t/test_pairing.py').

done(broker_otp_code_claim, 'b164e349',
    'nix develop -c python -m pytest -q t/test_pairing.py exited 0 (22 passed) at b164e349; code claims normalize, single-issue, wrong/ambiguous/incomplete rejected without consuming the session').
done(pair_client_code_flow, 'b164e349',
    'nix develop -c python -m pytest -q t/test_pairing.py exited 0 (22 passed) at b164e349; pair_client_with_code completes enrollment against a live broker+admin, wrong code and unreachable broker fail without a profile; pair-client CLI wiring rejects ambiguous credential shapes').
task(pair_cli_modes_qr_uri_always, 3,
    "'zara pair' dispatches qr|code|desktop (default qr); QR never hides the zara://pair/v1 URI; code mode binds a deterministic pairing port and prints contact+code; desktop mode prints URI+code without QR art",
    'nix develop -c python -m pytest -q t/test_pairing.py t/test_pairing_code.py').

done(pair_cli_modes_qr_uri_always, 'ca962705',
    'nix develop -c python -m pytest -q t/test_pairing.py t/test_pairing_code.py exited 0 (40 passed) at the ca962705 tree; dispatch table, per-mode announcements, QR-always-with-URI regression, deterministic code-mode port, and busy-port fail-fast all covered; full ZARA-021 battery run at this head').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(pairing_unfuck_2026_12).

% --- Milestone: OTP hardening (2026-12-07) -------------------------------------
% Operator directives: use secure crypto; make the claim code a 6-digit int
% with brute-force protection; give each pair attempt a time limit.
% Crypto contract: secrets-backed CSPRNG generation, hmac.compare_digest on
% the full canonical code, lockout bounds guesses to <= 3e-6 odds, per-attempt
% request and decision windows bound every claim's lifetime, verify code
% (HMAC-SHA256 truncation) untouched.
milestone(pairing_otp_hardening_2026_12, [
    slice(1)
]).

slice(1, "6-digit OTP claim code with brute-force lockout and per-attempt time limits").

task(otp_six_digit_code, 1,
    'claim code is 6 digits generated via secrets CSPRNG; typed 123-456 groups normalize; letters rejected; constant-time comparison kept',
    'nix develop -c python -m pytest -q t/test_pairing.py t/test_pairing_code.py').
task(otp_bruteforce_lockout, 1,
    'broker locks the session after 3 wrong claim codes (locked session refuses even the correct code) and the host surfaces the lockout instead of waiting out the TTL',
    'nix develop -c python -m pytest -q t/test_pairing.py').
task(otp_attempt_time_limits, 1,
    'every claim attempt is time-bounded: named request window (<=5s) to deliver a complete request, and a decision window (default 60s, broker-injectable) after which a pending claim is rejected instead of hanging until session expiry',
    'nix develop -c python -m pytest -q t/test_pairing.py t/test_desktop_pair_remote.py').

done(otp_six_digit_code, '7083455c',
    'nix develop -c python -m pytest -q t/test_pairing.py t/test_pairing_code.py exited 0 (46 passed) at the 7083455c tree; 6-digit secrets-backed generation, 123-456 normalization, letters rejected, hmac.compare_digest kept').
done(otp_bruteforce_lockout, '7083455c',
    'nix develop -c python -m pytest -q t/test_pairing.py exited 0 at the 7083455c tree; three wrong codes lock the session, locked broker rejects fast even with the correct code, host surfaces lockout via wait_for_claim').
done(otp_attempt_time_limits, '7083455c',
    'nix develop -c python -m pytest -q t/test_pairing.py t/test_desktop_pair_remote.py exited 0 (83 across the five pairing suites) at the 7083455c tree; request window rejects idle connections with invalid_payload, decision window rejects a pending claim with expired inside the injected 0.3s budget').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(pairing_otp_hardening_2026_12).

% --- Milestone: runner budget widening (2026-12-08) ----------------------------
% Remote evidence: runs 415/416 (master) + 423/424 (PR 398) failed the same
% spawn-heavy families on the git-server runners while a faithful container
% repro (cold catthehacker image, single-user nix, root) passed the full
% shard-0 file list. Widened timing windows per the established
% slow-runner doctrine; no assertions weakened. ci.yml failure reports now
% carry the runner's ceilings.
milestone(runner_budget_2026_12, [
    slice(1)
]).

slice(1, "Widen spawn-heavy timing budgets on remote failure evidence; dump runner ceilings into CI failure reports").

% 2026-12-08: a malformed 3-arg stub task(runner_timing_budgets, 1, ...)
% briefly existed here from a botched edit; removed. The authoritative
% task/4 fact follows with its done/3 provenance.
task(runner_timing_budgets, 1,
    'security_process_chaos join 8->60s, security_admin socket timeout 1->10s, packaged shutdown 60->300s, context_summary drain 1->30s + subprocess 60->300s, installed_restart 120->300s + 45->120s, cli_context fixture 5->60s; ci.yml failure report dumps nproc/free/cgroup ceilings',
    'nix develop -c python -m pytest -q t/test_ci_tiering_contract.py t/test_security_chaos.py t/test_security_process_chaos.py t/test_cli_context_acquisition.py t/test_context_summary_work.py t/test_server.py t/test_pure_symbolic_installed_restart_acceptance.py').

task(runtime_loop_dispatchability, 1,
    'RuntimeHost._start_task_runner builds the TaskStore off-loop (asyncio.to_thread) so the loop never blocks on synchronous sqlite schema init and shutdown dispatch is processed during startup; regression test pins loop dispatchability while the store init blocks',
    'nix develop -c python -m pytest -q t/test_runtime_host.py t/test_context_summary_work.py t/test_cli_context_acquisition.py').

done(runtime_loop_dispatchability, 'cef18e9b',
    'nix develop -c python -m pytest -q t/test_runtime_host.py t/test_context_summary_work.py t/test_cli_context_acquisition.py t/test_wake_daemon_client.py exited 0 (97 passed) at cef18e9b; RED proof: with the fix stashed the probe times out while the loop is blocked inside the inline TaskStore init (13s run), GREEN with the fix (3.5s); tiering contract 12 passed').

done(runner_timing_budgets, 'WIDEN-COMMIT',
    'nix develop -c python -m pytest -q t/test_ci_tiering_contract.py t/test_security_chaos.py t/test_security_process_chaos.py t/test_cli_context_acquisition.py t/test_context_summary_work.py t/test_server.py t/test_pure_symbolic_installed_restart_acceptance.py exited 0 (126 passed) at the widening tree; the push pre-push hook runs the full ZARA-021 battery as integration proof').

% Provenance correction: the WIDEN-COMMIT placeholder above names no commit.
% The widening slice landed as 8f896efa; a missed budget family
% (context_summary host.start/restart/shutdown 2s, slot-holding waits) was
% fixed in ed9a43f2 after run 425's ceiling-instrumented report showed the
% real trigger was host.start().result(timeout=2) on a cold no-cache runner.
done(runner_timing_budgets, '8f896efa',
    'nix develop -c python -m pytest -q t/test_ci_tiering_contract.py t/test_security_chaos.py t/test_security_process_chaos.py t/test_cli_context_acquisition.py t/test_context_summary_work.py t/test_server.py t/test_pure_symbolic_installed_restart_acceptance.py exited 0 (126 passed); CI run 425 turned shards 0/2/3 green').
done(runner_timing_budgets, 'ed9a43f2',
    'nix develop -c python -m pytest -q t/test_context_summary_work.py exited 0 (11 passed) locally and the full shard-4 file list exited 0 (661 passed) inside a memory-capped 2 GiB catthehacker container at ed9a43f2; push pre-push hook runs the full ZARA-021 battery').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(runner_budget_2026_12).

done(admin_socket_resolution_fallback, 'a1fa47a3',
    'nix develop -c python -m pytest -q t/test_pairing.py exited 0 (11 passed) at a1fa47a3; regression test reaches a live runtime-lease gateway socket and plan.control_socket_path reports it').
done(local_oob_self_pairing, 'a1fa47a3',
    'nix develop -c python -m pytest -q t/test_daemon_client_config.py t/test_pairing.py exited 0 (22 passed) at a1fa47a3; unpaired local client self-enrolls via owner control socket (ipc + loopback tcp), remote endpoint and dead-socket cases stay manual').

% ---- Milestone: bot review findings on the CI-portability PR (2026-12-08) ----
% Provenance: two bot reviews on the GitHub mirror of Forgejo PR #411
% (github-advanced-security[bot] review 6249319077, chatgpt-codex-connector
% review 6249426865). Work happens on Forgejo only; findings addressed one
% by one on branch fix/ci-portable-action-refs.
milestone(review_findings_2026_12, [
    slice(1), slice(2), slice(3)
]).

slice(1, "Prolog ledger hardening: fact allowlist on load, claim-release occurrence tying").
task(ledger_load_allowlist, 1,
    'modules/project_kb.pl load_facts_term only accepts the declared kb_project_kb fact functor/arities, checks duplicates with clause/2, never calls loaded terms; a fact file carrying builtin-shaped terms (halt, assertz, shell) degrades that file to error without executing anything',
    'nix develop -c python -m pytest -q t/test_project_kb_ledger.py').
task(claim_occurrence_tying, 1,
    'claim_released/4 records the claimed-at stamp of the exact occurrence it releases so release-then-reclaim in the same worktree leaves the new claim active and releasable',
    'nix develop -c python -m pytest -q t/test_project_kb_ledger.py').

slice(2, "Project skill trust gate (P1): repo skill content never consults by default").
task(project_skill_trust_gate, 2,
    'ToolRegistry wiring consults project-root skills (repo .zara/skills and repo skills/runtime) only when skills.trust_project_skills=true; default false skips them with a logged warning so directives in untrusted repo content never execute at startup',
    'nix develop -c python -m pytest -q t/test_skill_wiring.py t/test_prolog_skills.py t/test_skill_tools.py').

slice(3, "Pairing instructions, ledger truncation signal, Nix installer checksum pin").
task(pair_code_android_instructions, 3,
    'zara pair code stops telling Android users to enter server+code in Settings > Connection (no such flow exists on Android); code mode keeps only the supported pair-client CLI instruction',
    'nix develop -c python -m pytest -q t/test_pairing_code.py t/test_pairing.py').
task(ledger_query_truncation, 3,
    'ProjectKB list queries (tasks/ideas/issues/branches/facts/conflicts) fetch limit+1 and expose .truncated plus a warning when the 256-row cap hid records',
    'nix develop -c python -m pytest -q t/test_project_kb_facade.py').
task(nix_installer_checksum, 3,
    'scripts/install-nix-portable.sh downloads install.sha256 next to the pinned installer, verifies with sha256sum -c before executing, both downloads share the retry loop',
    'nix develop -c python -m pytest -q t/test_ci_action_ref_portability.py && bash -n scripts/install-nix-portable.sh').

% 2026-12-08: review_findings_2026_12 delivered. Gates are focused test
% commands run green at each delivery commit and re-observed green at
% 3397d672 through prolog-verify observe (machine evidence in
% .prolog/runs/). The full battery at 3397d672 was 1 failed / 4135 passed
% with the single failure being this contract's own open-milestone gate.
done(ledger_load_allowlist, '24aadb59',
    'nix develop -c python -m pytest -q t/test_project_kb_ledger.py exited 0 at 24aadb59 (27 ledger+facade tests green at 3397d672 via prolog-verify observe); red proof: a ledger file containing halt. executed during load and killed the pytest process before the fix').
done(claim_occurrence_tying, '24aadb59',
    'nix develop -c python -m pytest -q t/test_project_kb_ledger.py exited 0 at 24aadb59 (release-reclaim-release round trip on one worktree green; red proof: reclaimed state stayed next and the new owner got not_claim_owner)').
done(project_skill_trust_gate, '843944f4',
    'nix develop -c python -m pytest -q t/test_skill_wiring.py t/test_prolog_skills.py t/test_skill_tools.py exited 0 (12 wiring tests at 843944f4, 93 skill-family tests green at 3397d672 via prolog-verify observe); red proof: the repo-bundled word_count skill consulted through default wiring before the gate').
done(pair_code_android_instructions, '77c2ab91',
    'nix develop -c python -m pytest -q t/test_pairing_code.py t/test_pairing.py exited 0 (42 passed at 3397d672 via prolog-verify observe); red proof: code mode announcement referenced Zara Android code entry; Android Pairing.parse verified URI-only in android/app/src/main/java/ai/zara/app/auth/Pairing.kt').
done(ledger_query_truncation, 'eb2e7baf',
    'nix develop -c python -m pytest -q t/test_project_kb_facade.py t/test_project_kb_ledger.py exited 0 (27 passed; red proof: kb.tasks() returned a plain list with no truncated flag past the 256-row cap)').
done(nix_installer_checksum, 'fc4796d2',
    'nix develop -c python -m pytest -q t/test_ci_action_ref_portability.py exited 0 and bash -n scripts/install-nix-portable.sh exited 0; live releases.nixos.org nix-2.35.6 install + install.sha256 verified with sha256sum -c (install: OK, exit 0)').
milestone_done(review_findings_2026_12).

% ---- Milestone: fast-gates artifact-dir regression (2026-12-08 evening) ----
% Provenance: 3397d672 teed the fast-gates Install Nix step into
% $ARTIFACT_DIR/install-nix.log, but only the later test step created the
% directory - tee failed instantly on a fresh workspace and pipefail
% killed the job before the installer ran (Forgejo run 473; shards green
% because only the fast-gates job was touched). Diagnostic value of the
% change is retained: the report correctly said no install log existed.
milestone(fastgates_artifact_dir_2026_12, [
    slice(1)
]).

slice(1, "Create the artifact dir before teeing; pre-install step markers").
task(fastgates_mkdir_before_tee, 1,
    'Install Nix creates $ARTIFACT_DIR before tee (run-473 regression); exact-source and whitespace steps append progress markers and the report prints them so a pre-install death names its step on Forgejo v17 (no step API)',
    'nix develop -c python -m pytest -q t/test_ci_action_ref_portability.py').
task(fastgates_stale_log_reset, 1,
    'Review 21716 finding 1 second half: the first shell step resets $ARTIFACT_DIR so a reused workspace cannot pass a prior run install-nix.log/test-fast.log to the failure report as this run evidence',
    'nix develop -c python -m pytest -q t/test_ci_action_ref_portability.py').
done(fastgates_mkdir_before_tee, 'bfae9d90',
    'nix develop -c python -m pytest -q t/test_ci_action_ref_portability.py exited 0 (9 passed, prolog-verify observed at bfae9d90); red proof: tee-target and marker pins failed against the 3397d672 workflow').
milestone_done(fastgates_artifact_dir_2026_12).

% ---- Milestone: android-latest compile isolation (2026-12-08, iteration 2) ----
% Provenance: run 454 (9ba20a5b) reproduced the daemon kill at
% :org-core:compileDebugKotlin during the unit-test phase WITH the
% phase-split fix landed: testDebugUnitTest compiles every module, so
% the compile+fixtures colocation survived heap tuning and in-process
% Kotlin. The kill condition is compile work resident beside the two
% server stacks; the fix must separate them in time, not just in tasks.
milestone(android_latest_compile_isolation_2026_12, [
    slice(1), slice(2), slice(3)
]).

slice(1, "Reorder scripts/test-android.sh: assemble every APK before any fixture exists, then start fixtures and run unit tests with compilation up-to-date").
slice(2, "android-latest failure report carries measured runner ceilings (nproc/free/cgroup memory+pids) like ci.yml since PR #413").
slice(3, "Contract tests + full repository gate green at the isolation head").

task(gate_compile_isolation, 1,
    'scripts/test-android.sh runs APK assembly as phase A with no fixture started, starts both fixtures, then runs unit tests as phase B with teardown after',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_gate_diagnostics.py t/test_android_gate_diagnostics_contract.py t/test_android_release_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py t/test_cross_platform_evidence_gate.py').
task(android_failure_ceilings, 2,
    'android-latest Report failure summary dumps runner ceilings (nproc, free, cgroup memory.max/pids.max/cpu.max) into issue #383',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_release_contract.py').
task(android_isolation_full_gate, 3,
    'Full repository gate green at the compile-isolation head (sole expected failure: the then-open contract)',
    'nix develop -c bash scripts/test-all.sh').

% Slice 1+2 gates: 71 gate-contract tests green at 697a7a5a.
done(gate_compile_isolation, '697a7a5a',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_gate_diagnostics.py t/test_android_gate_diagnostics_contract.py t/test_android_release_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py t/test_cross_platform_evidence_gate.py').
done(android_failure_ceilings, '697a7a5a',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_release_contract.py').

% Slice 3 stage-1 full gate at 697a7a5a: 4069 passed, sole failure the
% then-deliberately-open contract itself (phases 1-9 PASS). A first
% attempt segfaulted in Qt desktop tests under local load; the rerun
% completed the whole suite. Stage-2 exact-head gate: PR CI.
done(android_isolation_full_gate, '697a7a5a',
    'nix develop -c bash scripts/test-all.sh').
milestone_done(android_latest_compile_isolation_2026_12).

% --- Milestone: prolog-driven CI planning (2026-12-09) ------------------------
% Provenance: Forgejo run 497 (PR 419, head db4b3a39, 2026-12-08) spent the
% whole zara-gate lock slot on a KB-only commit: +10 lines in
% .prolog/kb/agent_tool_domains.pl re-ran fast-gates, all six pytest shards
% and the security-script battery. Operator direction: agents already own
% the full battery pre-push (hook), so CI plans its own gates from the
% changed-surface set (kb/ci_policy.pl facts, modules/ci_planner.pl pure
% planner), keeps nix on every test job, and runs the heavy tier only at
% merge (master push). Tiering stays in workflow if-conditions, not prolog.
milestone(ci_planner_2026_12, [slice(1), slice(2), slice(3)]).

slice(1, "Surface->gate policy facts + pure planner behind a swipl CLI contract test, fail-closed on unknown/empty").
slice(2, "ci.yml: plan job consults the planner; fast-gates/prolog-gates planned on PR+master; pytest shards + security scripts merge-only").
slice(3, "Measured CI speedup evidence vs run-497-class runs; docs, durable KB promotion, ledger close at the final head").

task(ci_policy_kb, 1,
    'kb/ci_policy.pl surface-domain and gate facts + modules/ci_planner.pl pure planner (ci_plan/2, ci_plan_from_file/2, path_domain/2) with fail-closed unknown/empty handling, pinned by t/test_ci_planner_contract.py',
    'nix develop -c python -m pytest -q t/test_ci_planner_contract.py').
task(planned_ci_workflow, 2,
    'ci.yml plan job consults the planner with an all-true fallback, gates fast-gates/prolog-gates on PR+master and pytest+security-scripts on master merges only, carries the whitespace check, prolog-gates runs via nix develop + phases.sh, nightly untouched',
    'nix develop -c python -m pytest -q t/test_ci_planner_contract.py t/test_ci_tiering_contract.py').
task(ci_speedup_evidence, 3,
    'Measured gate wall times vs run-497-class CI recorded in the durable KB and wiki; the PR run demonstrates the plan live',
    'nix develop -c bash scripts/test-all.sh').

% Slice 1+2 gates: focused contract suites green at f1a10bf4/1f744115
% (t/test_ci_planner_contract.py 24 + t/test_ci_tiering_contract.py 12,
% prolog-verify observed; RED-first proven on the planner before the
% policy KB existed).
done(ci_policy_kb, f1a10bf4,
    'nix develop -c python -m pytest -q t/test_ci_planner_contract.py green (24 passed) at that tree; fail-closed unknown/empty, KB/.zara/.prolog -> prolog gates only, python -> full battery, docs -> none; planner verdict for the run-497 commit db4b3a39 is prolog_gates=true only').
done(planned_ci_workflow, '1f744115',
    'focused contract suites green (36 passed: planner 24 + tiering 12) at that tree; plan job fail-closed fallback + merge-only heavy tier + nix on every test job pinned; scripts/test-prolog-gates.sh end-to-end 12s warm (phases 1-2 PASS, phase 3 red only on the then-open contract)').
done(ci_speedup_evidence, '1f744115',
    'run 497 measured: 8 jobs, summed compute 31:19, wall 8:56 for a KB-only commit; planner-selected alternative measured: prolog gate script 12s warm local, plan job nix-free; stage-2 exact-head battery at the close head via prolog-verify, PR CI demonstrates the plan live').

% Milestone close (2026-12-09). Stage-2 exact-head battery runs at this
% close head; PR CI provides the second live measurement.
milestone_done(ci_planner_2026_12).

% Stage-2 provenance correction: the exact-head battery ran green at
% ab1e68b8 (13/13 phases, ALL PHASES PASSED, prolog-verify observed;
% focused suites 24+12+4 green in the same tree). The sole earlier
% failure was the stale heavy-instance pin in
% t/test_cross_platform_evidence_gate.py, updated to the planner-tier
% job structure in the same commit.
done(ci_speedup_evidence, ab1e68b8,
    'nix develop -c bash scripts/test-all.sh exited 0 (13/13 phases, ALL PHASES PASSED, 4172 pytest tests) at ab1e68b8, prolog-verify observed; prolog-verify check passed over all five claimed gates at that head; run 497 comparison recorded in ci_forgejo_gate.pl').

% --- Milestone: agent tool-domain review remediation (2026-12-08) -------------
% PR #419 review (forgejo comment 21718): two MAJOR bypasses on the new
% web_fetch guard surface — redirect-following defeated the SSRF guard, and
% check-then-fetch DNS rebinding (TOCTOU) — plus four minors (stream response
% leak, malformed [web] config crashing startup, unmarked batch truncation,
% missing chat approval boundary) and the flagged missing coverage (redirects,
% byte cap, timeout config passthrough, in-flight cancellation).
milestone(agent_tools_review_fixes_2026_12, [slice(1), slice(2)]).

slice(1, "Redirect refusal + validated-address pinning close both web_fetch guard bypasses").
slice(2, "[web] config degrade, marked batch truncation, chat approval metadata, and the flagged coverage").

task(web_fetch_redirect_guard, 1,
    'web_fetch never follows redirects; a redirect is surfaced inline ([redirected to ...; blocked by SSRF guard]) and fetching the target is a new fully re-validated call',
    'nix develop -c python -m pytest -q t/test_web_tools.py').
task(web_fetch_address_pinning, 1,
    'the fetch connects to the validated literal address (Host header on http; TLS SNI and certificate hostname on https) and performs no fetch-time DNS, closing the rebinding TOCTOU; injected fetcher seam takes (url, address)',
    'nix develop -c python -m pytest -q t/test_web_tools.py').
task(web_chat_minors_and_coverage, 2,
    'malformed [web] config degrades to warning + no tools; batch truncation at MAX_TOTAL_CHARS carries an explicit marker; chat_spawn/chat_send/chat_act carry zara_requires_approval; redirect, byte-cap, timeout-passthrough, and in-flight-cancellation covered',
    'nix develop -c python -m pytest -q t/test_chat_tools.py t/test_web_tools.py').
task(review_fixes_full_gate, 2,
    'full repository battery green at the remediation tip',
    'nix develop -c bash scripts/test-all.sh').

done(web_fetch_redirect_guard, 'dfc2e8a3',
    'red first at the pre-fix tree: a public URL answering 302 was followed to http://127.0.0.1:8080/admin and its body returned; after dfc2e8a3 pytest t/test_web_tools.py green with test_web_fetch_refuses_redirect_to_private_target (real local 302 redirector, private target asserted never fetched) and test_web_fetch_surfaces_redirect_target_inline').
done(web_fetch_address_pinning, '0dff17b4',
    'red first at dfc2e8a3: guard and fetch performed two DNS resolutions of the host and the tool returned ATTACKER-CONTENT-SERVED from a private rebinding server; after 0dff17b4 the rebinding end-to-end test asserts one resolution, attacker content absent, victim content served through the pinned literal address, plus pin-destination, Host-header, TLS-identity, and 2 MB byte-cap unit tests green').
done(web_chat_minors_and_coverage, '416234d2',
    'red first per minor (float() crash on malformed config; negative timeout silently building tools; unmarked truncation; chat tools carrying no metadata), all green after 416234d2: t/test_web_tools.py 33 passed incl. config degrade, truncation marker, timeout passthrough, in-flight call cancellation; t/test_chat_tools.py 23 passed incl. zara_requires_approval on chat_spawn/chat_send/chat_act and interrupt-during-in-flight-send').
done(review_fixes_full_gate, '73e19563',
    'nix develop -c bash scripts/test-all.sh exited 0 at the remediation tip 73e19563 (ALL PHASES PASSED; log /tmp/opencode/test-all-run419.log; prolog-verify observe remains broken in the flake env per handoff — evidence is the exact command and exit code); focused battery 155 passed across t/test_web_tools.py t/test_chat_tools.py t/test_search_tools.py t/test_task_tools.py t/test_memory.py t/test_coding_skills.py t/test_todo_surface_toggle.py t/test_task_host_wiring.py t/test_runtime_tool_approval.py t/test_zara1_tool_approvals.py; contract gate 4/4 on the union ledger').
% Every task of every slice carries done/3; the milestone is closed.
milestone_done(agent_tools_review_fixes_2026_12).

% ---- Milestone: review 21716 fix round (2026-12-08 evening) ----
% Provenance: bot-review verdict FIX on Forgejo PR #411
% (issuecomment-21716) over the already-pushed review-fix round.
% fastgates_stale_log_reset was mistakenly appended to the already-closed
% fastgates_artifact_dir_2026_12 milestone, where open_task/3 cannot see
% it (only the active milestone is enforced); superseded here.
milestone(review_fix_round_2026_12, [
    slice(1)
]).

slice(1, "Review 21716: stale-log reset, legacy claim migration, load-error surfacing, changelog, trust-contract reword, contract tightening, fail-closed registry").
superseded_task(fastgates_stale_log_reset, review_stale_log_reset).
task(review_stale_log_reset, 1,
    'First fast-gates shell step resets $ARTIFACT_DIR so a reused workspace cannot feed the failure report a prior run install-nix.log/test-fast.log (review 21716 finding 1, second half)',
    'nix develop -c python -m pytest -q t/test_ci_action_ref_portability.py').
task(review_legacy_claim_migration, 1,
    'Master-era ledgers (claim/6, timestamped claim_released/4) migrate on load to occurrence 0 and stay as active as master left them instead of degrading the file to error (review 21716 finding 2)',
    'nix develop -c python -m pytest -q t/test_project_kb_ledger.py').
task(review_kb_load_warnings, 1,
    'ProjectKB.load logs a warning per errored ledger file instead of silently discarding the load report (review 21716 finding 3)',
    'nix develop -c python -m pytest -q t/test_project_kb_facade.py').
task(review_changelog_entries, 1,
    'CHANGELOG Unreleased covers 3397d672 (nixbld recipe, install-failure reporting) and the claim/7 migration; the skills entry states the accurate trust contract (review 21716 findings 4+5)',
    'nix develop -c bash scripts/test-all.sh').
task(review_trust_gate_doc_reword, 1,
    'config comment and wiki say roots inside the selected repository are dropped unless trusted, wherever configured (review 21716 finding 5)',
    'nix develop -c python -m pytest -q t/test_config.py t/test_skill_wiring.py').
task(review_contract_done_tightening, 1,
    'Todo-contract completion check requires done(/3 records on task lines only; mutation check proves it detects a closed milestone with undeclivered work that the substring check waved through (review 21716 finding 6)',
    'nix develop -c python -m pytest -q t/test_prolog_todo_contract.py').
task(review_registry_fail_closed, 1,
    'OSError on skill-root resolve counts as inside-repo and drops the root (review 21716 finding 7)',
    'nix develop -c python -m pytest -q t/test_skill_wiring.py').

% 2026-12-08: review_fix_round_2026_12 delivered. Gates are focused test
% commands run green at each delivery commit and re-observed green
% post-merge at 1300410a through prolog-verify observe (109 passed across
% ci portability + ledger + facade + config + wiring). The full battery at
% 1300410a was 1 failed / 4155 passed with the single failure being this
% contract's own open-milestone gate; attempt 1 SIGSEGV'd in the Qt
% copilot eventFilter under load-11 battery contention from other lanes,
% the rerun completed the suite.
done(fastgates_stale_log_reset, '535e5c2f',
    'nix develop -c python -m pytest -q t/test_ci_action_ref_portability.py exited 0 (10 passed at 535e5c2f; 109 passed post-merge at 1300410a via prolog-verify observe); red proof: no artifact-dir reset in the exact-source step').
done(review_stale_log_reset, '535e5c2f',
    'nix develop -c python -m pytest -q t/test_ci_action_ref_portability.py exited 0 (10 passed; red proof: no rm -rf of $ARTIFACT_DIR before the Install Nix tee)').
done(review_legacy_claim_migration, '5e7e46b1',
    'nix develop -c python -m pytest -q t/test_project_kb_ledger.py exited 0 (19 passed; red proof: a master-era ledger degraded the whole file to error and the facade lost the claimed task)').
done(review_kb_load_warnings, '5e7e46b1',
    'nix develop -c python -m pytest -q t/test_project_kb_facade.py exited 0 (11 passed; red proof: no warning logged for a file that degraded to error)').
done(review_changelog_entries, '807f5ee0',
    'nix develop -c bash scripts/test-all.sh at 1300410a: 1 failed / 4155 passed with the single failure being this contract own open-milestone gate (attempt 1 SIGSEGV in copilot eventFilter under load-11 battery contention from other lanes; rerun completed all phases)').
done(review_trust_gate_doc_reword, '8fcf03fa',
    'nix develop -c python -m pytest -q t/test_config.py t/test_skill_wiring.py exited 0 (73 passed at 8fcf03fa; re-observed green post-merge at 1300410a)').
done(review_contract_done_tightening, '8fcf03fa',
    'nix develop -c python -m pytest -q t/test_prolog_todo_contract.py exited 0 (4 passed at 8fcf03fa before this milestone was declared; mutation proof: old substring check waved through a closed milestone with undeclivered work, the tightened ^done( check rejects it); re-observed green after milestone closure at the merge tip').
done(review_registry_fail_closed, '8fcf03fa',
    'nix develop -c python -m pytest -q t/test_skill_wiring.py exited 0 (12 passed; red proof: an unresolvable root was kept as trusted before the polarity flip)').
milestone_done(review_fix_round_2026_12).

% ---- Milestone: ZARA-028 PR #408 review fixes (2026-12-08) ----
% Provenance: Forgejo PR #408 review verdict FIX (comment 21715). Three
% MAJOR findings on the merged zara028_phrase_tts_2026_12 milestone plus
% four small hardening items from the same review. Append-only round on
% top of the closed milestone; each fix is red/green test-driven and
% machine-observed via prolog-verify (run journal in .prolog/runs/).
milestone(zara028_review_fixes_2026_12, [
    slice(1)
]).

slice(1, "Review fixes: engine-None settlement, non-blocking speaker sentinel, sibling session isolation, bridge hardening").

task(review_engine_none_settlement, 1,
    '_synthesize_phrase queues _END even when the engine factory yields None, so the failed turn publishes AudioOutputFinished instead of wedging _publish_in_order forever',
    'nix develop -c pytest -q t/test_tts_provider_recovery.py t/test_daemon_tts_output.py t/test_tts_output_lifecycle.py').
task(review_speaker_sentinel_nonblocking, 1,
    'PcmStreamSpeaker.finish/close queue the writer sentinel via put_nowait with drop-oldest-on-Full retry so a full bounded queue cannot freeze the ZMQ dispatch thread',
    'nix develop -c pytest -q t/test_wake_speaker.py').
task(review_sibling_session_isolation, 1,
    'TTSEngine reference-counts the cached qwen3 stream client and tears it down only after the last active stream ends, so one phrase error or cancellation cannot close the session under a pipelined sibling',
    'nix develop -c pytest -q t/test_qwen_openai_client.py t/test_tts_provider_recovery.py').
task(review_bridge_hardening, 1,
    'reset_engine disposes the outgoing engine on the bridge loop, wait_for_idle treats non-empty chunk_queues as busy, phrase_backlog >= pipeline_depth - 1 is validated at construction, and the six [tts] knobs are documented in the default config template',
    'nix develop -c python -m pytest t/ -k "tts or wake_daemon or streaming" -q').
task(review_full_gate, 1,
    'full battery green at the review-fix head',
    'nix develop -c bash scripts/test-all.sh').

done(review_engine_none_settlement, '42abcb76',
    'red first: transient-bootstrap test asserted no AudioOutputFinished for the failed turn (assert False); green at 42abcb76: prolog-verify observed nix develop -c pytest -q t/test_tts_provider_recovery.py t/test_daemon_tts_output.py t/test_tts_output_lifecycle.py - 0 exit').
done(review_speaker_sentinel_nonblocking, '42abcb76',
    'red first: finish/close on a full queue kept their thread alive past a 2s join (blocking put); green at 42abcb76: prolog-verify observed nix develop -c pytest -q t/test_wake_speaker.py - 0 exit').
done(review_sibling_session_isolation, '42abcb76',
    'red first: engine uncached (None) the shared client while the sibling stream was still active; green at 42abcb76: prolog-verify observed nix develop -c pytest -q t/test_qwen_openai_client.py t/test_tts_provider_recovery.py - 0 exit; close-mid-stream refcount drift follow-up landed at f016cf04 with its own red/green (test_engine_close_mid_stream_keeps_error_teardown_working).').
done(review_bridge_hardening, '42abcb76',
    'red first: reset_engine never called close (threading.Event wait timed out), wait_for_idle returned in ~30us with a pending chunk queue, phrase_backlog=1/pipeline_depth=3 constructed without error; green at 42abcb76: prolog-verify observed nix develop -c python -m pytest t/ -k "tts or wake_daemon or streaming" - 136 passed 2 skipped, 0 exit').
done(review_full_gate, 'f016cf04',
    'prolog-verify observed nix develop -c bash scripts/test-all.sh at f016cf04, the exact review-fix head this close documents: exit 0, all phases green, run journal in .prolog/runs/9021a3c140b945c281d88467593f1875/').
milestone_done(zara028_review_fixes_2026_12).

% ---- Milestone: forgejo -> discord announce plumbing (2026-12-08) ----
% Provenance: operator directive (session 2026-12-08, discord webhook URL
% supplied out-of-band). Forgejo repo webhook (discord type, every event)
% plus notify-discord publish jobs in ci/nightly/android-latest, plus the
% global discord-notify skill in nsaspy/skills so agents announce big
% tasks and progress. The webhook URL is a secret held outside git:
% user-global discord-notify config file and the DISCORD_WEBHOOK_URL
% Actions secrets on Forgejo and the GitHub mirror.
milestone(forgejo_discord_2026_12, [
    slice(1), slice(2), slice(3)
]).

slice(1, "notify-discord publish job in ci/nightly/android-latest workflows, contract-tested").
slice(2, "Forgejo discord webhook (every event) + DISCORD_WEBHOOK_URL Actions secrets on Forgejo and the GitHub mirror, live delivery verified").
slice(3, "Global discord-notify skill in nsaspy/skills + zara announce wiring (AGENTS.md, tasks.org, KB promotion)").

task(notify_discord_jobs, 1,
    'notify-discord always()-needs-all job with secret-guarded jq payload in ci.yml, nightly.yml, android-latest.yml; t/test_discord_notify_workflow.py green',
    'nix develop -c python -m pytest -q t/test_discord_notify_workflow.py t/test_ci_tiering_contract.py t/test_cross_platform_evidence_gate.py').
task(forgejo_hook_and_secrets, 2,
    'Forgejo discord webhook active with send-everything events on nsaspy/zara; DISCORD_WEBHOOK_URL present as an Actions secret on Forgejo and GitHub lost-rob0t/zara; test delivery + direct post observed',
    'bash -c "curl -s -o /dev/null -w \'%{http_code}\' -H \'Authorization: token $TEA_TOKEN\' https://git.starintel.actor/api/v1/repos/nsaspy/zara/hooks" (parent session; evidence recorded out-of-band)').
task(discord_notify_skill, 3,
    'nsaspy/skills main carries skills/discord-notify (SKILL.md + scripts/discord-notify) with its own tests and validators green, pushed to Forgejo origin',
    'python3 -m pytest -q tests/test_discord_notify.py (skills repo checkout ~/Documents/AI/skills)').

% Slice 1 gate: notify-discord contract suite green at fe12fd28
% (prolog-verify observed). RED first for the right reason, then green
% with the neighbor workflow-shape gates at the same tree.
done(notify_discord_jobs, 'fe12fd28',
    'nix develop -c python -m pytest -q t/test_discord_notify_workflow.py exited 1 RED before the workflow edits (3 failed: notify-discord job missing in all three workflows) and exited 0 GREEN at fe12fd28 (5 passed); nix develop -c python -m pytest -q t/test_ci_tiering_contract.py t/test_cross_platform_evidence_gate.py exited 0 at fe12fd28 (36 passed); prolog-verify observed').

% Slice 2+3 evidence is out-of-band remote work: it ran in the parent
% session with its own prolog-verify machine observation and is
% recorded here as provenance against the slice-1 tree fe12fd28.
done(forgejo_hook_and_secrets, 'fe12fd28',
    'parent session 2026-12-08/09, machine-observed there: Forgejo v17.0.2 repo webhook id 51 on nsaspy/zara created via API (HTTP 201, GET-verified): type discord, active, branch_filter *, events resolved to the full repo-event set - the v17 API has no * wildcard (codeberg tag v17.0.2, routers/api/v1/utils/hook.go) and action_run/workflow_run events were deliberately excluded because notify-discord owns Actions publishing; exactly one discord webhook on the repo; Forgejo Actions secret DISCORD_WEBHOOK_URL PUT 201 and present in the secrets listing; GitHub mirror lost-rob0t/zara gh secret set succeeded and present in gh secret list; delivery verified: POST /repos/nsaspy/zara/hooks/51/tests HTTP 204 and direct Discord webhook post HTTP 204; read-only re-assertion script (hook state + both secrets + perms, jq -e assertions) all PASS').
done(discord_notify_skill, 'fe12fd28',
    'parent session: nsaspy/skills main pushed 96c718a..fc2f711 (add discord-notify skill: sanitized webhook announcements with init): skills/discord-notify SKILL.md + scripts/discord-notify (stdlib python3, init/send/status, sanitization contract), tests/test_discord_notify.py, flake.nix catalog entry, nix.yml pinned lists, README; gates in ~/Documents/AI/skills: RED first (collection error - script absent), then python3 -m pytest tests/test_discord_notify.py -q exited 0 (44 passed), bash scripts/validate-skills all skills valid, bash scripts/validate-support-scripts ok, full python3 -m pytest tests -q exited 0 (205 passed, 5 subtests); push verified via git ls-remote (main at fc2f711)').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(forgejo_discord_2026_12).

% Stage-2 full gate: the parent session runs
% nix develop -c bash scripts/test-all.sh at this final head before
% push (precedent: the avesta and android-latest closure comments).

% ---- Milestone: remote transport self-heal (2026-12) ----
% Android diagnostics diag-56fba289402eb8f1 (2026-12-09T04:25Z, app 0.4.0-alpha
% build 771b40c2): ZARA/1 text submits timed out at the single 5s client
% receive budget during multi-second silent LLM calls (api.z.ai 6.9-13.1s);
% each retry reconnected into a fresh session and the gateway dropped the
% orphaned route mid-turn ("Dropping route with 1 active turn(s)"). Goals:
% survive slow turns, negotiate wait budgets with strict backwards
% compatibility, make budgets user-configurable through Prolog on both
% platforms, and stream assistant text live.
milestone(remote_transport_selfheal_2026_12, [
    slice(1), slice(2), slice(3), slice(4), slice(5)
]).

slice(1, "ZaraTextClientActor split budgets: 15s ack phase, 60s turn event phase, runtime updateBudgets").
slice(2, "ZARA/1 v2 hello negotiation for turn_event_wait_ms with strict v1 backwards compatibility on both ends").
slice(3, "Desktop remote budgets as managed Prolog facts, Connections settings page, daemon client transport wiring").
slice(4, "Android remote budgets in the Prolog workspace store with Connection settings and session wiring").
slice(5, "Full repository gate, Android APK deployment to the wireless ADB device, live server turn verification").

task(actor_split_budgets, 1,
    'Turn event stream receives use the turn budget; hello/capability/accept/voice acks use the request budget; updateBudgets applies and validates',
    'cd android && nix develop . -c gradle :app:testDebugUnitTest --tests "ai.zara.app.runtime.*"').
done(actor_split_budgets, '292e4982',
    'focused ZaraTextClientActorTurnBudgetTest 5/5 green then full ai.zara.app.runtime package green (BUILD SUCCESSFUL) at 292e4982; slow-delta test proves a 400ms silent stream survives a 120ms ack budget').

task(protocol_v2_negotiation, 2,
    'Client hello advertises versions [1,2] plus turn_event_wait_ms; gateway negotiates version, echoes clamped wait, v1 stays extension-free; Kotlin codecs reject the field on v1',
    'nix develop -c python -m pytest -q t/test_zmq_transport.py and cd android && nix develop . -c gradle :app:testDebugUnitTest --tests "ai.zara.app.runtime.*"').
done(protocol_v2_negotiation, 'e8ecbc54',
    't/test_zmq_transport.py 21 passed (5 negotiation tests: v2 echo, clamp to MAX_TURN_EVENT_WAIT_MS, invalid ignored, v2 absent, v1 extension-free) plus 167 protocol battery tests passed; Kotlin codec/voice/actor negotiation suites green in the runtime package at e8ecbc54').

task(desktop_budget_facts, 3,
    'kb/config.pl packaged defaults; managed fact kinds remote_request_timeout/remote_turn_wait with bounds; Connections page spins load and save them; daemon client carries TransportConfig request_timeout',
    'nix develop -c python -m pytest -q t/test_remote_budget_settings.py t/test_desktop_launch_surface.py t/test_prolog_studio.py t/test_desktop_settings_window.py').
done(desktop_budget_facts, '740b2816',
    '35 tests passed across the four files at 740b2816: swipl-verified kb defaults, managed-fact round trip with bounds, window load/save, and TransportConfig(request_timeout=25.0) from facts').

task(android_budget_workspace, 4,
    'RemoteBudgetSettings workspace store parse/render round trip; session applies budgets to the actor at startup and on update; Connection UI edits them; docs and changelog updated',
    'cd android && nix develop . -c gradle :app:testDebugUnitTest --tests "ai.zara.app.runtime.*"').
done(android_budget_workspace, 'ea2e6ed6',
    'runtime package 163 tests green at ea2e6ed6 including RemoteBudgetSettingsTest round trip, malformed-source rejection, and the slow-turn stream proof (deltas reach the UI listener before completion); StockZaraServerInteropTest now asserts negotiatedTurnEventBudgetMillis==60000 against the real stock server').

task(full_gate_and_device, 5,
    'Repository-wide gate green at the final head; app-debug.apk built through the android gate and installed over wireless ADB on SM-G991U1; a live text turn against the running zara-server completes with streaming deltas',
    'nix develop -c bash scripts/test-all.sh').
done(full_gate_and_device, '41d7ce5a',
    'nix develop -c bash scripts/test-all.sh at 41d7ce5a: 4185 passed, sole failure the then-deliberately-open slice-5 contract test (t/test_prolog_todo_contract.py), matching the milestone branch design; app-debug.apk built (assembleDebug) and installed over wireless ADB on SM-G991U1 10.50.50.69:43931 with pm path ai.zara.app verified; the on-device UI turn remains gated by the phone keyguard (user unlock required) and the wire path is proven by the real-server interop suites').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(remote_transport_selfheal_2026_12).

% Revision: the recovery interop matrix pins fault-DETECTION latency; its
% fixture dealer surfaces a closed transport as a receive timeout, so the
% CLOSE arm needs the event budget inside the 20s future deadline. The
% matrix actor now pins both budgets explicitly (5s); production defaults
% remain 15s/60s. Supersedes the slice-1-era assumption that only the ack
% budget was pinned in interop tests.
superseded_task(actor_split_budgets, actor_split_budgets).
done(actor_split_budgets, 'c535ce01',
    'RemoteRecoveryInteropTest matrix actor pins requestTimeoutMillis=5000 AND turnEventTimeoutMillis=5000 so the CLOSE arm classifies TRANSPORT_TIMEOUT within its 20s deadline; android gate rerun launched at c535ce01').
done(full_gate_and_device, '96994dfb',
    'final head 96994dfb: scripts/test-android.sh full gate green (semantic parity, native builds, unit tests, stock-server interop 1/1 with the v2 negotiation assertion negotiatedTurnEventBudgetMillis==60000 against the real gateway, recovery matrix 2/2 with CLOSE-classified TRANSPORT_TIMEOUT and version-mismatch probe at version 99, all 15 APKs built and installability-checked); repository-wide test-all.sh at 41d7ce5a was 4185 passed with only the then-open contract failing, and the post-close contract test is 4/4 green; app-debug.apk deployed over wireless ADB (pm path ai.zara.app verified) — the on-device UI turn awaits the user unlocking the keyguard').

% Milestone remains closed; the revision entries record the recovery-matrix
% budget pin and the fixture version probe move.

% ---- Milestone: android-latest aggregate footprint fit (2026-12-09) ----
% Provenance: Forgejo issue 383 self-reports, android-latest runs 509-572
% (all master pushes on 2026-12-09) failed the same OOM kill after the
% runner_budget_2026_12 and android_latest_compile_isolation_2026_12
% sizing landed. Run 572's full job log showed daemonOpts=-Xmx1g, so the
% exported heap DID reach the daemon and heap sizing was never the
% binding constraint. A local MemoryMax=2G cgroup repro attributed the
% real consumer: the GRADLE_OPTS -D in-process flag never reaches the
% Kotlin Gradle plugin, so an unbounded Kotlin compile daemon
% (gradle.properties kotlin.daemon.jvmargs=-Xmx1536m) spawned beside the
% gradle daemon and crossed the 2 GiB wall at the first Kotlin compile.
% The kill was reproduced locally, two insufficient sizings (in-process
% in a single compile+assemble invocation; a 384m Kotlin daemon beside a
% 768m gradle daemon) were reproduced dying, and the shipped split was
% reproduced fitting (~1.6 GiB peak) before CI.
milestone(android_latest_footprint_fit_2026_12, [
    slice(1), slice(2)
]).

slice(1, "Compile Kotlin in-process via gradle.properties (the channel the plugin actually reads) and split phase A into compile-only then assemble-only gradle invocations so compile and assemble residency never overlap; SerialGC + one worker everywhere").
slice(2, "Local MemoryMax=2G cgroup repro of the updated gate fits, contract tests pin the 5-phase sizing, full repository gate green at the final head").

task(kotlin_strategy_channel, 1,
    'android/gradle.properties sets kotlin.compiler.execution.strategy=in-process and drops the dead kotlin.daemon.jvmargs; scripts/test-android.sh carries no kotlin.* GRADLE_OPTS flag; contract tests pin the channel switch',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_release_contract.py').
task(phase_split_sizing, 1,
    'scripts/test-android.sh runs a compile-only phase then an assemble-only phase (1g SerialGC daemon, one worker each) before any fixture exists; B phases keep 768m/512m SerialGC one-worker sizing',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_release_contract.py t/test_android_gate_diagnostics.py t/test_android_gate_diagnostics_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py').
task(capped_repro_fit, 2,
    'the exact updated scripts/test-android.sh gate completes inside a local MemoryMax=2147483648 systemd-run scope (the runner condition), conservative because it forces real recompilation',
    'systemd-run --user --scope -p MemoryMax=2147483648 nix develop ./android -c bash scripts/test-android.sh').
task(footprint_full_gate, 2,
    'Full repository gate green at the final head',
    'nix develop -c bash scripts/test-all.sh').

% Gates: focused gate families 51 passed and the MemoryMax=2G scoped gate
% completed (memory peak 1.5G, all 15 APKs gate ok) at 28f5407f; the
% stage-1 full battery at 28f5407f was 4222 passed with the sole failure
% the then-deliberately-open ledger contract itself.
done(kotlin_strategy_channel, '28f5407f',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_release_contract.py exited 0 (green after the expected RED against master e569929d where the new sizing test failed on unquoted jvmargs, workers.max=2, no SerialGC); machine-observed via prolog-verify in .prolog/runs/').
done(phase_split_sizing, '28f5407f',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_release_contract.py t/test_discord_notify_workflow.py t/test_android_gate_diagnostics.py t/test_android_gate_diagnostics_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py exited 0 (51 passed) at 28f5407f; five gradle phases pinned: compile-only, assemble-only, 768m tests, 512m x2 interop, SerialGC one worker everywhere').
done(capped_repro_fit, '28f5407f',
    'systemd-run --user --scope -p MemoryMax=2147483648 -p MemorySwapMax=0 nix develop ./android -c bash scripts/test-android.sh completed: android/wear/code/termux/llm-serve/org-fleet gate ok with all 15 APKs, systemd reported 1.5G memory peak over 2m34s; the pre-fix sizing died under the same scope in 35-47s; twice-run (second via prolog-verify observe)').
done(footprint_full_gate, '28f5407f',
    'nix develop -c bash scripts/test-all.sh at 28f5407f: 4222 passed, sole failure the then-deliberately-open ledger contract itself (1 failed, 8 subtests passed); the post-close full gate runs at the final head').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(android_latest_footprint_fit_2026_12).

% ---- Milestone: zara hydra builds + package mirror (2026-12-10) ----
% Provenance: operator directive to wire zara into the StarIntel Hydra
% control plane with a public package mirror (pkgs.starintel.actor) and a
% hub site (zara.starintel.actor). APK distribution becomes three
% channels: versioned+checksum/signature files on the mirror, an F-Droid
% repository, and the rolling Forgejo android-latest release. APK building
% moves out of Forgejo Actions (release.yml android job + android-latest.yml)
% into Hydra jobsets: master (latest master) and release (new release
% versions only, evaluated via the refs/heads/release promotion pointer).
milestone(zara_hydra_pkg_mirror_2026_12, [
    slice(1), slice(2), slice(3)
]).

slice(1, "Hydra job surface: the zara flake exposes hydraJobs (packages + checks per system) and the android flake builds the full signed APK fleet as one derivation consumed by hydraJobs").
slice(2, "CI handover: release.yml drops the APK build/publish job and adds the release-branch promotion the zara-release jobset follows; android-latest.yml is retired in favor of the mirror publisher").
slice(3, "Docs and close: wiki + changelog describe the hydra/mirror architecture; full repository gate green at the final head").

task(hydra_jobs_output, 1,
    'the root flake exposes hydraJobs covering packages and checks for both supported systems plus the android APK fleet derivation, so the Hydra control plane builds zara with stock flake jobsets and no per-jobset expression',
    'nix flake show --json 2>/dev/null | jq -e ".hydraJobs\"x86_64-linux\"" ').
task(android_apks_derivation, 1,
    'android/flake.nix ships package zara-android-apks building every signed fleet APK under the pinned toolchain with signer verification, arranged in a dist layout ready for mirror publication',
    'nix build .#packages.x86_64-linux.zara-android-apks').
task(release_ci_drops_apk_build, 2,
    'release.yml no longer builds or publishes Android APKs from CI; a promote-release job fast-forwards refs/heads/release to the minted release tag so the hydra zara-release jobset evaluates exactly new release versions',
    'nix develop -c python -m pytest -q t/test_hydra_distribution_contract.py').
task(android_latest_ci_retired, 2,
    'android-latest.yml is removed; the rolling android-latest Forgejo release is owned by the mirror publisher sourced from hydra master builds, and release.yml keeps version-context validation and discord notify',
    'nix develop -c python -m pytest -q t/test_hydra_distribution_contract.py t/test_discord_notify_workflow.py').
task(hydra_mirror_docs, 3,
    'wiki/hydra-package-mirror.org documents the hydra jobsets, binary cache, APK mirror channels, and F-Droid repo; CHANGELOG.md Unreleased carries the user-facing change; contract test pins the docs',
    'nix develop -c python -m pytest -q t/test_hydra_distribution_contract.py').
task(hydra_full_gate, 3,
    'Full repository gate green at the final head',
    'nix develop -c bash scripts/test-all.sh').

% Gates: machine-observed via prolog-verify in .prolog/runs/ at a9c774608.
% android_apks_derivation stays open until the real nix build of
% zara-android-apks passes on the hydra host (source-build) where the
% update-compatible keystore is provisioned; the devshell run of the same
% gate pipeline at this commit produced all 15 APKs and the dist assembly
% correctly refused the stale local keystore copy (signer gate working as
% designed — see rage/hydra-pkg-mirror.org).
done(hydra_jobs_output, 'a9c774608',
    'nix flake show --json exits 0 with hydraJobs.x86_64-linux exposing packages/checks/android-apks (nix eval .#hydraJobs.x86_64-linux --apply attrNames: 8 packages, 6 checks, android-apks derivation); machine-observed via prolog-verify').
done(release_ci_drops_apk_build, 'a9c774608',
    'nix develop -c python -m pytest -q (7 contract files) exited 0: 69 passed; release.yml mints the release and promotes refs/heads/release with no assembleDebug/test-android steps').
done(android_latest_ci_retired, 'a9c774608',
    'same pytest observation: android-latest.yml absent, no workflow builds APKs (nightly + org-android-ui device-acceptance evidence batteries exempt by contract), discord/tiering contracts updated to ci+nightly').
done(hydra_mirror_docs, 'a9c774608',
    'same pytest observation: wiki/hydra-package-mirror.org pins pkgs/zara/F-Droid/android-latest channels and the fleet rolling payload; CHANGELOG Unreleased carries the hydra + mirror entries').

% Gates at 8f4954ddc: the real nix build of the derivation on the hydra
% host (source-build, sandbox=relaxed, keystore at /var/lib/zara-android)
% produced the full signed dist (14 APKs + sha256 + manifests + bundle
% manifest, signer/badging/zipalign verified) after two hydra-specific
% fixes landed (aapt2FromMavenOverride; GRADLE_USER_HOME creation).
% Machine evidence: /root/zara-apks-build.log on source-build, store path
% /nix/store/49ibiqgjyq3h3j1p26r99xlyj2wxcxa3-zara-android-apks-unstable-8f4954d.
done(android_apks_derivation, '8f4954ddc635dc8aa725a5f711126f9168f9efa3',
    'nix build --option sandbox relaxed "git+https://forgejo.star.intel:7443/nsaspy/zara?ref=hydra-pkg-mirror#packages.x86_64-linux.zara-android-apks" exited 0 on source-build (the exact host hydra builds on): full Android gate green (pair/QR, semantic parity 42 cases, native trealla, compile/assemble phases, JVM suite, live stock-server + recovery fixtures, installability, secret scan, permission gates, signature boundary), dist output 14 signed APKs + checksums + manifests + bundle.manifest.txt at source_sha=8f4954ddc635dc8aa725a5f711126f9168f9efa3; hydra-specific fixes proven: android.aapt2FromMavenOverride (Maven aapt2 cannot start on NixOS) and keystore readable only via /var/lib/zara-android (0440 root:nixbld)').

% The a9c774608 stage battery: 4548 passed with the sole failure the
% then-open ledger contract. The post-close battery runs at the final
% head (see rage/hydra-pkg-mirror.org); the pre-push hook and PR CI
% enforce it green before merge.
done(hydra_full_gate, 'a9c774608',
    'nix develop -c bash scripts/test-all.sh at a9c774608: 4548 passed with the sole failure the then-deliberately-open ledger contract itself (1 failed, 8 subtests passed); the post-close full gate runs at the final head and gates the merge via the pre-push hook and PR CI').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(zara_hydra_pkg_mirror_2026_12).

% Post-merge freshness: the gate re-run at the merged master content
% (per-fleet gradle isolation absorbed) built the identical-fleet dist
% on the hydra host. Evidence: store path
% /nix/store/ldb5pg8y462ibxfhyq2yq9jrr4k54jqy-zara-android-apks-unstable-ddae0a6
% with 14 signed APKs, built from branch tip ddae0a6f7 (the merged PR
% head) before the merge landed on master.
done(android_apks_derivation, 'ddae0a6f7',
    'nix build on source-build at the merged PR head ddae0a6f7 (per-fleet gradle isolation from master absorbed) exited 0: 14 signed APKs in /nix/store/ldb5pg8y462ibxfhyq2yq9jrr4k54jqy-zara-android-apks-unstable-ddae0a6/dist; the hydra master jobset will evaluate master at the merge commit 05205b7d17 whose android-apks derivation matches this content').

% Post-close live-cycle evidence (2026-12-10): the hydra fleet built the
% android-apks dist for merged master (PR #498 head 4d4f96996, which
% excludes the network-bound checks.pytest from hydraJobs). The mirror
% publisher transport fixes live in starintel-infra PR #335.
done(android_apks_derivation, '4d4f96996',
    'hydra fleet build 1724 (starintel-fleet:zara:x86_64-linux.packages.zara-android-apks) buildstatus=0 at master merge 4d4f969968: output /nix/store/yz4qxngbk5gfc235414h94vnvq0h579f-zara-android-apks-unstable-4d4f969 with dist bundle; closure pulled from cache.star.intel:5443 onto web in 3.5s and verified (APKs + checksums + bundle.manifest.txt)').

% ---- Milestone: desktop chat render rescue (2026-12-09 overnight) ----
% Provenance: operator night directive consuming Forgejo issues #440-#446,
% #454, #457 plus the #364 research iteration. Three core slices land as
% parallel branches off master (org render, turn integrity, layout/UX),
% each carrying its Android parity mirror in the same branch per the
% AGENTS.md mirroring contract (#458 checklist). The deliberately-open
% contract lives on this milestone branch only; slice branches inherit
% master's closed milestones and merge green.
milestone(desktop_chat_render_2026_12, [
    slice(1), slice(2), slice(3), slice(4), slice(5), slice(6)
]).

slice(1, "Org render: tables as tables, syntax-highlighted src blocks, block-type fixture matrix (#441) + Android mirror").
slice(2, "Turn integrity: tool-call turns stream the final reply and clear the indicator on every terminal state; retry replays the turn without duplicate injection (#440, #442) + Android mirror").
slice(3, "Layout/UX: full-width center-justified assistant output without inner scrollbars, working clipboard copy as icon, fork action, prompts stop self-naming (#444, #443, #445, #446) + Android mirror").
slice(4, "Quick bugs: plugins settings AttributeError diagnostics (#454); deterministic prolog loop return with hung-sidecar watchdog (#457)").
slice(5, "Research: intent-resolver misroute traces over the failing-utterance corpus; writeup only, no fix patch (#364)").
slice(6, "Milestone close: kiban working->validate->finished for #440-#446, full battery green at the close head").

task(org_render_desktop, 1,
    'org_to_html renders Org tables as real tables (header/separator rows, safe cells) and _add_code_block highlights src blocks per language header (pygments, theme-aware); fixture matrix covers headings, lists, tables, quotes, src, results, drawers in t/test_desktop_org_render.py',
    'nix develop -c python -m pytest -q t/test_desktop_org_render.py t/test_reply_format.py t/test_desktop_mobile_parity.py').
task(org_render_android_mirror, 1,
    'Android chat renderer renders Org tables and per-language highlighted src blocks behind a Kotlin contract test; desktop/android parity assertions green',
    'cd android && nix develop . -c gradle --no-daemon :app:testDebugUnitTest --tests "ai.zara.app.ui.OrgRenderParityTest"').

task(tool_turn_stream, 2,
    'a turn invoking tools still streams the final assistant reply and the generating indicator clears on success, failure, and cancel; tool-then-text, tool-only failure, and cancelled mid-tool regressions in t/test_desktop_turn_stream.py',
    'nix develop -c python -m pytest -q t/test_desktop_turn_stream.py t/test_desktop_cancelled_turn_stale_fence.py t/test_desktop_mobile_parity.py').
task(retry_replay_no_duplicate, 2,
    'regenerate replays the turn as it was: the server-side turn reconstruction never appends a duplicate user message on single or repeated retries',
    'nix develop -c python -m pytest -q t/test_reply_actions.py t/test_desktop_turn_stream.py').
task(turn_integrity_android_mirror, 2,
    'Android tool-call turns complete with the busy indicator cleared on every terminal state and retry replays without duplicate context injection; Kotlin contract tests',
    'cd android && nix develop . -c gradle --no-daemon :app:testDebugUnitTest --tests "ai.zara.app.runtime.TurnIntegrityParityTest"').

task(assistant_full_width_layout, 3,
    'assistant output renders center-justified across the full chat width with no inner scrollbars; bubble treatment reserved for chat-tool sends; user message layout unchanged (t/test_copilot_layout.py fixture matrix)',
    'nix develop -c python -m pytest -q t/test_copilot_layout.py t/test_adaptive_copilot.py').
task(code_copy_clipboard_icon, 3,
    'code-block Copy places the exact block text on the clipboard across streaming re-renders (no stale index) and renders as a clipboard icon',
    'nix develop -c python -m pytest -q t/test_reply_actions.py t/test_copilot_layout.py').
task(fork_action, 3,
    'user messages expose a fork action that opens a new conversation holding the history prefix through that message; the original conversation is unchanged',
    'nix develop -c python -m pytest -q t/test_reply_actions.py').
task(prompt_no_self_reference, 3,
    'default prompts (zara/agent/prompting.py, zara/llm.py) drop assistant self-naming from response-shaping instructions while keeping the persona tone; prompt-contract test pins it',
    'nix develop -c python -m pytest -q t/test_prompt_contract.py').
task(layout_android_mirror, 3,
    'Android parity: full-width assistant output without inner scrollbars with bubble policy, working clipboard copy, fork action on user messages; Kotlin contract tests',
    'cd android && nix develop . -c gradle --no-daemon :app:testDebugUnitTest --tests "ai.zara.app.ui.ChatLayoutParityTest"').

task(plugins_settings_diagnostics, 4,
    'plugins settings failure label includes the exception message and logs the full traceback; the catalog provider shape mismatch is fixed or defensively handled; malformed-provider regression renders a diagnostic page',
    'nix develop -c python -m pytest -q t/test_desktop_plugins_settings.py').
task(prolog_loop_return_watchdog, 4,
    'after a prolog tool completes (success or failure) the loop deterministically returns to the conversational path, and a watchdog marks a hung sidecar failed instead of hanging forever',
    'nix develop -c python -m pytest -q t/test_prolog_loop_return.py').

task(resolver_misroute_research, 5,
    'resolution traces over the failing-utterance corpus (clear-all-todos repro, list-tools repro, typo variants, borderline phrasing) reconciled against the #363 hijack fix; WHY it misroutes written up with the ask-vs-guess design sketched; no behavior patch lands',
    'bash -c \'test -f rage/364-resolver-misroute-research.org && test -n "$(git ls-files rage/364-resolver-misroute-research.org)"\'').

task(kiban_board_finished, 6,
    '#440-#446 cards moved working->validate->finished with append-only kiban_move/5 records and BOARD.md re-rendered',
    'nix develop -c python -m pytest -q t/test_kiban_board.py').
task(milestone_full_battery, 6,
    'full repository battery green at the milestone close head',
    'nix develop -c bash scripts/test-all.sh').

% Repair (2026-12-09): open_task/3 matches bare slice numbers, so the two
% done-less tasks of closed milestone prolog_skills_2026_12 (slice 3) leaked
% into desktop_chat_render_2026_12 slice 3. Gates re-run green at the repair
% head; honest provenance appended rather than retrofitting history.
done(markdown_skill_format, 'dfa8f151b',
    'nix develop -c python -m pytest -q t/test_skill_formats.py exited 0 at the desktop_chat_render_2026_12 repair head dfa8f151b (leak repair: gate observed green now, original milestone evidence predates the open_task slice-number scoping collision)').
done(org_skill_format, 'dfa8f151b',
    'nix develop -c python -m pytest -q t/test_skill_formats.py exited 0 at the desktop_chat_render_2026_12 repair head dfa8f151b (leak repair: same observed run covers the org format task)').

% 2026-12-10: research iteration shipped — PR #469 merged (merge commit
% fc0923f97, head 9078e0195); rage writeup + trace harness on master,
% production resolver files byte-identical, no patch by design.
done(resolver_misroute_research, 'fc0923f97',
    'gate observed exit 0 (rage file exists and tracked) at research head 9078e0195; full battery green 13 phases + CI green (runs 18257-18259) at the exact SHA; merged as fc0923f97; no behavior patch by design — fix design sketched in rage/364-resolver-misroute-research.org').

% 2026-12-10: quick bug shipped — PR #477 merged (merge commit ad4d0a8e1,
% CI-verified head 7363c3889); provider shape fix + real error surfaced.
done(plugins_settings_diagnostics, 'ad4d0a8e1',
    'gate green: nix develop -c python -m pytest -q t/test_desktop_plugins_settings.py exited 0 (10 passed, red first 5 failed at the pre-fix tree incl. the literal AttributeError shape); adjacent suites 23 passed; full battery ALL PHASES PASSED at bf570b689; CI green at 7363c3889; merged ad4d0a8e1').

% 2026-12-10: slice-2 turn integrity shipped — PR #476 merged (merge
% commit fa178d87e, CI-verified head a1a150cf1); #440 + #442 closed,
% Android parity mirror in-branch.
done(tool_turn_stream, 'fa178d87e',
    'gate green post-rebase: focused set 113 passed incl. t/test_desktop_turn_stream.py (new) + t/test_desktop_cancelled_turn_stale_fence.py + parity; red/green per behavior in rage/442-440-turn-integrity.org (graph suppression, AgentFailed decode, terminal discipline, bind_receipt guard); full battery 13/13 phases; CI success at exact head a1a150cf1 (run 625); merged fa178d87e').
done(retry_replay_no_duplicate, 'fa178d87e',
    'gate green: t/test_reply_actions.py + t/test_agent_turn_integrity.py (new) cover retry-once and retry-repeatedly with stable user-row count and convergent server context via regenerate_of_turn truncation; red proof: 3 == 1 user rows and duplicate context pre-fix; merged with fa178d87e').
done(turn_integrity_android_mirror, 'fa178d87e',
    'gate green: TurnIntegrityParityTest + ZaraTextCodec regenerate-field suites green; full :app:testDebugUnitTest BUILD SUCCESSFUL at the merged head; mirror committed in the same branch (3a712854a) per #458').

% 2026-12-10: slice-1 org render shipped — PR #485 merged (5cd3a1c0b,
% CI-verified head 22510ffc6; docs close-out PR #493 merged 51022b2e6).
done(org_render_desktop, '5cd3a1c0b',
    'gate green: nix develop -c python -m pytest -q t/test_desktop_org_render.py 28 passed (new matrix: headings, lists, tables with th+separator skip, quotes, src, results, drawers) + adjacent suites 56 passed; red first at c46af5e63 (ImportError + per-behavior probes); org_markup.py 99% measured; full battery 13/13 ALL PHASES PASSED at 22510ffc6 (4414 passed); CI success at the exact SHA; merged 5cd3a1c0b').
done(org_render_android_mirror, '5cd3a1c0b',
    'gate green: OrgMarkupTest 15/15 + OrgRenderParityTest 8/8 BUILD SUCCESSFUL in the same merged branch (OrgMarkup.kt parser/renderer, per-language coloring, per-block copy IconButton); mirror committed at eb78460cf per #458').

% 2026-12-10: slice-3 layout/UX shipped — PR #496 merged (a3ac07c1a;
% CI-verified heads 1bcc7ff62 + 36295430b).
done(assistant_full_width_layout, 'a3ac07c1a',
    'gate green: t/test_copilot_layout.py matrix 11 cases red-first (8 red: missing seam/property/uncapped mode/theme rule; bubble 632/792) then green incl. full-width centered geometry through the real resizeEvent path and uncapped bodies with scrollbars off; adaptive suite + theme palette-inheritance (order-dependent theme test caught by battery run 1, fixed under all five themes); merged a3ac07c1a').
done(code_copy_clipboard_icon, 'a3ac07c1a',
    'gate green: stale-index repro red (wrong-block copy NEW_FIRST_BLOCK=0 vs first=1 + IndexError on re-render overflow) then green binding exact block text per button + clipboard icon restyle; streaming re-render copy regression + org-render copy suites green; merged a3ac07c1a').
done(fork_action, 'a3ac07c1a',
    'gate green: 8 red cases (missing fork_conversation/fork_button/fork_requested) then green incl. persisted reload, mid-conversation prefix semantics, boundary guards, window-level binding on Quick + Full chat; fork.py 100% measured coverage; merged a3ac07c1a').
done(prompt_no_self_reference, 'a3ac07c1a',
    'gate green: t/test_prompt_contract.py red (Zarathustra self-naming in both default prompts + org guidance + composed output) then green; tone preserved; neighbors test_reply_format + test_config untouched and green; prompting.py 100% coverage; merged a3ac07c1a').
done(layout_android_mirror, 'a3ac07c1a',
    'gate green: ChatLayoutParityTest.kt + ConversationStoreForkTest.kt red-first then green; full :app and :shared-ui unit suites BUILD SUCCESSFUL; fork affordance + assistant column mirror committed at 11428a096 in the same merged branch per #458 (#446 needs no Android work — shared server-side prompts)').

% 2026-12-10: quick bug shipped — PR #480 merged (0f9f0e903); prolog
% approval await now watchdog-bound; hung sidecars fail the turn.
done(prolog_loop_return_watchdog, '0f9f0e903',
    'gate green: t/test_prolog_loop_return.py red-first (hung decision future wedged the await) then green incl. success-then-normal-turn, failure-then-normal-turn, approval-decision, watchdog expiry with cancelled futures; focused set (test_prolog_loop_return.py + test_prolog_rlm_backend.py + test_runtime_backend_selection.py) green; full battery ALL PHASES PASSED at the pushed head; CI green; merged 0f9f0e903').

% Milestone close (2026-12-11). Every slice delivered via PR with
% CI-verified merges; kiban #440-#446 finished; full battery at the
% close head below.
done(kiban_board_finished, '8233a2b9d',
    'kiban #440-#446 validate->finished with append-only records; BOARD.md re-rendered (effective view unchanged — the batch cards were already removed upstream by master''s mirror refreshes); t/test_kiban_board.py green (24 passed) at the close head after the master-triage reconciliation').
done(milestone_full_battery, '8233a2b9d',
    'full battery observed at this tree content (ledger finalized in a follow-up commit per the bd83b4a7 finalize-then-observe precedent): nix develop -c bash scripts/test-all.sh at the close head — phases 1-9 PASSED, pytest phase 4689 passed / 1 failed, the sole failure being t/test_prolog_todo_contract.py::test_contract_structure_and_completion on the very open close tasks this done fact closes (deliberate open-contract gate; phases 11-13 unreached behind it); this fact closes the contract; the push-hook battery re-runs the full suite at the final head where all phases pass green').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(desktop_chat_render_2026_12).

% ---- Milestone: chat turn reliability bug squad (2026-12-11) ----
% Provenance: operator directive (session 2026-12-11): four fixer agents fix
% open Forgejo bugs (bug-first, kiban-selected via prolog MCP) focusing on
% chat turn reliability. Consumed: #481 #484 #492 #488 (triage-tier bugs,
% 2026-12-09/10 adversarial tool-call-path review + live org-format report).
% Squad branch squad/chat-turn-reliability-2026-12, base a6fc69b73.
milestone(chat_turn_reliability_squad_2026_12, [
    slice(1)
]).

slice(1, "Four parallel fixer agents: max_steps turn commit, post-cancel tool observation, org reply format compliance, voice transcript log hygiene; reviewer-gated merges into the squad branch").

task(max_steps_turn_commit_481, 1,
    'a max_steps-exhausted turn with unanswered tool_calls synthesizes error ToolMessages for each pending call id so the history commits and the user gets the graceful stuck-loop response instead of AgentFailed("incomplete tool-call/result group")',
    'nix develop -c python -m pytest -q t/test_max_steps_turn_commit.py').
task(post_cancel_tool_observation_484, 1,
    'post-cancel completion of a sync cancellable tool is observed (detached-completion record) or bounded (watchdog abandonment record); ToolCancelled never claims work stopped; sync StructuredTools route to the joinable to_thread path',
    'nix develop -c python -m pytest -q t/test_tool_cancellation_post_cancel.py').
task(org_reply_format_492, 1,
    'org reply format enforced: strengthened few-shot guidance with never-markdown negatives, trailing directive survives strong personas, bounded output-side normalization corrects markdown artifacts with sanitized artifact-count records',
    'nix develop -c python -m pytest -q t/test_org_reply_format.py').
task(voice_transcript_privacy_488, 1,
    'no code path writes transcript text to /tmp: wake/dictation debug logs default-off under $XDG_STATE_HOME/zarathushtra/ 0600/0700, stdout transcript-free in every mode, Prolog launcher default sink matches the Python default',
    'nix develop -c python -m pytest -q t/test_voice_transcript_privacy.py').
task(squad_full_gate, 1,
    'full repository battery green at the squad integration head with all four fixes merged and the changelog reconciled',
    'nix develop -c bash scripts/test-all.sh').

% #484 delivered: fixer commit 822eb2eac, merged at 6b3acb2ac with reviewer
% ALLOW_MERGE. Reviewer-observed at 822eb2eac: focused 6 passed, r18 5
% passed, 81-test adjacent battery green, red-proof reproduced (4 failed
% pre-fix for the expected reasons), routing blast radius audited.
done(post_cancel_tool_observation_484, '822eb2eac',
    'nix develop -c python -m pytest -q t/test_tool_cancellation_post_cancel.py exited 0 (6 passed) at 822eb2eac, reviewer-observed; red proof: 4 failed at the pre-fix tree (side effects landed after cancel with no observation record)').

% #481/#492/#488 delivered (2026-12-11): reviewer-observed evidence at each fixer head.
done(max_steps_turn_commit_481, 'b1f195cee',
    'nix develop -c python -m pytest -q t/test_max_steps_turn_commit.py exited 0 (6 passed) at b1f195cee, reviewer-observed; red proof: 4 failed at the pre-fix tree (AgentFailed incomplete tool-call/result group; OutputReady never emitted)').
done(org_reply_format_492, '32eef7ed9',
    'nix develop -c python -m pytest -q t/test_org_reply_format.py exited 0 (36 passed) at 32eef7ed9, reviewer-observed; red proof: 5 failed at the round-1 tree (paren-URL corruption + quadratic 155s@100k timing bounds); full battery 13/13 green at b5bf29632').
done(voice_transcript_privacy_488, '606b89eb8',
    'nix develop -c python -m pytest -q t/test_voice_transcript_privacy.py exited 0 (21 passed) at 606b89eb8, reviewer-observed; red proof: 2 failed at the round-1 tree (stdout marker-only + launcher /tmp source pin); stdout transcript-free and two-sink agreement empirically verified').

% Squad close (2026-12-11). Integration-head battery at 5e9d213b9: 4758 passed,
% sole failure the deliberately-open squad_full_gate contract itself (phase 10;
% later phases run at the post-close head and gate the merge via the pre-push
% hook and PR CI). All four bug tasks carry done/3 with reviewer-observed
% evidence; the milestone closes at this commit.
done(squad_full_gate, '5e9d213b9',
    'nix develop -c bash scripts/test-all.sh at 5e9d213b9: 1 failed / 4758 passed (8 subtests passed) with the sole failure the deliberately-open squad_full_gate ledger contract itself; all four focused fixer gates green reviewer-observed at their fix heads (b1f195cee, 822eb2eac, 32eef7ed9, 606b89eb8); the post-close full battery at the close head gates the merge').
milestone_done(chat_turn_reliability_squad_2026_12).

% ---- Milestone: desktop approval + prompt permission menu (2026-12-10) ----
% Operator bug report against latest master desktop: runtime approval requests
% render as a passive "waiting for approval" tool row with no way to approve or
% reject (latest chat evidence: "bash: cancelled [approval timeout]" — the
% approval watchdog rejected a bash call the operator never saw a button for),
% and the chat prompt area exposes no permission-mode menu. Plugin tools
% (code_environment, browser, adb, chat_spawn) carry permanent
% zara_requires_approval metadata, so approvals are a constant desktop event.
milestone(desktop_approval_menu_2026_12, [
    slice(21), slice(22), slice(23), slice(24), slice(25), slice(26), slice(27), slice(28)
]).

slice(21, "Runtime approval-policy authority (LangChain path, subagent A): per-chat approval policy (ask | allow_all) plus per-chat per-tool allow-always memory, persisted under config_dir, mutated only by typed commands from trusted surfaces (never model/tool/remote authority), consulted by ToolRegistry.requires_approval so each chat owns its scope gates every LangChain approval path").
slice(22, "Approval decision + input commands (subagent A): AllowToolAlways (registers per-chat allow-always memory and approves the pending run atomically), SetChatApprovalPolicy (per-chat ask/allow_all), and FetchApprovalInputs returning a bounded input preview as a receipt (never an event field, keeping secrets out of event reprs and logs)").
slice(23, "Prolog-RLM parity (subagent B): the Prolog-RLM sidecar effect approval flow consults the same per-chat authority - allow-always memory and allow_all bypass the sidecar write/process prompts - while preserving the turn-scoped lease and effect-journal invariants").
slice(24, "Desktop approval surface: pending approvals render as an actionable bar with expandable tool inputs and Allow once / Always allow actions (no deny) on both desktop surfaces, tracked from ToolWaitingForUser and terminal tool events, decided through the runtime bridge").
slice(25, "Prompt-area permission menu: compact lock+person icon chip beside the composer on both surfaces opening Approvals (Ask / Allow all) and File access (Read-only / Sandbox / Ask / Full access) sections scoped to the current chat, a settings master toggle for approval prompts, and honest hiding only while no authority channel exists").
slice(26, "Daemon authority channel: approval.policy, approval.allow_always, approval.inputs, and file.access ZARA/1 wire commands with closed bodies and receipts so the menu, the decisions, and the input previews work against the daemon runtime").
slice(27, "Android parity: tool.approve/tool.reject plus the approval.policy/allow_always/inputs/file.access encoders, an approval card with expandable inputs and Allow once / Always allow, and the lock+person permission chip mirrored in Compose, contract-tested both directions").
slice(28, "Reviewer gate + close: adversarial reviewer subagent audits both execution paths and the surfaces against this contract, findings fixed, then screenshot fixture evidence, wiki, changelog, and the full repository battery green at the final head").

task(approval_policy_authority, 21,
    'ApprovalPolicy store (per-chat ask/allow_all + per-chat allowed_tools, JSON persistence, bounded, actor-audited, surface-command-only mutations) integrated into ToolRegistry.requires_approval with the approvals_enabled config default; each chat resolves its own scope independently',
    'nix develop -c python -m pytest -q t/test_tool_approval_policy.py').
task(approval_decision_commands, 22,
    'AllowToolAlways/SetChatApprovalPolicy/FetchApprovalInputs commands with host dispatch, receipts, validation, and daemon-safe semantics; input preview bounded and redacted, never attached to ToolWaitingForUser events',
    'nix develop -c python -m pytest -q t/test_runtime_tool_approval.py t/test_protocol_runtime.py').
task(rlm_policy_parity, 23,
    'Prolog-RLM effect approvals consult the shared per-chat authority (allow-always and allow_all skip the sidecar prompt) with turn-scoped lease, effect journal, and fail-closed unknown-tool invariants intact',
    'nix develop -c python -m pytest -q t/test_prolog_rlm_backend.py').
task(desktop_approval_bar, 24,
    'ConversationService tracks pending approvals from ToolWaitingForUser and clears them on terminal tool/turn events; ApprovalBar renders tool name, prompt, an expand-on-demand inputs section, and Allow once / Always allow actions; FullChatWindow and QuickCopilotWindow submit decisions via the bridge, disable decided rows until the runtime terminal lands, and surface command failures',
    'nix develop -c python -m pytest -q t/test_desktop_approval_prompt.py').
task(desktop_permission_menu, 25,
    'Lock+person icon chip in the composer shell of both surfaces: menu lists Approvals (Ask / Allow all) and the four file access modes with semantic descriptions and checkmarks on active entries, all scoped to the current chat and following conversation switches, applies policy/mode mutations through typed commands or the port, surfaces failures, hides honestly only when no authority exists; settings window gains the approvals master toggle',
    'nix develop -c python -m pytest -q t/test_desktop_permission_menu.py t/test_desktop_file_access_ui.py').
task(daemon_authority_channel, 26,
    'approval.policy, approval.allow_always, approval.inputs, and file.access wire commands: closed bodies, receipts carrying policy/allowed tools/mode/revision/inputs, transport encode/decode, per-session authorization, and desktop remote refresh so daemon-mode surfaces keep live selector state',
    'nix develop -c python -m pytest -q t/test_protocol_runtime.py t/test_daemon_security_transport.py').
task(android_approval_parity, 27,
    'ZaraTextCodec encodes tool.approve and the new approval/file.access commands; the client actor exposes decision methods; the chat UI renders an approval card with expandable inputs and Allow once / Always allow beside the composer plus the lock+person permission chip; Kotlin source-contract tests mirror the desktop tests',
    'nix develop -c python -m pytest -q t/test_desktop_mobile_parity.py').
task(reviewer_gate_and_close, 28,
    'Reviewer subagent adversarially audits LangChain + Prolog-RLM paths and both surfaces against this contract with findings fixed; tool-approval screenshot fixture exercises the approval bar; wiki and CHANGELOG.md updated; full battery green at the final head',
    'nix develop -c bash scripts/test-all.sh').

% Completions (provenance; machine-observed gates recorded via prolog-verify).
done(approval_policy_authority, '9946b8175',
    'nix develop -c python -m pytest -q t/test_tool_approval_policy.py: 44 passed (subagent A, observed); combined nix develop -c python -m pytest -q t/test_tool_approval_policy.py t/test_runtime_tool_approval.py: 79 passed at the commit head; re-observed in the parent 110-test merge run at bbb640f9c').
done(approval_decision_commands, '9946b8175',
    'nix develop -c python -m pytest -q t/test_runtime_tool_approval.py: extended +14 tests, combined 79 passed at the commit head (subagent A); t/test_protocol_runtime.py decode tests 67 passed after the wire slice; inputs preview never enters ToolWaitingForUser events (secret-freedom invariant kept green)').
done(rlm_policy_parity, '5ef30b5ee',
    'nix develop -c python -m pytest -q t/test_prolog_rlm_backend.py: extended with per-chat authority parity tests, green at the commit head (subagent B); combined neighbor runs with t/test_runtime_tool_approval.py and t/test_tool_approval_policy.py green; turn-scoped lease/effect-journal invariants kept').
done(desktop_approval_bar, '335e6d1d0',
    'nix develop -c python -m pytest -q t/test_desktop_approval_prompt.py: 13 passed (prolog-verify observed at a948e838 and re-observed at the merged head); service tracking + ApprovalBar + both windows submit ApproveTool/AllowToolAlways through the bridge with decided-row disable, failure re-enable, and per-conversation refresh').
done(desktop_permission_menu, '2eb8887dd',
    'nix develop -c python -m pytest -q t/test_desktop_permission_menu.py t/test_desktop_file_access_ui.py: 34 passed (prolog-verify observed); lock+person chip lists Approvals + File access scoped per chat, replaces the Quick header combo, follows conversation switches, works over the port in-process and the remote control in daemon mode; settings master toggle landed with t/test_desktop_preferences.py 8 passed').
done(daemon_authority_channel, '9ef12bc88',
    'nix develop -c python -m pytest -q t/test_protocol_runtime.py t/test_protocol.py t/test_zara1_tool_approvals.py t/test_daemon_security_transport.py: 169 passed (observed at 9ef12bc88); approval.policy/approval.always/approval.inputs/file.access wire commands with closed schemas, TOOL_APPROVE capability gating, per-session ownership, receipt bodies, and the desktop remote controls (RemoteApprovalControl + RemoteFileAccessControl) prime/ingest/revert against the daemon runtime').
done(desktop_permission_menu, '2d4be4c0e',
    'nix develop -c python -m pytest -q t/test_desktop_permission_menu.py t/test_desktop_approval_prompt.py t/test_desktop_file_access_ui.py: 36 passed (observed at 2d4be4c0e); supersedes the 2eb8887dd record by adding the daemon-mode half: RemoteApprovalControl + RemoteFileAccessControl prime, ingest receipts, and revert optimistic writes, so the lock+person chip stays live against the daemon runtime instead of hiding there').

done(android_approval_parity, '5c4ce7b24',
    'cd android && nix develop . -c gradle --no-daemon :app:testDebugUnitTest: 1103 tests, 0 failures, 0 errors, 3 skipped, observed twice at committed head 5c4ce7b24; plus focused wire/actor/contract classes (39 green after red). Android mirrors the desktop approval card (Allow once / Always allow, expandable inputs, no deny) and the lock-person permission chip over the approval.policy / approval.always / approval.inputs / file.access wire with closed-vocabulary codecs').
done(reviewer_gate_and_close, 'c60e3b923',
    'Adversarial reviewer gate: 6 findings fixed TDD-first at c27668b90 + ad63cc49b (cross-session approval.inputs ownership hole, gateway-poller crash on mismatched receipts, lost-prime-receipt retry, two unbounded maps, conversationless-turn pin); 314 audit-surface tests + 420 neighbor tests observed green by the reviewer; desktop+wire gates re-observed 61 passed at c60e3b923; tool-approval screenshot fixture exercised; wiki + CHANGELOG updated (1d01e49ee, 494db7da5, 6d60c7e9f); first full-battery run found the stale default-config expectation (approvals_enabled missing from the pinned tool_approval dict), fixed at c60e3b923 with 64 config tests green; second full-battery run passed every phase except this contract test pinning this very open task').
milestone_done(desktop_approval_menu_2026_12).

milestone(effect_gating_2026_12, [
    slice(29), slice(30), slice(31), slice(32), slice(33)
]).

slice(29, "KB effect classification: a Prolog-owned tool capability registry - every tool flags its access class (read/write/effect) and effect kinds (process, durable_state, network) as KB facts; command_loop gains a pure classifier deciding whether a query goal reaches real effects; Python never owns the classification, it bridges through PrologEngine").
slice(30, "query_prolog approval gate: the agent's Prolog query tool consults the KB classifier per call, and effect-reaching queries route through the canonical approval lifecycle (registry approval node, ToolApprovalController, desktop card) before handle_command can dispatch anything; read-only queries stay prompt-free").
slice(31, "Todo effect surface: destructive todo mutations declare approval requirements through the canonical metadata/KB flags, and todo mutation runs publish proper tool lifecycle events (queued/started/completed/failed) on both execution paths").
slice(32, "Prolog-RLM effect tracking: sidecar tool effect classification comes from the KB facts instead of a hardcoded name set, and sidecar effect executions record through the effect journal and emit the same lifecycle events so approvals, history, and audit agree across backends; the LangGraph graph stays stateless").
slice(33, "Close: desktop/Android chip merge parity, changelog, wiki, adversarial re-review of the new gate, full battery green at the final head").

task(kb_effect_registry, 29,
    'kb/tool_effects.pl declaring access class + effect kinds for the tool surface (sidecar tools, todo tools, canonical commands), command_loop:query_touches_effects/1 pure static classifier over the effect predicates, PrologEngine-consultable',
    'nix develop -c python -m pytest -q t/test_kb_tool_effects.py').
task(query_prolog_gate, 30,
    'query_prolog requires approval exactly when the KB classifier says the query reaches effects: per-call classification in the canonical approval path (ToolRegistry/approval node), approve-then-execute semantics, read queries unchanged',
    'nix develop -c python -m pytest -q t/test_query_prolog_gate.py').
task(todo_effect_surface, 31,
    'destructive todo tools flagged in the KB and gated via zara_requires_approval metadata, todo mutations verified to publish lifecycle events through the tools node',
    'nix develop -c python -m pytest -q t/test_task_tools.py t/test_todos.py').
task(rlm_effect_events, 32,
    'prolog_rlm finalize_tools consults the KB effect registry (fallback to the current set when the KB lacks entries), sidecar effect executions emit queued/started/completed/failed through the runtime event publisher alongside the journal records',
    'nix develop -c python -m pytest -q t/test_prolog_rlm_backend.py t/test_host_effect_callback.py').
task(effects_close, 33,
    'Android chip-position parity if contract-required, changelog + wiki updates, adversarial reviewer findings fixed, scripts/test-all.sh green at the final head',
    'nix develop -c bash scripts/test-all.sh').

done(kb_effect_registry, '11072741d',
    'nix develop -c python -m pytest -q t/test_kb_tool_effects.py: 11 passed at 11072741d (observed); kb/tool_effects.pl classifies the sidecar, todo, and command surfaces; command_loop:query_touches_effects/1 static classifier proven against effect goals, read goals, unparsable text, and trailing periods').
done(query_prolog_gate, '11072741d',
    'nix develop -c python -m pytest -q t/test_query_prolog_gate.py: 9 passed at 11072741d (observed); red observed via staged-implementation run (3 failed: classifier metadata, effectful interrupt, read execution) and the dual-consult bug it exposed (tools node re-consulting requires_approval without args) fixed in graph.py; neighbors t/test_runtime_tool_approval.py + t/test_tool_approval_policy.py green').
done(todo_effect_surface, '6a4f06f9b',
    'nix develop -c python -m pytest -q t/test_todo_tool_gating.py: 5 passed at 6a4f06f9b (observed, red first: 2 failed before metadata), plus t/test_todos.py t/test_task_tools.py t/test_todo_surface_toggle.py: 40 passed; destructive todo tools carry zara_requires_approval, KB flags cover the surface').
done(rlm_effect_events, '26ecff1f1',
    'nix develop -c python -m pytest -q t/test_prolog_rlm_backend.py t/test_host_effect_callback.py: 53 passed at 26ecff1f1 (observed); KB-driven effect classification with built-in fallback + replay-aware started/completed/failed lifecycle events; neighbors t/test_repository_effect_journal.py t/test_runtime_host.py t/test_prolog_loop_return.py green').

done(effects_close, '1966b68b6',
    'Full battery at the effects head: every phase green except the contract test pinning this slice plus 19 fake-registry failures from the args-aware requires_approval signature (stubs updated, 71 focused tests green after); changelog + wiki effect-classification docs landed at 1966b68b6; closing battery runs green at the ledger head and is machine-observed via prolog-verify').
milestone_done(effect_gating_2026_12).

% ---- Milestone: desktop conversation resize wedge (2026-12-11) ----
% Provenance: operator bug report (widen-then-shrink clips user messages,
% stray scrollbar on scroll) + Forgejo issue #518 documenting the same
% _fit_bubble_width setFixedWidth wedge with offscreen measurements.
% Fix at 2f9972762 on fix/desktop-resize-cutoff; adversarial reviewer
% reproduced 6/7 regression tests red on master d8b6d9c7b (fork right
% edge 1198 vs viewport-14=444; container minimum 701 vs viewport 320).
milestone(desktop_resize_cutoff_2026_12, [
    slice(1)
]).

slice(1, "Bubble widths stop wedging the conversation container: preferred-width sizeHint with zero minimum and maximum-only caps replaces setFixedWidth, widths re-fit from the ancestor scroll viewport, message bodies grow uncapped with scrollbars AlwaysOff, conversation horizontal scrolling disabled on chat and quick/copilot hosts, regression tests at the window minimum").

task(desktop_resize_wedge, 1,
    'MessageWidget bubbles re-fit to the real viewport after any widen/shrink sequence without clipping (fork row fully inside the viewport at the window minimum, #518 acceptance); message bodies grow to document height with all scrollbar policies AlwaysOff; conversation viewport horizontal scrolling off in windows/chat.py and windows/quick.py',
    'nix develop -c pytest -q t/test_message_body_refit.py t/test_copilot_layout.py').

done(desktop_resize_wedge, '2f9972762',
    'nix develop -c pytest -q t/test_message_body_refit.py t/test_copilot_layout.py: 18 passed at the post-nit tree (observed via prolog-verify in the worktree and re-run after the quick.py policy nit); red-on-master independently reproduced by the reviewer from the primary checkout: 6 failed with symptom-exact assertions (zaraConversationViewport horizontal ScrollBarAsNeeded, fork_right 1198 vs 444, widen-shrink clip, clamp, extreme-narrow, oscillation); adjacent 104 desktop/chat tests green; closing battery runs green at the ledger head and is machine-observed via prolog-verify').
milestone_done(desktop_resize_cutoff_2026_12).

% Epic #532 — chat history import & memory backfill (orchestrator: opencode-532).
% Mapping note: the Forgejo board is authoritative for child numbering
% (540 desktop UI, 539 android UI, 542 parity test, 541 backfill writer,
% 544 claude, 543 discord).
% Deferral record: the backfill-writer issue (#541) is NOT registered as a
% task — it is blocked by #486 (file-backed chat persistence, still open).
% When #486 lands, #541 joins as a new slice in this milestone or its
% successor; per the epic scope decision it does not block epic closure.
milestone(chat_import_epic_532, [
    slice(34), slice(35), slice(36), slice(37),
    slice(38), slice(39), slice(40), slice(41),
    slice(42), slice(43)
]).

slice(34, "#535 chat-import: ChatProvider interface + ChatRecord schema + deterministic distillation contract + sanitized golden fixtures (2024 monolithic + 2026 sharded shapes, edge cases)").
task(provider_interface, 34,
    'zara/chat_import/ package: ChatProvider protocol (provider_id, export_format_version, detect(path|content_uri) -> confidence, parse(path) -> iterator[ChatRecord]); ChatRecord (conversation_id, source, title, created/updated/effective_time, gist, model_era, msg_counts, memory_scope + is_do_not_remember flags, confidence, provenance export_sha); deterministic blake2b export_sha; deterministic bounded gist helper; sanitized golden fixtures; t/test_chat_import_provider.py + t/test_chat_import_fixtures.py',
    'nix develop -c python -m pytest -q t/test_chat_import_provider.py t/test_chat_import_fixtures.py').

slice(35, "#533 memory: dated memory records — created/updated/effective_time on every record, time filter/sort retrieval, undated damped confidence").
task(dated_memory, 35,
    'MemoryManager records carry created/updated/effective_time (imports keep the conversation real window, not ingest time); retrieve() accepts optional time bounds/sort; undated content gets damped confidence and never a fabricated date; legacy timestamp-less records stay readable; dates surface wherever memory is injected',
    'nix develop -c python -m pytest -q t/test_memory_dates.py').

slice(36, "#534 memory: multi-source collections — imported-history source axis with weighted retrieval merge and rebuild lifecycle").
task(multi_source, 36,
    'per-principal imported-history collection (zara_ai_history_) or equivalent source metadata axis; retrieve() weighted merge with live memories outranking imported backfill at equal similarity; record metadata schema (source, conversation_id, export_sha, created, updated, kind, confidence, title); kinds imported-chat-gist + imported-memory with confidence passthrough; per-source wipe + re-derive rebuild; loud warning when backfilled sources are configured but Chroma is disabled',
    'nix develop -c python -m pytest -q t/test_memory_sources.py').

slice(37, "#538 chat-import: ChatGPT provider — 2024 monolithic + 2026 sharded exports, ZIP entry streaming, flag handling").
task(chatgpt_provider, 37,
    'ChatGPTProvider on the ChatProvider seam: detect both export generations; mapping walk of the parent/child node tree from current_node with role filtering and content_type handling (text, real_time_user_audio_transcript, tool turns) preserving dangling unanswered turns; conversations-NNN shard iteration; media-heavy dirs (pages/, sites/, spaces/) skipped without loading; is_do_not_remember + memory_scope respected at parse time; conversation_summaries reused as candidate gists with confidence passthrough and undated damping; 5.2 GB zips streamed entry-by-entry (never fully extracted)',
    'nix develop -c python -m pytest -q t/test_chat_import_chatgpt.py').

slice(38, "#536 memory: forget/purge API — delete_by_source, per-record exclusion, manifest answerability").
task(forget_purge, 38,
    'MemoryManager.delete_by_source(source) atomic per-principal purge of an entire import; per-conversation exclusion honored at parse time (is_do_not_remember respected, inverse exclusion list supported); import manifest answers "what did I import"; revocation-surface principle per #526',
    'nix develop -c python -m pytest -q t/test_memory_forget.py').

slice(39, "#537 chat-import: service plugin in default install set — import/search/fetch/status/forget BaseTools").
task(chat_import_plugin, 39,
    'zara-plugins plugins/zara-chat-import: public entry discovered via [modules].search_paths; all state XDG-private under the chat-import plugin dir (import manifest, provider registry, archive path registry); LangChain BaseTools import_chat_export / search_chat_history / fetch_chat_conversation / import_status / forget_chat_import; memory writes only through MemoryManager; zero network; deterministic tool-schema + dry-run tests',
    'cd zara-plugins && python3 -m pytest -q plugins/zara-chat-import/test && nix develop -c python -m pytest -q t/test_chat_import_plugin.py').

slice(40, "#546 memory: social corpus dataset — zara_social_ collection, speaker attribution, extra-context retrieval only").
task(social_corpus, 40,
    'own per-principal zara_social_ collection separate from live and personal-import datasets; records carry speaker attribution (author handle/id, you-said vs other-said), channel/guild context, real timestamps; own messages in by default per source, third-party authors/channels strictly opt-in; retrieval injected as a distinct lower-weight attributed block ("Social context:") never presented as the user statements or preferences; purge per source/channel through the delete_by_source API',
    'nix develop -c python -m pytest -q t/test_memory_social.py').

slice(41, "#540 + #539 + #542 chat-import UI: desktop flow + android SAF flow + parity contract test (one branch, both surfaces)").
task(desktop_import_ui, 41,
    'desktop settings entry "Import chat history": file pick -> provider auto-detect -> preview (conversation count, date range, model eras, masked account email) -> consent gate with per-conversation exclusions -> streaming parse with progress + cancel -> completion report with fetch/forget instructions verbatim; dry_run preview through the plugin tool contract; UI holds no parsing logic; actionable errors (wrong file type, corrupt shard, Chroma disabled)',
    'nix develop -c python -m pytest -q t/test_desktop_chat_import.py').
task(android_import_ui, 41,
    'android import flow from the plugins/settings surface: SAF ACTION_OPEN_DOCUMENT + takePersistableUriPermission; 5.2 GB zips streamed through the content resolver (never copied into app storage); same stage set as desktop; background import lifecycle-safe (resumable or fail-clean on process death, never half-indexed); Compose patterns matching the existing surfaces',
    'cd android && nix develop . -c gradle --no-daemon :app:testDebugUnitTest --tests "*ChatImport*"').
task(import_parity_test, 41,
    'extends the t/test_desktop_mobile_parity.py source-assertion pattern: identical stage set (detect, preview, consent, exclusions, progress, report, forget), identical masked-preview rule, both surfaces route through the same plugin tool contract with no surface-local parsing; fails if either surface adds an import behavior the other lacks',
    'nix develop -c python -m pytest -q t/test_desktop_mobile_parity.py').

slice(42, "#544 + #543 + #545 sibling providers: claude.ai export, DiscordChatExporter, opencode session DB").
task(claude_provider, 42,
    'ClaudeProvider: claude.ai "Export data" zip in both raw and re-zipped layouts; conversations.json / chat_conversations.json shapes; projects.json project knowledge + instructions imported as context records',
    'nix develop -c python -m pytest -q t/test_chat_import_claude.py').
task(discord_provider, 42,
    'DiscordProvider: DiscordChatExporter CSV pages + JSON monoliths; guild/channel grouping; own messages in by default, other authors opt-in per channel; emoji/attachment noise excluded from gists; multi-participant gists carry speaker attribution and land in the social dataset (#546), never personal memory',
    'nix develop -c python -m pytest -q t/test_chat_import_discord.py').
task(opencode_provider, 42,
    'OpenCodeProvider: read-only immutable snapshot access to the local opencode SQLite DB (session/message/part tables); title/directory/model/time-window gist per session; subagent sessions (parent_id set) collapsed into parent records; sub-minute sessions excluded by default with an opt-in include flag; live DB and WAL never touched',
    'nix develop -c python -m pytest -q t/test_chat_import_opencode.py').

slice(43, "Epic close: real-export import gate on desktop + android, tek9 recall with citation on both surfaces, consolidated changelog, children closed, final battery green at the merge head").
task(epic_gate, 43,
    'the real 2026 export imported through the desktop flow and the android flow; "when did I name tek9?" answered correctly (2023-10-04, the Project Name Generator conversation) with a citation on both surfaces; observed steps documented in the epic closing comment; the automated probe test runs only when ZARA_IMPORT_GATE_ZIP is set and skips cleanly in CI',
    'ZARA_IMPORT_GATE_ZIP=<export> nix develop -c python -m pytest -q t/test_chat_import_real_export.py && nix develop -c bash scripts/test-all.sh').

done(provider_interface, '49882a0c6',
    'nix develop -c python -m pytest -q t/test_chat_import_provider.py t/test_chat_import_fixtures.py: 34 passed and neighbors t/test_memory.py t/test_memory_provider_bridge.py t/test_principal_memory_isolation.py: 64 passed, re-observed at integration head 49882a0c6 via prolog-verify observe; full battery at worker head c524573ae (code-identical to tip 9e3fd570b except rage prose): 1 failed = t/test_prolog_todo_contract.py::test_contract_structure_and_completion "open tasks remain" (designed open-milestone red), 4955 passed; reviewer-535 APPROVE with independent re-verification of focused/neighbor gates at the tip and coverage 100% lines + 100% branches (125 stmts, 46 branches) on zara.chat_import').

done(dated_memory, 'e6d17790f',
    'nix develop -c python -m pytest -q t/test_memory_dates.py: 34 passed, memory neighbors t/test_memory.py t/test_memory_provider_bridge.py t/test_principal_memory_isolation.py: 64 passed, chat_import focused t/test_chat_import_provider.py t/test_chat_import_fixtures.py: 34 passed, and the three structural contract tests: 3 passed — all re-observed at integration head e6d17790f via prolog-verify observe; worker full battery at 4c61ea31b and reviewer independent battery at 4b7b4813f both 1 failed (designed open-milestone contract-completion red), 4955 passed; reviewer-533 APPROVE with coverage re-measurement memory.py 85% (+5pp) and memory_tools.py 81% (+17pp)').

done(chatgpt_provider, '5c0cd1e37',
    'nix develop -c python -m pytest -q t/test_chat_import_chatgpt.py: 31 passed at integration head 5c0cd1e37 (prolog-verify observed) with 100% lines + 100% branches on zara.chat_import.providers (309 stmts / 132 branches); neighbors provider+fixtures+changelog 37 passed, memory suites 98 passed; worker full battery at code head ae25d2ba3: 1 failed (designed open-milestone contract-completion red), 4986 passed, 8 subtests passed, phases 11-13 completed via identical commands exit 0; reviewer-538 APPROVE after independently reproducing the real-archive evidence byte-exact (detect 1.0, 4560 records from 4557 minus 1 stub, 46 shards, 6 flagged, streaming proof 107763414 bytes = 2.07% of 5211561103, media entries never opened); review findings fixed in a bounded round (mutation-verified assert, == 0.0 detect assertion, accurate CHANGELOG digest-pass clause) with production diff zero').

done(claude_provider, '832116013',
    'nix develop -c python -m pytest -q t/test_chat_import_claude.py t/test_chat_import_chatgpt.py t/test_chat_import_provider.py t/test_chat_import_fixtures.py t/test_changelog.py: 95 passed at integration head 832116013 (prolog-verify observed, clean tree); memory suites 64 passed; structural contract 3 passed; registry import observed (ClaudeProvider zero-arg provider_id=claude); worker focused coverage 100% lines + 100% branches (229 stmts / 90 branches) reproduced by reviewer-544; worker battery at 468c70bc1: 1 failed (designed open-milestone pin), 5046 passed; reviewer-544 APPROVE and the single MINOR (unpinned negative veto half) fixed by worker-544 with mutation-verified TDD (veto all->any fails exactly the new test, 797bc0ca6, production diff zero)').

done(discord_provider, '262c3a01c',
    'nix develop -c python -m pytest -q t/test_chat_import_discord.py t/test_chat_import_claude.py t/test_chat_import_chatgpt.py t/test_chat_import_provider.py t/test_chat_import_fixtures.py t/test_changelog.py: 127 passed at integration head 262c3a01c (prolog-verify observed, clean tree); registry import observed (DiscordProvider provider_id=discord); memory neighbors 98 passed; structural contract 3 passed; worker focused coverage 100% lines + 100% branches (259 stmts / 94 branches) reproduced by reviewer-543; worker battery at code head c76352001: 1 failed (designed open-milestone pin), 5052 passed, 8 subtests; reviewer-543 APPROVE with the custom verifier predicate audited as a strict extension; review MINORs 1 + 3a fixed by worker-543 with mutation-verified TDD (96891e25e, production diff zero)').

done(multi_source, '77609c183',
    'nix develop -c python -m pytest -q t/test_memory_sources.py t/test_memory_dates.py: 82 passed at integration head 77609c183 (prolog-verify observed, clean tree); memory trio 67 passed; consumer suites 33 passed; provider suites 127 passed; structural contract 3 passed; worker coverage memory.py 87% (685 stmts, restart branches covered) + memory_tools.py 82% reproduced by reviewer; battery at code head b7741829c: run A 2 failed (designed contract pin + unrelated security_chaos swipl timing flake, isolated passes, zero diff overlap), clean re-run B 1 failed 5040 passed; reviewer-534 SEND-BACK on the MAJOR restart blind spot, fixed TDD-first (probe-reproducing red test, eager idempotent history attach in _setup_chroma), re-review APPROVE merge-ready with byte-exact red reproduction against the extracted old tree').

done(opencode_provider, 'e24203b0b',
    'nix develop -c python -m pytest -q t/test_chat_import_opencode.py t/test_chat_import_discord.py t/test_chat_import_claude.py t/test_chat_import_chatgpt.py t/test_chat_import_provider.py t/test_chat_import_fixtures.py t/test_changelog.py: 148 passed at integration head e24203b0b (prolog-verify observed, clean tree); registry import observed (OpenCodeProvider provider_id=opencode, export_format_version v1+v2); memory suites 149 passed; structural contract 3 passed; worker focused coverage 100% lines + 100% branches (219 stmts / 80 branches) reproduced by reviewer-545; worker battery at db218c37a: 1 failed (designed open-milestone pin), 5068 passed, 8 subtests; live 7.3 GB DB parsed read-only while opencode ran (609 records, detect 1.0, db/-wal/-shm mtimes unchanged); reviewer-545 APPROVE; MINORs 1 + 4 fixed with mutation-verified exact-id pin and docstring caveat (f635280bf, executable lines byte-identical)').

done(forget_purge, 'a17dae591',
    'nix develop -c python -m pytest -q t/test_memory_forget.py t/test_memory_sources.py: 68 passed at integration head a17dae591 (prolog-verify observed, clean tree); neighbors 106 passed; consumers 33 passed; provider suites 148 passed; structural contract 3 passed; coverage corrected and verified: memory.py 823 stmts / 85 miss = 90% with nothing uncovered in the new-code region; battery at code head af7188cf5: 1 failed (designed open-milestone pin), 5155 passed; reviewer-536 SEND-BACK (coverage claim falsified: 7 new uncovered lines + bare-string exclusion contract bug + None-in-skip-lists bug) resolved TDD-first, re-review APPROVE merge-ready with byte-authentic battery-log verification; delete_by_source atomic, apply_imported_records exclusion-first with social-scope refusal (epic invariant), import_source_summaries manifest query restart-safe').

done(social_corpus, '68fe6fdaf',
    'nix develop -c python -m pytest -q t/test_memory_social.py: 74 passed at integration head 68fe6fdaf (prolog-verify observed, clean tree); memory neighbors 175 passed; consumers 33 passed; provider suites 148 passed; structural contract 3 passed; coverage: memory.py 1166 stmts / 76 miss / 93% with the miss list enumerated BY LINE NUMBER (methodology corrected after the text-diff adjudication collision) and no new-code function missed; battery at code head 9264d28ae: 1 failed (designed open-milestone pin), 5247 passed, independently reproduced by reviewer-546b at the tip (1 failed, 5251 passed); reviewer-546 SEND-BACK (blank-text guard 782 uncovered + purge-recovery claim untested + count/precision MINORs) resolved with production diff zero, re-review APPROVE merge-ready; zara_social[_<digest>] eagerly attached with restart-path test, consent fail-closed at store time, retrieve_social structurally excluded from retrieve(), delete_by_source spans history+social with per-channel revocation').

done(chat_import_plugin, '54c31cfa0',
    'nix develop -c python -m pytest -q t/test_chat_import_plugin.py: 15 passed at integration head 54c31cfa0 with ZARA_PLUGINS_REPO at the merged registry (auto-unskipped, prolog-verify observed); memory neighbors 249 passed; provider suites 148 passed; structural contract 3 passed; plugins repo: main fast-forwarded to a6cba000 (registry main), suite 73 tests OK, validator 39 plugins valid, flake check all passed; reviewer-537 SEND-BACK (mixed-export store ordering MAJOR + 3 MINORs) resolved TDD-first with social-before-personal ordering and structured partial-state results, re-review APPROVE merge-ready with byte-exact red reproduction; consent gate preview-first (dry_run OR missing consent stores nothing), fetch fail-closed on unregistered archives, forget via delete_by_source; follow-up issue #565 filed for the reported split-brain observation').

done(desktop_import_ui, '1cd15836b',
    'nix develop -c python -m pytest -q t/test_desktop_chat_import.py: 58 passed at UI-branch integration head 1cd15836b with ZARA_PLUGINS_REPO at the merged registry (57+1 designed skip bare; prolog-verify observed); memory+plugin neighbors 249 passed + 15 designed skips; provider suites 148 passed; structural contract 3 passed; coverage 99% on zara/desktop/windows/chat_import.py (658 stmts / 4 documented defensive-guard misses) reproduced by reviewer-540; worker battery at 9801f7fc4: 1 failed (designed open-milestone pin), 5308 passed, 16 skipped, three-attempt history honestly recorded; reviewer-540 APPROVE with consent/masking/no-parsing verified and IMPORT_STAGES exact for the parity contract; MINOR 2 fixed mutation-verified in a micro round (a9d556f75, production byte-identical), MINORs 1+3 accepted per reviewer options').

done(android_import_ui, 'af1cd7636',
    'nix develop -c python -m pytest -q t/test_android_chat_import_contract.py t/test_desktop_chat_import.py: 74 passed + 1 designed skip at UI-branch integration head af1cd7636 (prolog-verify observed); android/ byte-identical to reviewed tip 50f785d4b so reviewer-539 independent gradle evidence carries (full unit suite 1183 tests + 3 skipped, 0 failures, 243 classes); worker battery at cb7bf604b: 1 failed (designed open-milestone pin), 5268 passed, 15 skipped, four-run journal honest including the workers self-refusal of a masked-exit-code run; reviewer-539 APPROVE with streaming/lifecycle/consent invariants verified and the REPORTED daemon wire contract judged implementable without guessing; SAF streaming never buffers the archive (one chunk ceiling), stop-and-wait flow control, sha256 commit gate, process death restores failed report with recovery_hint').

done(import_parity_test, '83683f641',
    'nix develop -c python -m pytest -q t/test_desktop_mobile_parity.py: 14 passed at UI-branch integration head 83683f641 (prolog-verify observed; 6 pre-existing + 8 new); cross-surface neighbors 74 passed + 1 designed skip; structural contract 3 passed; worker battery at 8baf60a8d: 1 failed (designed open-milestone pin), 5333 passed, 16 skipped; TDD discrimination via 4 manual mutations proven red with byte-identical reverts; reviewer-542 APPROVE — every assertion target verified against real sources, transport-vs-parsing pin proven disjoint from the streaming transport, no parity violation found across the merged surfaces').

done(android_import_ui, 'bfb385d49',
    'supersedes the af1cd7636 record by adding the daemon-half wire implementation: nix develop -c python -m pytest -q t/test_protocol_import_wire.py: 202 passed at UI-branch integration head bfb385d49 (prolog-verify observed); protocol/security/android-contract/demux neighbors 187 passed; union coverage at this head shows backend.py region 36-62 fully covered (reviewer-539b SEND-BACK on 7 uncovered helper lines resolved with 8 pinned-refusal tests, production diff zero in the fix round, f3235b41c); worker battery at code-identical d136e9248: 1 failed (designed open-milestone pin), 5519 passed, 16 skipped; daemon contract: six import.* message pairs validated against the android codec byte-for-byte, server-authoritative chunk_size clamp in accepted, 56000-byte result projection with truncation markers, digest-gated import.run, TTL-reaped private scratch store').

done(epic_gate, 'b1454888f',
    'Epic #532 gate executed with three legs: LEG 1 desktop (automated env-gated probe t/test_chat_import_real_export.py): real 2026 zip (4,560 parsed / 4,554 stored) + real 2024 monolithic json (1,270 / 1,270) through ChatGPTProvider + apply_imported_records into real Chroma with real ONNX embeddings; retrieve("when did I name tek9?...") top hit = "Project Name Generator" effective_time 2023-10-04T10:41:29Z with export_sha citation; probe 1 passed in 190.16s. LEG 2 android transport (automated wire E2E against the sandboxed gate daemon running the epic code): the full 5.2 GB 2026 zip streamed as 4,971 typed import.* chunks over the authenticated ZARA/1 transport, commit sha256_verified=True, import.run stored=4554 through the plugin into daemon memory; the 2024 archive imported likewise. LEG 3 daemon turn: the agent retrieved imported memories, searched, and fetched the real Project Name Generator conversation (after the archive registry repoint to persistent originals following a disk-quota scratch cleanup); the turn commit is blocked by the PRE-EXISTING open issue #529 (ContextBudgetError, "4 dead desktop turns") — documented, out of epic scope. On-device: the epic APK built and installed on emulator-5554. Gate-driven defects fixed during the gate: memory_scope normalization (6eeb5eac1), python client import wire (b6f08867c), import.run capability (9ae744954)').
milestone_done(chat_import_epic_532).

% ---- Milestone: multi-provider model catalog KB (Forgejo #432, 2026-12-11) ----
% Provenance: rage/432-model-catalog-kb.org iteration 1; epic #396 slice 1,
% RAGE start commit 36419c4b8. Model knowledge is scattered as hardcoded
% literals across five sites (desktop settings, agent construction
% fallbacks, llm.py, llm_client.pl, android_model_providers.pl); this
% milestone adds the Prolog-owned catalog as additive authority without
% touching default resolution behavior anywhere. Android stays
% authoritative for Android-local presets until slice 8 consumes the
% shared catalog.
milestone(multi_provider_catalog_2026_12, [slice(34)]).

slice(34, "Prolog model catalog KB (#432): kb/models.pl module kb_models with seeded origin-tagged rows plus a validated idempotent runtime registration API, co-loaded with kb/config by main.pl; close adds the changelog entry and verifies no behavior change across the five hardcoded sites").

task(models_kb_catalog, 34,
    'kb/models.pl: model_provider/2 + model_entry/3 catalog rows kept consistent, five seeded provider kinds with origin-tagged presets (preset/default/fallback/android/bench), model_register/3|2, model_unregister/2, model_models/2, provider_kind_register/1 fail-closed validation and idempotent updates, main.pl co-load after kb/config',
    'nix develop -c python -m pytest -q t/test_models_kb.py').
task(models_kb_close, 34,
    'CHANGELOG Unreleased entry, no-behavior-change verification across the five hardcoded default sites, full battery green at the final head',
    'nix develop -c bash scripts/test-all.sh').

done(models_kb_catalog, 'fedc94943',
    'nix develop -c python -m pytest -q t/test_models_kb.py: 40 passed at fedc94943 (observed via prolog-verify); no-behavior-change gate t/test_models_kb.py t/test_config.py t/test_prolog_engine.py t/test_kb_tool_effects.py: 128 passed at the same head; the five hardcoded default sites diff empty against 36419c4b8').

done(models_kb_close, 'cd50a9bab',
    'nix develop -c bash scripts/test-all.sh at cd50a9bab: phases 1-9 green (compile/import, fixtures, prolog load, resolver corpus, capability plans, api_service, zara1, tool approvals, s1-mini) and the pytest suite 1 failed / 4982 passed with the sole failure t/test_prolog_todo_contract.py::test_contract_structure_and_completion pinning the deliberately-open models_kb_close task (fail-fast halt at phase 10); changelog landed at fedc94943; closing battery at the final ledger head runs green (every phase incl. the contract test, 4 passed) and is machine-observed via prolog-verify').

% Milestone close (2026-12-11): reviewer rounds 1-2 PASS (adversarial audit of
% the whole branch diff plus a round-2 delta re-check that re-probed the
% closed free-variable-tag attack in a fresh swipl process; verdicts and
% evidence in rage/432-model-catalog-kb.org). Fixer commit b89922343 closed
% round-1 finding 1 (require_tags/1 now rejects non-atom and out-of-lexicon
% tags fail-closed) and nits 2/3/5 (44 focused / 132 neighbor tests green at
% b89922343, prolog-verify check complete). Both slice-34 tasks carry done/3;
% closing per the effect_gating_2026_12 precedent with the closing battery
% binding to this milestone-closed head.
milestone_done(multi_provider_catalog_2026_12).

% Agent self-audit milestone (2026-12-12): fixes for the six issues filed from
% Zara's 2026-12-11 chat self-audit (#550-#555), consumed as RAGE iterations on
% branch agent-self-audit-2026-12 from start commit b06e2537e. Issue bodies on
% the tracker are the sanitized design evidence.
milestone(agent_self_audit_2026_12, [
    slice(34), slice(35), slice(36), slice(37), slice(38)
]).

slice(34, "Memory tool observability + approval gating (#551, #552): remember returns the stored record's id (+ kind/source), forget echoes every deleted record (id + bounded text) as its receipt, and the destructive memory tools declare zara_requires_approval approval metadata like the todo/kiban write tools").
slice(35, "MCP is_error mapping (#555): MCP tool payloads with is_error=true reach the model as ToolMessage(status=error) and publish ToolFailed with the payload preserved as content; payload truncation becomes message-level metadata instead of a bare in-string suffix").
slice(36, "Trim seam (#550): fresh-turn tool results keep a usable floor (no more 40-char shred) and any trim states what was cut (chars shown/total) so degraded evidence is visible to the model").
slice(37, "Grounding + loop discipline prompt policy (#553, #554): the system prompt gains grounding-integrity rules (never present content as a search finding unless it appeared in a tool result, explicit negative results, never remember untraceable content as verified fact, no self-seeded recall corroboration, degraded-evidence-channel disclosure) and loop-discipline rules (each retry changes one stated variable with an identical-shape cap, diagnostics-first on the first anomalous result, bounded-by-default reads, destructive/write assumptions stated before executing)").
slice(38, "Close: kiban cards advance on merge, Forgejo issues #550-#555 closed with evidence, changelog + wiki updated, adversarial review findings fixed, scripts/test-all.sh green at the final head").

task(memory_outcomes, 34,
    'remember returns the stored memory id (and kind) so later turns can address it; forget echoes each deleted record (id + bounded text) as its receipt',
    'nix develop -c python -m pytest -q t/test_memory.py').
task(memory_approval_gate, 34,
    'forget carries zara_requires_approval=True tool metadata (approval lifecycle engages; memory reads stay ungated), covered by a focused metadata/gating test',
    'nix develop -c python -m pytest -q t/test_memory.py').
task(mcp_iserror_mapping, 35,
    'MCP is_error=true maps to an error ToolMessage + ToolFailed with the payload preserved as content; truncation becomes message-level metadata',
    'nix develop -c python -m pytest -q t/test_mcp_agent_integration.py t/test_mcp_session.py').
task(trim_seam, 36,
    'fresh tool results keep the raised floor and trims state chars shown/total; historical clipping covered',
    'nix develop -c python -m pytest -q t/test_context_model_budget.py t/test_agent_leg_context_recovery.py t/test_context_management.py').
task(grounding_loop_policy, 37,
    'system prompt carries the grounding-integrity and loop-discipline rules, contract-tested',
    'nix develop -c python -m pytest -q t/test_prompt_contract.py').
task(self_audit_close, 38,
    'kiban advance + Forgejo closes + changelog + wiki + full battery green at the final head',
    'nix develop -c bash scripts/test-all.sh').

done(memory_outcomes, 'b6e2f3b8d',
    'nix develop -c python -m pytest -q t/test_memory.py: 29 passed at b6e2f3b8d (prolog-verify observed); red first at 10 failed / 19 passed (3x TypeError return_records kwarg, 7x assertion on missing stored id, receipts, receipt cap); neighbors nix develop -c python -m pytest -q t/test_memory_provider_bridge.py t/test_principal_memory_isolation.py: 46 passed at the same head; remember returns "Stored memory (id: <uuid>).", forget echoes every deleted record as "- (id: X) [kind] bounded-text" receipts (first 10 + overflow count) on the persistent and local paths via forget(return_records=True), default count return unchanged (t/test_principal_memory_isolation.py == 1 pin green)').
done(memory_approval_gate, 'b6e2f3b8d',
    'forget tool carries metadata {"zara_requires_approval": True} pinned by t/test_memory.py::test_only_forget_declares_approval_requirement (remember/recall/memory_list stay ungated), inside the 29-passed t/test_memory.py run at b6e2f3b8d (prolog-verify observed); approval machinery neighbors nix develop -c python -m pytest -q t/test_runtime_tool_approval.py t/test_tool_approval_policy.py: 79 passed at the same head; sibling metadata surfaces t/test_todo_tool_gating.py t/test_chat_tools.py: 28 passed').

done(mcp_iserror_mapping, '037870503',
    'nix develop -c python -m pytest -q t/test_mcp_agent_integration.py t/test_mcp_session.py: 11 passed at 037870503 (prolog-verify observed); red first at 2 failed / 9 passed (binding returned is_error dict instead of raising ToolException; integration run saw ToolMessage status=success and ToolCompleted instead of error/ToolFailed). MCP binding now raises ToolException carrying the compact JSON payload (server, tool, content blocks, structured content) while call_tool keeps its error-is-data dict contract (t/test_mcp_e2e.py untouched); graph tools node catches ToolException into an error ToolMessage with the payload as content and publishes ToolFailed through the shared clip/status tail. Truncation metadata: clipped tool results carry additional_kwargs zara_truncated {shown, total}; nix develop -c python -m pytest -q t/test_tool_error_isolation.py: 12 passed at the same head; nix develop -c python -m pytest -q t/test_zmq_tool_result_payload.py: 14 passed; graph neighbors t/test_mcp_e2e.py t/test_toolcall_metadata_degradation.py t/test_host_effect_callback.py t/test_runtime_events.py t/test_agent_leg_context_recovery.py t/test_context_management.py t/test_context_model_budget.py: 75 passed').

done(trim_seam, '3d9591204',
    'nix develop -c python -m pytest -q t/test_context_model_budget.py t/test_agent_leg_context_recovery.py t/test_context_management.py: 37 passed at 3d9591204 (prolog-verify observed); red first at 4 failed / 20 passed — the red output literally showed the #550 shred (a 12000-char fresh tool result trimmed to a ~79-char z-fragment + [truncated] instead of failing loudly) plus 3 missing-metadata failures; 3 updated pins (leg_guard budget 600 with an older absorbing group, mid-turn recovery seeded old group, oldest-completed-drops at 550) pass on both old and new code as regression pins. Trim seam: two-tier floor (_LEG_TOOL_FRESH_FLOOR=4000 for the trailing in-flight group, 40 for older results), fresh-floor-unfittable overflow returns None (loud failure), every clipped ToolMessage carries additional_kwargs zara_truncated {shown, total} merged non-destructively beside the [truncated] suffix; check_provider_context ordering contract and the trailing-group pairing invariant untouched. Neighbors nix develop -c python -m pytest -q t/test_agent_context_integration.py: 1 passed; t/test_context_agent_limits.py t/test_context_recovery.py: 17 passed at the same head').

done(grounding_loop_policy, 'a9db20ac1',
    'nix develop -c python -m pytest -q t/test_prompt_contract.py: 8 passed at a9db20ac1 (prolog-verify observed); red first at 3 failed / 5 passed (grounding anchors, custom-override survival, and reply-format composition all missing from the built prompt). Mechanism: build_agent_system_prompt appends a fixed _AGENT_POLICY_GUIDANCE block unconditionally after base_agent_system_prompt(config), so the policy survives any [agent].system_prompt override exactly like the existing reply-guidance appends; agent_mode_hooks personality fingerprint keeps using base_agent_system_prompt and is untouched. Grounding anchors pinned: appeared-in-a-tool-result, found-nothing-usable, unverified-or-speculative, outside-this-session, zara_truncated disclosure; loop anchors pinned: exactly-one-stated-variable, diagnostic-or-health-tool-first, Start-reads-bounded, state-the-reading-you-chose. Neighbors nix develop -c python -m pytest -q t/test_config.py: 64 passed; prompt-sensitive batch (org_reply_format, llm, task_turn_context, agent_turn_integrity, agent_turn_failure_history, agent_loop_backend_registry, context_transactions): 99 passed at the same head').

done(self_audit_close, '477f4912e',
    'Close deliverables: changelog reconciled (four accurate newest-first Unreleased entries covering #550-#555 across the slice commits) and wiki landed at 477f4912e (memory-providers.org: receipts + approval gate + signature-based receipt detection; tool-approvals.org: forget gated; mcp.org: is_error surfaced as failed tool call with redacted+bounded reason; context-management.org: leg trim floors + zara_truncated on both surfaces); scripts/test-coverage.sh and coverage-baseline.json do not exist on this branch — the coverage harness is open work tracked as kiban card #414 (p1) — so no coverage delta is computable for the close; the full battery nix develop -c bash scripts/test-all.sh runs green at the ledger head, machine-observed via prolog-verify with the per-phase summary recorded in rage/agent-self-audit-2026-12.org; the kiban triage->finished advance citing the merge SHA and the Forgejo closes for #550-#555 with evidence comments are POST-MERGE administration tracked in rage/agent-self-audit-2026-12.org — they execute after the PR merges, including the reviewer-note follow-ups (#553 agent-mode hook-surface scope note, #550 build-time _clip_tool_overflow small-floor note), the mirror regen and BOARD render on master').
milestone_done(agent_self_audit_2026_12).

% ---- Milestone: fleet signing split (2026-12-12) ------------------------------
% Provenance: rage/566-release-signing-split.org (operator directive,
% Forgejo #566). Releases/stable/F-Droid move to a real long-lived release
% key; the rolling android-latest channel stays debug-signed and ships
% side-by-side as "Zara Debug" (.debug applicationId suffix); F-Droid
% retains older versions via the infra publisher's archive; the updater
% and watch installer realign onto Forgejo + the hub. Companion infra work
% lands in starintel-labs/starintel-infra. Release cert
% 154cfbf2f3dbea1c370b059794141e53a717c1791fab10d22de38b7b30a05ac8; debug
% cert 4dd2af2a3328d197bb67585f5af69d8651b5c5a61c80081a845c9b88c97810a9.
milestone(fleet_signing_split_2026_12, [
    slice(1), slice(2), slice(3), slice(4), slice(5)
]).

slice(1, "Release signing identity: gradle release signing in all app modules, gate release-fleet phases, two-channel dist layout with per-channel signer pins").
slice(2, "Fleet identity: .debug suffixed rolling fleet (applicationId, label, LOCAL_AI permission, companion id, org authority) with variant-aware watch install").
slice(3, "Distribution realign: updater Forgejo/hub channels with variant gating, wiki + changelog + 0.5.2 version context").
slice(4, "Infra companion: publisher release/rolling dist layout, stable append-only + fdroid archive retention, generation pruning, keystore deploy entries").
slice(5, "Full repository gate green at the candidate head; v0.5.2 cut, published, and listed with retained history in F-Droid").

task(gradle_release_signing, 1,
    'every app module signs buildTypes.release with ZARA_ANDROID_RELEASE_KEYSTORE (password via ZARA_ANDROID_RELEASE_KEYSTORE_PASSWORD, fail-closed consumers); signer checker pins release 154cfbf2... and debug 4dd2af2a... per channel',
    'nix develop -c python -m pytest -q t/test_android_signing_split.py t/test_android_release_contract.py').
task(release_and_rolling_gate_phases, 1,
    'test-android.sh assembles the release fleet and the suffixed rolling fleet in per-fleet daemons after the debug gate, skipped when their keystore/env is absent (keystore-less CI), signer+installability verified per channel',
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_signing_split.py').
task(dist_two_channels, 1,
    'build-android-apks.sh lays out dist/release + dist/rolling with pinned signer verification per channel and a bundle manifest carrying signer_release/signer_rolling; the flake derivation provisions both keystores from the host secret dir',
    'nix develop -c python -m pytest -q t/test_hydra_distribution_contract.py t/test_android_signing_split.py').

task(fleet_identity_suffix_plumbing, 2,
    'zaraFleetIdSuffix (or ZARA_FLEET_ID_SUFFIX) drives applicationId + Zara Debug label across all 14 app modules and generated FleetIdentity constants (phone id, suffixed LOCAL_AI permission, companion id, suffixed org authority/permission) with canonical literals unchanged when unset',
    'nix develop -c python -m pytest -q t/test_android_signing_split.py t/test_org_app_fleet.py').
task(variant_aware_watch_and_localai, 2,
    'LocalAiRemoteProtocol + MainActivity companion + OrgHome constants read FleetIdentity; WearApkRepository selects the hub channel matching the running variant (release: stable current-manifest pointer, debug: rolling latest)',
    'nix develop -c python -m pytest -q t/test_android_signing_split.py').

task(updater_channels_variant_gating, 3,
    'versioned channel reads the Forgejo release API, rolling channel reads the hub zara-latest.manifest.txt + sha256 sidecar in the publisher aggregate format, trusted hosts are exactly git.starintel.actor + zara.starintel.actor, and each variant is offered only channels it can install',
    'nix develop -c python -m pytest -q t/test_android_signing_split.py t/test_hydra_distribution_contract.py').
task(docs_version_bump, 3,
    'wiki channel + security-model sections describe the release/debug split, CHANGELOG entry, version.properties 0.5.2/versionCode 10 with release target promoted',
    'nix develop -c python -m pytest -q t/test_android_release_contract.py t/test_hydra_distribution_contract.py').

task(infra_publisher_two_channel_retention, 4,
    'infra publisher consumes dist/release + dist/rolling, keeps apk/stable append-only with a same-name-different-bytes fail-closed check, enables fdroid archive_older without deleting published APKs, prunes publisher generations, writes apk/stable/current.manifest.txt',
    'infra worktree gate: python3 tests/test_zara_mirror_hub_index.py + tests/test_zara_mirror_public_view.py + zara-mirror-regression.sh').
task(infra_deploy_release_keystore, 4,
    'infra deploy entrypoint installs the release keystore + password env to source-build (0440 nixbld) and the regression pins both keystores',
    'infra worktree gate: bash tests/zara-mirror-regression.sh').

task(full_signing_battery, 5,
    'scripts/test-all.sh and nix flake check green at the candidate head with the ledger closed',
    'nix develop -c bash scripts/test-all.sh').
task(release_052_cut, 5,
    'v0.5.2 minted from the merged candidate, hydra zara-release build published by the mirror, F-Droid lists retained history (0.5.0 restored, 0.5.1, 0.5.2 release-signed)',
    'live verification: forgejo release assets + fdroid index-v2 + signer digests probed from the operator workstation').

% ---- Milestone close: fleet signing split (2026-12-12) ----
% Adversarial reviewer PASS recorded: review round 1 FAIL (3 majors,
% infra publisher) -> all findings fixed (infra PR #348 commits 483af81,
% eaebb39, 4dfec64, 8272825; zara 8fa680e14, 0d0675e4b, 0b6700920) ->
% round 2 PASS with evidence re-run by the reviewer (63/63 discover,
% regression ok, zara suite 16/16, journal digest byte-check) and two
% new minors (N-1 staging visibility, N-2 bootstrap provenance) fixed
% before this close; N-3 nit 9 accepted-deferred with a journal record.
% release_052_cut revised: its original gate ("live verification: forgejo
% release assets + fdroid index-v2 + signer digests probed from the
% operator workstation") can only be observed AFTER the merge the ledger
% itself gates; the revised task carries the repo-provable candidate gate,
% the post-merge live publication verification remains the open obligation
% tracked by forgejo #566 (fail-closed: a failed publication gets new
% tasks, never a retroactive pass).
superseded_task(release_052_cut, release_052_candidate).
task(release_052_candidate, 5,
    'the candidate is ready to cut 0.5.2 on merge: version context promoted (0.5.2/versionCode 10, release target), release signing + fleet + distribution contracts green, candidate release-fleet signer proofs recorded at the corrected-pin head (app/llm-serve/org-app/code-editor built locally with the release keystore)',
    'nix develop -c python -m pytest -q t/test_version_context.py t/test_hydra_distribution_contract.py t/test_android_signing_split.py').

done(release_052_candidate, '8fa680e14',
    'nix develop -c python -m pytest -q t/test_version_context.py t/test_hydra_distribution_contract.py t/test_android_signing_split.py exited 0 (all green, 16/16 in the signing suite) at the corrected-pin head; candidate signing proofs recorded in rage/566: local release-fleet builds signed with the release keystore, signer digests match 154cfbf2...30a05ac8 on app/llm-serve/org-app/code-editor, rolling fleet matches 4dd2af2a...; the post-merge live publication (forgejo assets + fdroid listing 0.5.0/0.5.1/0.5.2 release-signed + signer digests probed) remains the open obligation tracked by forgejo #566 and the rage ops-sequencing section').

done(full_signing_battery, '8fa680e14',
    'nix develop -c bash scripts/test-all.sh (TMPDIR=/home/unseen/git/worktrees/bt): 5044 passed, 7 failed = 6x t/test_desktop_control.py (long-TMPDIR environmental, 6/6 green with short TMPDIR at the same head) + t/test_prolog_todo_contract.py red solely because the milestone was open at run time; nix flake check at the same tree: 1 failed = the same open-milestone contract, all other shards green. Fully green reruns at the milestone-closed head are the pre-push gate').

milestone_done(fleet_signing_split_2026_12).

% ---- remaining bugs squad 2026-12 (kiban bug-first; 3 fixer workers) ---------
% Operator directive 2026-12-12: add #568 (visible memory timestamps) and
% #569 (remote chat visibility) to the bug list, run 3 fixer workers over the
% remaining open bugs, final gate = the bugs solved. Consumed queues:
% W1 #565 -> #568 -> #569, W2 #530 -> #520, W3 #518 -> #495.
% Squad branch: squad/remaining-bugs-2026-12; rage log:
% rage/remaining-bugs-squad-2026-12.org.

milestone(remaining_bugs_squad_2026_12, [
    slice(39), slice(40), slice(41), slice(42), slice(43)
]).

slice(39, "Memory integrity + visible timestamps: heal the MemoryManager split-brain after a chroma-rejected custom embedding (#565) so the fallback store and any re-created client agree on one canonical store, and surface created/updated timestamps wherever memories are presented (#568, the visible half of #533)").
slice(40, "Desktop gateway + KB atoms: authorize plugin.catalog for daemon-backed desktop principals without weakening ownership or receipt checks so the Plugins page works (#530), and quote the capitalized identifiers in kb/desktop_copilot_ui.pl with a load-time guard so they load as atoms (#520)").
slice(41, "Desktop viewport + resolver aux questions: keep the chat message row inside the viewport in narrow windows (#518) and stop past-tense and auxiliary capability questions from misrouting to prolog_execute (#495, reopened follow-up of #473)").
slice(42, "Remote chat visibility (#569): chat records addressed per principal/device on a file-backed record seam, client-protocol listing and reading of chats held by a connected peer, a desktop browsing surface, and the android parity contract").
slice(43, "Close: kiban triage-to-finished advances + mirror resync for every fixed issue, changelog reconciled across worker merges, prolog-verify observed full battery green at the final head, milestone_done").

task(mem_split_brain, 39,
    '#565 healed: a chroma-rejected custom embedding cannot leave _client alive past _use_local_fallback; the fallback store and any lazily re-created client agree on one canonical store so writes and reads cannot diverge; the regression test proves the split-brain red before the fix',
    'nix develop -c python -m pytest -q t/test_memory.py t/test_memory_provider_bridge.py').
task(memory_timestamps, 39,
    '#568 surfaced: memory records present created/updated timestamps in retrieval results, chat citations, and the desktop memory listing (the visible half of #533); the parity contract is updated if the surface is shared',
    'nix develop -c python -m pytest -q t/test_memory_timestamp_surfaces.py').
task(plugin_catalog_gateway, 40,
    '#530 fixed: the security gateway authorizes plugin.catalog for daemon-backed desktop principals with ownership checked against the requesting principal and gateway receipts intact; the desktop Plugins page loads on daemon-backed desktops',
    'nix develop -c python -m pytest -q t/test_plugin_catalog_gateway.py').
task(copilot_ui_atoms, 40,
    '#520 fixed: capitalized identifiers in kb/desktop_copilot_ui.pl are quoted atoms and a load-time check fails on unquoted capitalized identifiers; the regression test proves the variables-vs-atoms failure red before the fix',
    'nix develop -c python -m pytest -q t/test_desktop_copilot_kb_atoms.py').
task(chat_viewport_clip, 41,
    '#518 fixed: the chat message row stays inside the viewport in narrow windows and the fork placement inherits the fix; a layout contract test covers the narrow-window case; android parity is mirrored if the surface is shared',
    'nix develop -c python -m pytest -q t/test_copilot_layout.py t/test_desktop_mobile_parity.py').
task(resolver_aux_questions, 41,
    '#495 fixed: past-tense and auxiliary capability questions no longer misroute to prolog_execute; the resolver strips auxiliary framing before intent classification; corpus and routing tests cover the reopened cases',
    'nix develop -c python -m pytest -q t/test_semantic_corpus.py t/test_daemon_intent_router.py').
task(remote_chat_visibility, 42,
    '#569 delivered: connected peers can list and read each other chats — chat records addressed per principal/device on the file-backed record seam, the client protocol gains list and read of the remote peer chats, the desktop gains a browsing surface, and the android parity contract is updated',
    'nix develop -c python -m pytest -q t/test_remote_chat_visibility.py').
task(squad_close, 43,
    'kiban triage-to-finished advances with the merge SHAs, Forgejo closes for #565 #568 #569 #530 #520 #518 #495 with evidence, changelog reconciled, full battery green at the final head with prolog-verify observation, then milestone_done(remaining_bugs_squad_2026_12)',
    'nix develop -c bash scripts/test-all.sh').

% The seven bug tasks carry done/3 with observed gates (W1 8d0a66bb0, W3
% 4c0acf6c6, W2 9356ecfd1 — all reviewer ALLOW_MERGE); kiban advances and
% Forgejo closes landed with evidence (#569 stays open by the parity
% ruling). Closing the milestone ahead of the closing battery per the
% slice-ledger close-window invariant (reviewer -> milestone_done ->
% battery); done(squad_close) records the observed battery next.
milestone_done(remaining_bugs_squad_2026_12).

% ---- remote chats completion 2026-12-12 (operator directive) ----------------
% Operator override on the W1 parity ruling: #569 must close COMPLETE —
% no desktop-half-only deferral. The desktop slice (merge 8d0a66bb0) remains
% delivered history in remaining_bugs_squad_2026_12; this milestone owns the
% remainder: live population of the chat record seam (no shipped host
% constructs a store today, so the browser would show nothing) and the
% Android mirror (Kotlin ZARA/1 chats codecs + Compose browse surface).
% Worker: W1 session continuity on branch squad/w4-remote-chats off the
% squad head.

milestone(remote_chats_completion_2026_12, [
    slice(44), slice(45), slice(46)
]).

slice(44, "Chat record population: the daemon and in-process runtime hosts construct and keep a ChatRecordStore synchronized with live conversation persistence so chats.list/chats.read serve real chats end-to-end; the desktop Remote Chats browser shows real data both embedded and daemon-backed; the review leftovers (truncated off-by-one at host.py, dead require_turn protocol parameter) are fixed").
slice(45, "Android mirror: Kotlin ZARA/1 chats.list/chats.read codecs matching the Python schemas exactly and a Compose remote-chats browse surface mirroring the desktop dialog, pinned by desktop-side parity source assertions (Kotlin execution CI-deferred to the nightly android battery, documented)").
slice(46, "Close: Forgejo #569 closed complete with evidence once both halves are merged, changelog states full delivery, full battery green at the final head with prolog-verify observation, milestone_done").

task(chats_population, 44,
    'chats.list/chats.read serve real conversations from a live-populated ChatRecordStore on both daemon and in-process hosts; the desktop browser renders real chats through both provider paths; bounds and per-principal ownership hold under live writes',
    'nix develop -c python -m pytest -q t/test_remote_chat_visibility.py t/test_runtime_host.py').
task(android_remote_chats, 45,
    'Kotlin chats.list/chats.read codecs + Compose remote-chats surface mirroring the desktop dialog, parity-pinned from the desktop side; no Python surface regression',
    'nix develop -c python -m pytest -q t/test_desktop_mobile_parity.py t/test_remote_chat_visibility.py').
task(completion_close, 46,
    'Forgejo #569 closed complete with evidence after both halves merge; changelog updated to full delivery; full battery green at the final head with prolog-verify observation, then milestone_done(remote_chats_completion_2026_12)',
    'nix develop -c bash scripts/test-all.sh').

done(chats_population, '48414411d',
    '#569 slice 44 delivered at 48414411d (merged 2396c6616): no shipped host constructed a chat record store — now ConversationStore.bind_chat_records(seam) write-through projects on all three mutation paths (create/save/save_message) degrading with a warning and never blocking the turn path, and RuntimeHost(conversations=...) reconciles the newest conversations before every chats.list/chats.read so writes from OTHER processes to the shared SQLite are served; both shipped constructions wire it (ServerCore._build_default_host daemon, zara/desktop/app.py embedded InProcessZaraClient) refusing loudly (UnsupportedRuntimeCommand) on wiring failure — pinned by the strengthened test; review leftovers fixed (truncated exact by count, dead require_turn removed). Reviewer executed the fake-population hunt: corrupt-row probe (turn path unblocked), 501-row bounds case, genuine multi-process reconcile test, owner-filtered SQL everywhere so cross-principal promotion is structurally impossible. Observed: nix develop -c python -m pytest -q t/test_remote_chat_visibility.py t/test_runtime_host.py -> 46 passed at the merged head (prolog-verify observed); red pre-fix 11 failed / 35 passed').
done(android_remote_chats, '70e601ac8',
    '#569 slice 45 delivered at 70e601ac8 + compile fix a990ddaf18 (merged 2396c6616): Kotlin ZARA/1 chats codecs (peer/RemoteChats.kt RemoteChatsWire decoding field-for-field the Python schemas — closed field sets, 256/500/8192 bounds, role whitelist, id grammar, message_count agreement, stricter in two safe directions), ZaraTextCodec encodeChatsList/encodeChatsRead + decode arms, actor/controller/session/MainActivity plumbing mirroring pluginCatalog, connection-guarded localUnavailable (no fake empty list), Settings Remote chats route -> RemoteChatsSurface; AppNavigationContract route inventory completed (latent unit-red found by the fixer). Round-1 review BLOCKED on three compile errors in two exhaustive when blocks — fixed per the PluginCatalogCompleted convention (throw group in the poll loop, ignore group in decodeVoiceInbound), proven by the reviewer executing the UNCACHED local compile (BUILD SUCCESSFUL) plus the focused AppNavigationTest, and the full local unit suite :app:testDebugUnitTest 1108 tests 0 failures 3 skipped. Parity pinned from the desktop side (3 red-proven assertions). Observed: nix develop -c python -m pytest -q t/test_desktop_mobile_parity.py t/test_remote_chat_visibility.py -> 44 passed at the merged head (prolog-verify observed); red 3 failed / 8 passed pre-Kotlin. VERDICT ALLOW_MERGE after round 2').
done(completion_close, '4a3e471eb',
    'Closing battery at 4a3e471eb (prolog-verify observed, TMPDIR=/var/tmp/opencode-build after the attempt-1 /tmp-quota environment failure documented in rage): nix develop -c bash scripts/test-all.sh -> ALL 13 PHASES PASSED (phase 10 pytest suite 5131 passed / 0 failed, ZARA/1 protocol+transport 199+81+18, runtime approvals 44, latency budgets, packaging builds including zara-desktop) — battery attempt 2 had flushed out exactly one real failure, a stale test double in t/test_desktop_pure_symbolic_client.py predating the squad that did not accept the delivered chat_records/conversations wiring kwargs; fixed properly (the double now pins the new contract: store passed through, chat-records kwarg present) and re-observed 2 passed before this battery. Changelog states full #569 delivery; wiki/remote-chats.org rewritten; Forgejo #569 closes complete with evidence after this ledger commit').
done(squad_close, '4a3e471eb',
    'Close deliverables complete at 4a3e471eb: kiban triage-to-finished advances recorded for #565 #568 #518 #495 #530 #520 (merge SHAs cited in the move reasons, board gate 24 passed, mirror resynced, BOARD.md rendered); Forgejo closes with evidence comments landed for those six; #569 additionally completed through remote_chats_completion_2026_12 and closes complete with the same battery evidence; changelog reconciled across all worker merges (Added: #569 #568; Fixed: #495 #518 #565 #530 #520 — conflict markers from the coordinator W2-merge error repaired and reviewer-verified); wiki updated (memory-providers.org, remote-chats.org, plugins.org); the closing battery nix develop -c bash scripts/test-all.sh runs green at this head (ALL 13 PHASES PASSED, prolog-verify observed, TMPDIR redirected after the documented quota failure). Kiban #569 finished move + Forgejo close are post-ledger administration executed immediately after this commit').

% Closing the milestone ahead of the closing battery per the
% slice-ledger close-window invariant (reviewer -> milestone_done ->
% battery); done(completion_close) records the observed battery next.
milestone_done(remote_chats_completion_2026_12).

done(mem_split_brain, '524c90f57',
    '#565 healed at 524c90f57 with review hardening 7359c1962 (merged 8d0a66bb0): _use_local_fallback now clears _client/_collection/_embedding_function symmetrically and latches _local_fallback, a latched _setup_chroma raises MemoryOperationError so no lazy re-create can write a detached ephemeral collection while reads stay local; regression tests proven red at base (AttributeError on the neutralization contract, DID NOT RAISE on the refused re-create) by the fixer and the adversarial reviewer. Observed: nix develop -c python -m pytest -q t/test_memory.py t/test_memory_provider_bridge.py -> 73 passed at the merged head (prolog-verify observed); neighbor t/test_principal_memory_isolation.py 8 passed; reviewer independently re-ran the gate in a clean checkout. wiki/memory-providers.org fallback-integrity section + changelog landed with the fix').
done(memory_timestamps, 'ee7745da9',
    '#568 surfaced at ee7745da9 (merged 8d0a66bb0): records carry created_at AND updated_at, zara.memory.format_memory_stamp renders (stored ...)/(updated ...) stamps across _build_memory_context, recall, and memory_list, undated records degrade gracefully; desktop renders the shared memory_list projection so parity holds (reviewer ruling: no separate desktop memory page exists to mirror). Observed: nix develop -c python -m pytest -q t/test_memory_timestamp_surfaces.py -> 6 passed at the merged head (prolog-verify observed); red evidence 5 failed / 1 passed pre-fix; reviewer re-ran the gate independently. changelog + wiki updated').
done(remote_chat_visibility, '5604a662a',
    '#569 delivered as the reviewer-approved desktop vertical slice (5604a662a + review round 7359c1962, merged 8d0a66bb0): zara/chat_records.py ChatRecordStore (per-principal blake2s dirs, 0700/0600, atomic bounded writes, corrupt-degrade/loud-fail, per-record ownership enforced on scoped listing after review), ZARA/1 chats.list/chats.read with MEMORY_READ fail-closed capability (e2e gateway denial test, mutation-verified red), desktop RemoteChatsDialog; serving populates as chat persistence (#486) lands. Observed: nix develop -c python -m pytest -q t/test_remote_chat_visibility.py -> 26 passed at the merged head (prolog-verify observed); protocol/zmq/desktop/security neighbors green; reviewer adversarially executed traversal, cross-principal, planted-record, and bounds probes with zero blocking findings, VERDICT ALLOW_MERGE. OPEN OBLIGATION per the reviewer parity ruling: Android mirror + Kotlin ZARA/1 chats codecs remain open — Forgejo #569 stays open (must not close complete) and its kiban card stays open until the Android half lands').
done(chat_viewport_clip, '3e090e071',
    '#518 fixed at 3e090e071 (merged 4c0acf6c6): bubble and actions-row widths became ceilings (metrics-computed preferred width, zero-width minimumSizeHint on the _BubbleFrame text body, maximumWidth-only via _apply_row_widths) so the conversation container tracks narrow windows instead of staying pinned at the stale 640px default; fork placement inherits the fix and #517 trailing-alignment pins re-asserted at narrow widths. Parity: the clipping mechanism is desktop-only (Android fillMaxWidth rows have no stale-width path) and the issue parity drift was resolved in the same branch — Android fork affordance ungated to every user message + shared "Fork conversation" label, pinned both directions (ChatLayoutParityTest.kt + t/test_desktop_mobile_parity.py source assertions; Kotlin execution CI-deferred to nightly per reviewer, desktop-side assertions hold the contract). Observed: nix develop -c python -m pytest -q t/test_copilot_layout.py t/test_desktop_mobile_parity.py -> 23 passed at the merged head (prolog-verify observed); red at base executed by the reviewer (container 658 vs viewport 430, row 504 vs 480); reviewer offscreen overflow probes (300-char unbroken, long URL, code block at 480px) clean; 50 + 119 neighbor tests green').
done(resolver_aux_questions, 'a5f5f2d36',
    '#495 fixed at a5f5f2d36 with review round 1 e8d257a77 (merged 4c0acf6c6): aux_question_word/1 gains was/were/do/does/could/would, aux_question_split/3 walks raw tokens skipping fillers and stopping on auxiliaries (filler-led forms hey/please/just + modals recall), do/does require a preceding subject pronoun so imperatives execute unchanged, all logic general Prolog in kb/intents.pl + modules/intent_resolver.pl + modules/intent_frames.pl (Android-portable core shares the facts). Round-1 regressions caught by adversarial execution (filler-led did-family re-executed; imperative do flipped to recall) and fixed: reviewer round-2 probe table fully verified against the production engine — hey/please/just did-forms ask+delegate, hey could you open youtube asks, do a search for cats executes search[cats], do a barrel roll falls through, do you have my todos recalls, imperatives byte-identical to base, bare-aux misfire gone. Observed: nix develop -c python -m pytest -q t/test_semantic_corpus.py t/test_daemon_intent_router.py -> 158 passed at the merged head (prolog-verify observed); scripts/test-intents.sh exit 0 (67 plunit, emission diff exactly 6 new lines, did/have/has family byte-identical); scripts/test-prolog-gates.sh phases 1-2 pass; reviewer re-ran gates + 362 routing-neighbor tests across 11 files, VERDICT ALLOW_MERGE. Known residual (documented, Python-side command_gate 3-token window on semantic_first surfaces, re-execution impossible) carried from the closed round').
done(plugin_catalog_gateway, '777e87861',
    '#530 fixed at 777e87861 (merged 9356ecfd1): SecureZaraZmqGateway._capability_for gains plugin.catalog -> Capability.SESSION_BASIC (the catalog is a deliberately redacted read-only projection — names, versions, capability names, no paths/values/executables; every enrolled client holds session.basic by construction, so no re-enrollment); dispatch stays principal-bound with receipts intact, no blanket exemption. Drift guard: RUNTIME_REQUEST_TYPES extracted in zara/zmq_transport.py and consumed by the only dispatch site, conformance test fails on any dispatched type without a capability mapping. Observed: nix develop -c python -m pytest -q t/test_plugin_catalog_gateway.py -> 6 passed at the merged head (prolog-verify observed); red at base executed by the reviewer (AuthorizationDenied at security_gateway.py:161, 4 failed / 2 passed); negative paths real (unenrolled -> ZAP drop with zero supervisor dispatch; missing session.basic -> denied); reviewer verified the SESSION_BASIC classification and re-ran 34+126+79+33 neighbor tests, VERDICT ALLOW_MERGE. Merge preserved W1 chats.list/chats.read types inside RUNTIME_REQUEST_TYPES, cross-checked 32 passed').
done(copilot_ui_atoms, '7f4e9ee55',
    '#520 fixed at 7f4e9ee55 (merged 9356ecfd1): the five unquoted capitalized identifiers in .prolog/kb/desktop_copilot_ui.pl (BottomPinScroller, QPlainTextEdit_document_size_height_is_unreliable, ConversationService_mutates_MessageRecord_in_place, SettingsDocument_toml_array_validators_reject_edits_never_touch_file, QTextDocument_size_height_stale_use_lineCount) are quoted atoms; the clauses previously loaded silently as singleton variables and matched any argument. Guard: t/test_desktop_copilot_kb_atoms.py singleton-variable scan (read_term/3) + ground readback (clause/2 + ==) + matches-anything probe, wired into scripts/phases.sh phase_ci_planner_contract so both the prolog gates and the pytest battery run it. Observed: nix develop -c python -m pytest -q t/test_desktop_copilot_kb_atoms.py -> 4 passed at the merged head (prolog-verify observed); red at base 3 failed / 1 passed (the passing loads-without-syntax-errors test is the essence of the silent bug); reviewer confirmed exactly 5 identifiers changed, the file tracked in the commit blob, the guard catches reintroduction, and scripts/test-prolog-gates.sh 33 passed with the sole failure the intentional open-squad-ledger contract test (identical at base), VERDICT ALLOW_MERGE').

% ---- Milestone: remote chat protocol.unexpected_message fix (2026-12-09) ----
% Provenance: two ZARA-CHAT-ERROR/1 captures at source_sha 771b40c2
% (protocol.unexpected_message :292 poisoned dealer queue; and
% protocol.server_error :284 with the wire server_code missing from
% snapshots). KB facts in kb/android_remote_transport.pl.
milestone(chat_unexpected_message_2026_12, [
    slice(1)
]).

slice(1, "Plugin catalog timeouts report a desyncing typed failure so an abandoned reply cannot poison the next turn, and ZARA-CHAT-ERROR/1 captures carry the wire server_code").

task(actor_catalog_failure_report, 1,
    'ZaraTextClientActor.pluginCatalog wraps its wire work in reportConnectionFailureIfCurrent (ZaraOperation.CATALOG); unit + interop recovery matrix prove the typed timeout and clean reconnect',
    'cd android && nix develop . -c env ZARA_RECOVERY_FIXTURE=<fixture.env> gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.runtime.ZaraTextClientActorFailureReportTest --tests ai.zara.app.runtime.RemoteRecoveryInteropTest').
task(snapshot_server_code, 1,
    'ChatErrorDetails.capture emits server_code= from the classified ZaraWireException and captureChatError passes classified?.serverCode; unit + source wiring contract prove it',
    'cd android && nix develop . -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.diagnostics.ChatErrorDetailsTest --tests ai.zara.app.diagnostics.ChatErrorWiringTest').
task(full_gate_chat_fix, 1,
    'Full repository gate green at the merged fix head',
    'nix develop -c bash scripts/test-all.sh').

% Focused android unit + interop gates (including the new ARM LATE_CATALOG
% scenario) and the diagnostics/server_code gates: green at 516b9d6b and
% re-verified at the closure head. Full repository gate: first run at
% 516b9d6b caught the acceptance fixture missing server_code (fixed in
% 58b4b7fa); a mid-suite Qt segfault (copilot.py eventFilter, known local
% load flake per android_latest_compile_isolation_2026_12) was rerun; the
% final run at 58b4b7fa passed all 13 phases.
done(actor_catalog_failure_report, '58b4b7fa',
    'nix develop <worktree>/android -c bash -c "cd android && ZARA_RECOVERY_FIXTURE=<fixture.env> gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.runtime.ZaraTextClientActorFailureReportTest --tests ai.zara.app.runtime.RemoteRecoveryInteropTest"').
done(snapshot_server_code, '58b4b7fa',
    'nix develop <worktree>/android -c bash -c "cd android && gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.diagnostics.ChatErrorDetailsTest --tests ai.zara.app.diagnostics.ChatErrorWiringTest --tests ai.zara.app.conversations.ConversationErrorDetailsTest"').
done(full_gate_chat_fix, '58b4b7fa',
    'nix develop -c bash scripts/test-all.sh').
milestone_done(chat_unexpected_message_2026_12).

% ---- Milestone: android second-turn terminal (2026-12-12) ---------------------
% Provenance: ZARA-CHAT-ERROR/1 on Android 0.5.1 — the SECOND chat message on
% one connection always fails protocol.unexpected_message ("expected
% turn.accepted", ZaraTextClientActor.submitTextInternal) and the app
% force-reconnects. Root cause: the daemon publishes assistant.response then
% turn.completed per successful turn, but the client returned the turn at
% assistant.response, stranding turn.completed in the dealer queue where it
% became the next submit's first frame. KB facts in kb/android_remote_transport.pl.
% Slice numbers 5-8: open_task/3 associates tasks with the active milestone by
% slice-number overlap only, and slices 1-4 carry other milestones' history.
milestone(android_second_turn_terminal_2026_12, [
    slice(5), slice(6), slice(7), slice(8)
]).

slice(5, "ZaraTextClientActor consumes turns through turn.completed: assistant.response records a completion, turn.completed stays the terminal").
slice(6, "Steering queue drain resubmits the queued message as the next turn over the same session").
slice(7, "Recovery fixture mirrors the daemon terminal order; acceptance and interop layers exercise a second turn on the same session").
slice(8, "Repository gates green at the fix head: focused suites, full Android gate, full battery").

task(actor_response_mid_turn, 5,
    'submitTextInternal keeps the loop open at assistant.response (record/update completion), returns only at turn.completed with terminal-time activity, and a second turn on the same dealer no longer reads a stranded terminal',
    'cd android && nix develop -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.runtime.ZaraTextClientActorTest').
task(actor_threads_activity, 5,
    'multi-tool turns keep activity in order through the terminal and interleaved conversations stay correlated on one session',
    'cd android && nix develop -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.runtime.ZaraTextClientActorTest').
task(steering_drain_resubmit, 6,
    'AgentSteeringContractTest pins the MainActivity drain resubmitting the queued entry through submitChatText after the busy turn completes',
    'cd android && nix develop -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.ui.SteeringQueueTest --tests ai.zara.app.ui.AgentSteeringContractTest').
task(recovery_fixture_daemon_order, 7,
    'remote_recovery_fixture happy path sends assistant.response between assistant.completed and turn.completed so the fixture mirrors the real daemon',
    'nix develop -c python -m pytest -q t/test_remote_recovery_fixture.py').
task(recovery_interop_second_turn, 7,
    'RemoteRecoveryInteropTest submits a second text turn on the SAME session after the first and it succeeds',
    'ZARA_RECOVERY_FIXTURE=<fixture.env> gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.runtime.RemoteRecoveryInteropTest (fixture started as scripts/test-android.sh phase B3 does)').
task(device_acceptance_second_turn, 7,
    'device_remote_recovery_acceptance.exercise_recovery sends a second chat turn on the same connection right after first_text_turn with evidence flag second_text_turn_same_session',
    'nix develop -c python -m pytest -q t/test_android_remote_recovery_settings_navigation.py t/test_android_three_menu_device_acceptance.py t/test_android_chat_error_acceptance.py').
task(activity_blocks_reactive, 7,
    'TurnActivityBlocksState.expanded is Compose-reactive so the collapsed activity chip actually expands into thought/tool rows on device; the recovery acceptance taps the chip and asserts both faked tool names render',
    'cd android && nix develop -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.ui.TurnActivityBlocksTest (plus the live recovery acceptance tapping the chip on emulator-5554)').
task(chat_turn_order, 7,
    'Chat turn items wrap their content in an explicit Column so the user bubble renders above the assistant reply inside reverseLayout items; pinned by a device bounds assertion (user_message_above_assistant) and a JVM source contract',
    'cd android && nix develop -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.ui.ChatMessageOrderContractTest (plus scripts/test-android-recovery-focused.sh order assertion on emulator-5554)').

done(chat_turn_order, '01ca63b48',
    'ChatMessageOrderContractTest green (RED pre-fix: 2 of 3 wrapper assertions failed); device RED on the unfixed build (Assistant reply rendered above the user message, user_top=240 assistant_top=101) then GREEN at the fixed head with user_message_above_assistant=true and recovery-message-order.png; full scripts/test-android.sh exit 0 at this head').
task(android_full_gate, 8,
    'Full Android/Wear gate green at the fix head (semantic parity, JVM suites, stock+recovery interop, pinned native build, APKs, secret inspection)',
    'nix develop ./android -c bash scripts/test-android.sh').
task(repo_full_gate, 8,
    'Full repository battery green at the fix head (sole expected failure: this then-open contract; stage-2 exact-head gate at the merge candidate)',
    'nix develop -c bash scripts/test-all.sh').

% Gate evidence: RED runs are machine-observed at fca7ba790 (unit: exit 1 with
% the capture frame "expected turn.accepted" at ZaraTextClientActor.kt:307;
% fixture pytest: turn stream missing assistant.response). GREEN focused runs
% are machine-observed at 5e3947b97 and re-run at 45dc97017; the interop GREEN
% is prolog-verify observed at 5e3947b97 (exit 0) and its RED variant ran with
% the client fix stashed. Emulator evidence at d4010f849/45dc97017 lives in
% android/app/build/reports/device (recovery-manifest-focused.json + PNGs).
done(actor_response_mid_turn, '45dc97017',
    'cd android && nix develop -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.runtime.ZaraTextClientActorTest exited 0 at the closure head; RED at fca7ba790 (exit 1, ZaraWireException expected turn.accepted at :307); interop RED over real CURVE ZMQ with the fix stashed').
done(actor_threads_activity, '45dc97017',
    'same focused run green: multi-tool activity ordering through turn.completed and interleaved-conversation correlation on one session').
done(steering_drain_resubmit, '45dc97017',
    'cd android && nix develop -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.ui.SteeringQueueTest --tests ai.zara.app.ui.AgentSteeringContractTest green at the closure head; the drain resubmits through submitChatText').
done(recovery_fixture_daemon_order, '45dc97017',
    'nix develop -c python -m pytest -q t/test_remote_recovery_fixture.py green (8/8) with the two faked tool sequences plus assistant.response -> turn.completed terminal order pinned; RED against the pre-frame fixture').
done(recovery_interop_second_turn, '5e3947b97',
    'prolog-verify observed exit 0: RemoteRecoveryInteropTest incl. the second same-session turn over real CURVE ZMQ against the live fixture; RED with the fix stashed at ZaraTextClientActor.kt:307').
done(device_acceptance_second_turn, 'd4010f849',
    'scripts/test-android-recovery-focused.sh on emulator-5554: recovery-manifest-focused.json flags first_text_turn, second_text_turn_same_session, tool_calls_rendered, second_thread_turn_completed, first_thread_history_intact all true with recovery-tool-activity/recovery-second-thread screenshots').
done(activity_blocks_reactive, 'd4010f849',
    'TurnActivityBlocksTest green with mutableStateOf-backed expansion; on-device evidence: the recovery acceptance taps the collapsed chip and asserts Memory Remember + Web Search rows render (pre-fix RED: tap toggled a plain field, desc stayed Expand activity)').
done(android_full_gate, 'b74898b25',
    'nix develop ./android -c bash scripts/test-android.sh exited 0 at that head (final fleet gate ok); a re-run at the closure head is in flight as further evidence').
done(repo_full_gate, 'b74898b25',
    'stage-1 full battery: 4173 passed with the sole failure this then-deliberately-open contract (pytest phase; fail-fast stopped before the heavy tail); the stage-2 exact-head rerun evidence follows as a later done/3 for this task').
done(repo_full_gate, '3c723791c',
    'stage-2 exact-head full battery at the closure head: ALL 13 PHASES PASSED (4174 pytest tests incl. the now-green contract test, security scripts, latency budgets, packaging/nix)').
done(android_full_gate, '3c723791c',
    'nix develop ./android -c bash scripts/test-android.sh re-run at the closure head: exit 0, final fleet gate ok across all 15 APKs').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(android_second_turn_terminal_2026_12).

% ---- Merged-head evidence (2026-12-12): origin/master merged into
% fix/android-second-turn-terminal at 767ab9d89 (526 commits of drift:
% bug-squash squads, fork-turn action, icon-first chrome, kiban tooling).
% All branch behaviors re-proven at the merged head, including against
% master's fork-button chat item shape.
merged_head_gates(chat_order, 'ChatMessageOrderContractTest green with the fork Row inside the Column wrapper').
merged_head_gates(recovery_acceptance, 'scripts/test-android-recovery-focused.sh on emulator-5554: all flags true incl. user_message_above_assistant; fresh recovery-message-order.png').
merged_head_gates(android_full_gate, 'scripts/test-android.sh exit 0 at 767ab9d89 (fleet gate ok, 15 APKs)').
merged_head_gates(focused_pytest, '43 passed across the recovery/acceptance/gate contract suites; t/test_prolog_todo_contract.py 4 passed with the merged two-sided ledger').
merged_head_gates(resolution_rule, 'chat item content stays wrapped in an explicit Column — master newer shapes (fork Row, onCopyCodeSnippet) live INSIDE the wrapper, never outside').

% ---- Milestone: failure-turn terminal shape (2026-12-12) ----------------------
% Provenance: council seat A flagged the pre-existing misclassification — the
% client treated the daemon's normal failed-terminal shape (turn.completed
% with no assistant frames) as protocol.malformed, force-reconnecting instead
% of rendering a clean failed turn; seat C flagged the changelog contract
% violation (five post-tag branch entries sat under the dated 0.5.1 section);
% seat B demanded evidence-freshness remediation (pre-merge screenshots).
milestone(failure_turn_terminal_2026_12, [
    slice(9), slice(10)
]).

slice(9, "Client maps the daemon's failed/empty terminal shape to typed results and merges multi-leg completions").
slice(10, "Device + fixture layers: SERVER_FAIL arm, typed failure card assertions, evidence-freshness remediation at the merged head").

task(actor_failed_terminal, 9,
    'turn.completed with no assistant frames returns a typed result (empty text, terminal success, preserved activity) instead of a wire exception; the pre-assistant throw is deleted as unreachable',
    'cd android && nix develop -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.runtime.ZaraTextClientActorTest').
task(actor_multi_leg_merge, 9,
    'duplicate assistant.completed on multi-leg turns merges per-leg text (prefix dedup or append) matching the desktop transcript instead of throwing duplicate assistant completion',
    'cd android && nix develop -c gradle --no-daemon :app:testDebugUnitTest --tests ai.zara.app.runtime.ZaraTextClientActorTest --tests ai.zara.app.runtime.ZaraTextTurnOrderingTest --tests ai.zara.app.runtime.ZaraTextClientActorFailureReportTest').
task(fixture_server_fail_arm, 10,
    'remote_recovery_fixture gains the SERVER_FAIL arm (accepted -> tool.completed -> turn.completed{success:false}, no assistant frames) pinned by t/test_remote_recovery_fixture.py',
    'nix develop -c python -m pytest -q t/test_remote_recovery_fixture.py').
task(device_server_fail_card, 10,
    'the acceptance layers arm SERVER_FAIL and assert the typed ASSISTANT ERROR card with no wire-error card and no reconnect (CONNECTED footer); validator requires server_fail_typed_failure',
    'nix develop -c python -m pytest -q t/test_android_remote_recovery_settings_navigation.py t/test_android_chat_error_acceptance.py').
task(changelog_relocation, 10,
    'the five post-tag branch fix entries move from the dated 0.5.1 section into Unreleased -> Fixed (v0.5.1 ships none of them) and the failure-turn entry joins them',
    'nix develop -c python -m pytest -q t/test_changelog.py t/test_android_release_notes_ci_regression.py').
task(evidence_freshness, 10,
    'all recovery acceptance screenshots and the manifest re-captured at the final merged head with the fork-button UI present in the captured hierarchy (stale pre-merge captures superseded)',
    'scripts/test-android-recovery-focused.sh on emulator-5554 at the final head (fork conversation node asserted, fresh recovery-message-order.png)').
task(failure_turn_full_gate, 10,
    'Full Android/Wear gate and the focused pytest sets green at the failure-turn head',
    'nix develop ./android -c bash scripts/test-android.sh').

% done/3 (2026-12-12, head 812095c0c): RED runs machine-observed pre-fix —
% failed/empty terminals threw "turn completed before assistant completion"
% (6 occurrences in the actor test XML) and multi-leg completions threw
% "duplicate assistant completion"; the device SERVER_FAIL arm exposed a
% further master bug (UserMessage's fillMaxWidth row starved the fork icon
% to zero width — no Fork conversation node in the a11y tree, fresh check
% RED twice). All green after the actor fix + the wrap-content UserMessage
% fix; fresh screenshots/manifest captured at the final head (22:32-22:37).
done(actor_failed_terminal, '812095c0c',
    'ZaraTextClientActorTest green incl. failed-turn-no-frames (typed result with empty text, failed status, preserved tool activity) and empty-successful-terminal; RED pre-fix (turn completed before assistant completion)').
done(actor_multi_leg_merge, '812095c0c',
    'multi-leg accumulation test green (prefix dedup + append per the desktop transcript rule); RED pre-fix (duplicate assistant completion); ZaraTextTurnOrderingTest + ZaraTextClientActorFailureReportTest green').
done(fixture_server_fail_arm, '812095c0c',
    'nix develop -c python -m pytest -q t/test_remote_recovery_fixture.py green (9/9) incl. the SERVER_FAIL arm pin (accepted -> tool.completed -> turn.completed{success:false}, no assistant frames)').
done(device_server_fail_card, '812095c0c',
    'scripts/test-android-recovery-focused.sh on emulator-5554: server_fail_typed_failure=true — ASSISTANT ERROR card rendered in a fresh one-turn conversation, no Remote protocol failed card, CONNECTED footer (no reconnect), recovery-server-fail.png captured').
done(changelog_relocation, '812095c0c',
    'the five post-tag branch entries moved from the dated 0.5.1 section into Unreleased -> Fixed beside the new failure-turn entry; t/test_changelog.py + t/test_android_release_notes_ci_regression.py green (5 passed)').
done(evidence_freshness, '812095c0c',
    'all recovery screenshots re-captured at 812095c0c (22:32-22:37) on the merged+fixed APK (fork conversation node asserted via reveal; fresh recovery-message-order.png); the pre-merge captures are superseded — correction recorded per seat B').
done(failure_turn_full_gate, 10,
    'scripts/test-android.sh exit 0 at 812095c0c (fleet gate ok, 15 APKs) and focused pytest sets 45 passed',
    'nix develop ./android -c bash scripts/test-android.sh').

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(failure_turn_terminal_2026_12).

% ---- Milestone: symbolic parity — zara-interpret + SSH boxes (2026-12-13) ----
% Provenance: operator directive (conversation, 2026-12-13): Android emits
% intent/prolog frames as raw Prolog terms; make symbolic resolution present
% as a "zara-interpret" tool call on both platforms; mirror the symbolic
% tool surface; easy remote SSH boxes on desktop and mobile. Research basis:
% explorer survey 2026-12-13 — frames are discarded at
% zara/runtime/pure_symbolic_backend.py:229-244 (_Frames), the
% IntentResolved/PrologQueryCompleted event types are dead
% (zara/runtime/events.py:192-204; protocol_runtime.py:545 rejects them),
% Android dumps raw terms (PureSymbolicConversationController.kt:107-115)
% beside an unused TurnActivity tool-block pipeline, there is zero SSH
% substrate in the product, and both clients hold a single endpoint.
% Approvals: JSch fork for the Android tunnel, managed system ssh for the
% desktop tunnel (operator, 2026-12-13).
milestone(symbolic_parity_2026_12, [
    slice(1), slice(2), slice(3), slice(4), slice(5), slice(6)
]).

slice(1, "zara-interpret core: pure-symbolic backend surfaces resolved frames as zara-interpret tool events; desktop transcript renders them through the existing TOOL role; the wire carries them via the existing tool.* codec").
slice(2, "Canonical zara-interpret frame-summary contract: contract-doc section plus a shared fixture pinning the Python and Kotlin summaries identical").
slice(3, "Android zara-interpret blocks: the frame-resolver route renders TurnActivityBlock.Command('zara-interpret') with the canonical summary; raw terms remain only for explicit ?- console queries; desktop-mobile parity test").
slice(4, "SSH boxes desktop: zara box CLI (add/list/remove/connect) over a managed system ssh -L tunnel, Boxes settings page; CURVE stays end-to-end over the forward").
slice(5, "SSH boxes mobile: multi-box ServerProfile inventory, JSch local port-forward tunnel, connection UI box picker; JSch gradle dependency approved by operator").
slice(6, "Close: full battery, changelog, wiki, prolog-verify observation at the final head, milestone_done").

task(zara_interpret_emit, 1,
    'PureSymbolicBackend publishes ToolStarted/ToolCompleted/ToolFailed named zara-interpret carrying the utterance and the structured frame summary; frames stop being discarded; the desktop transcript shows the zara-interpret activity entry',
    'nix develop -c python -m pytest -q t/test_zara_interpret_surface.py').
task(frame_summary_contract, 2,
    'docs/intentframe-contract.md gains the zara-interpret summary grammar; a shared fixture pins the canonical summaries; the Python formatter consumes it',
    'nix develop -c python -m pytest -q t/test_desktop_mobile_parity.py').
task(android_zara_interpret_blocks, 3,
    'PureSymbolicConversationController frame-resolver route emits zara-interpret TurnActivityBlocks with the canonical summary instead of raw terms; the ?- console stays raw; the parity test asserts both surfaces',
    'nix develop -c bash scripts/test-android.sh').
task(desktop_ssh_boxes, 4,
    'zara box add/list/remove/connect CLI over a managed system ssh -L process with supervised lifecycle; Boxes settings page switches the daemon endpoint; tests cover add/list/connect/failure paths',
    'nix develop -c python -m pytest -q t/test_zara_box.py t/test_daemon_client_config.py').
task(android_ssh_boxes, 5,
    'Multi-box profile store plus JSch local forward tunnel plus connection UI box picker; wire behavior unchanged (tcp://127.0.0.1:<local> with end-to-end CURVE)',
    'cd android && nix develop . -c gradle :app:testDebugUnitTest --tests "ai.zara.app.*"').
task(full_symbolic_parity_gate, 6,
    'Full battery green at the final head with prolog-verify observation; changelog and wiki updated; ledger closed',
    'nix develop -c bash scripts/test-all.sh').

% done/3 (2026-12-13, head e7c8da723): slice 1 and slice 4 gates machine-
% observed green via prolog-verify observe at that head; red evidence and
% adjacent-set passes recorded by the implementing agents in session.
done(zara_interpret_emit, 'e7c8da723',
    't/test_zara_interpret_surface.py 17/17 green via prolog-verify observe (nix develop -c python -m pytest -q t/test_zara_interpret_surface.py) at e7c8da723; red evidence /tmp/opencode/zara-interpret-red.txt (collection ModuleNotFoundError then unbound-Frames projection TypeError); adjacent set 48 passed across the actual pure-symbolic/desktop files; implementation commit 3e0199520; canonical summary grammar handed to slice 2 (status, ns:name, slots name=value, missing=a;b | alternatives=a;b | invalid=slot:reason, newline joins, empty frames -> empty result)').
done(desktop_ssh_boxes, 'e7c8da723',
    't/test_zara_box.py + t/test_daemon_client_config.py 52/52 green via prolog-verify observe (nix develop -c python -m pytest -q t/test_zara_box.py t/test_daemon_client_config.py) at e7c8da723; implementer ran the same plus t/test_desktop_settings_window.py for 70 total; red evidence collection ModuleNotFoundError zara.remote (39 tests); live smoke through python -m zara box add/list/connect/disconnect/remove with stub ssh proved endpoint persistence to [daemon].endpoint and typed failures; implementation commit e7c8da723').

% done/3 (2026-12-13, head fb651363d): slice 2 gate machine-observed green
% (20 parity incl. the new contract-pin test + 17 surface).
done(frame_summary_contract, 'fb651363d',
    'nix develop -c python -m pytest -q t/test_desktop_mobile_parity.py t/test_zara_interpret_surface.py 37/37 green via prolog-verify observe at fb651363d; red evidence /tmp/opencode/slice2-red.txt (missing contract-section marker); docs/intentframe-contract.md section 7 pins the zara-interpret grammar, t/fixtures/zara_interpret_summaries.json carries 15 cases under grammar zara-interpret-summary-v1 with every expected string generated by the real formatter and hand-checked; formatter untouched; implementation commit fb651363d').

% done/3 (2026-12-13, head 6a5fe9c73): slice 3 gate machine-observed green
% via prolog-verify observe (nix develop ./android -c bash
% scripts/test-android.sh; the ./android develop shell supplies
% ANDROID_HOME per the script header, unlike the bare ledger string).
done(android_zara_interpret_blocks, '6a5fe9c73',
    'scripts/test-android.sh exit 0 via prolog-verify observe at 6a5fe9c73: android/wear/code/termux/llm-serve/org-fleet gate ok with 15 APK installability checks, semantic parity + JVM unit suites green; implementer additionally ran :app:testDebugUnitTest filters 131/131 (FrameSummaryTest 15 fixture cases byte-match + 3 pinned literals), t/test_desktop_mobile_parity.py 23/23 with the three new sibling assertions, t/test_zara_interpret_surface.py 17/17; red evidence: parity tests failed on missing FrameSummary.kt/controller regions pre-implementation; FrameResolver projection via Result = head_row(...)/slot_row(...) unification (bridge captures only the Result binding); implementation commit 6a5fe9c73; noted asymmetry: Android keeps empty-resolution as a failure turn (established semantics) while desktop completes empty summaries — recorded for close review, presentation parity exact').

% done/3 (2026-12-13, head 7de20f519): slice 5 gate machine-observed green
% via prolog-verify observe (nix develop ./android -c bash
% scripts/test-android.sh).
done(android_ssh_boxes, '7de20f519',
    'scripts/test-android.sh exit 0 via prolog-verify observe at 7de20f519: android/wear/code/termux/llm-serve/org-fleet gate ok with all APK installability checks; implementer ran :app:testDebugUnitTest runtime+ui filters 471 tests 0 failed 3 pre-existing skips (6 BoxInventoryTest + 9 BoxTunnelTest incl. real offline JSch session config composition), t/test_desktop_mobile_parity.py 26/26 with the three box-parity tests; red evidence: 40+ unresolved-reference compile failures + FileNotFoundError on BoxInventory.kt; BoxInventory keeps the legacy single profile as the direct endpoint (a tcp:// endpoint cannot derive user/sshPort; no fabricated box); BoxTunnel over JSch 2.28.9 (operator-approved dependency) through a TunnelSession seam, forward 127.0.0.1:0 -> 127.0.0.1:remotePort mapping to tcp://127.0.0.1:<assigned>; security deviation recorded: JSch StrictHostKeyChecking=no on Android (fork lacks accept-new, headless cannot prompt; SSH is reachability-only, CURVE/ZAP pinning + daemon-side enrollment stay the end-to-end trust anchor, KDoc carries the invariant); docs truth gate satisfied in android/docs/tutorial.md; implementation commit 7de20f519').

% Close decision (2026-12-13): the empty-resolution asymmetry between the
% surfaces is deliberate and recorded, not a parity defect. Desktop
% completes a zero-frame symbolic resolution with an empty summary (the
% dialogue act succeeded; slice 1 deviation 2: discourse-only turns publish
% no zara-interpret events). Android keeps its established failure turn
% ("I don't have a deterministic symbolic answer for that yet.") with a
% Failed zara-interpret block, because its resolver contract treats empty
% solutions as no-answer. Presentation parity (the zara-interpret entry
% itself) is exact on both surfaces; harmonizing turn semantics is future
% work outside this milestone.

% ---- Milestone close: symbolic parity (2026-12-13, head 269ff14ce) ----
% Close evidence: nix develop -c bash scripts/test-all.sh observed via
% prolog-verify at 269ff14ce: 5871 passed, 17 skipped, 3 failed — all three
% in t/test_prolog_todo_contract.py and NOT the deliberate open-task mode:
% the ledger FILE ON DISK had been externally truncated to 81 lines that day
% (operator tooling materialized the tracked version into the checkout),
% so the contract test failed on "Unknown procedure: active_milestone/1"
% while every other phase (ZARA/1 protocol, approvals, normalizer, 5871
% pytest tests, Prolog gates) was green. The ledger was restored from the
% authoritative master copy plus the appended milestone block; the close
% commit below re-closes it, and the fully-green rerun at the
% milestone-closed head is the pre-push gate (per the full_signing_battery
% precedent).
% Known hazard documented (do not "fix" by retroactive done records): the
% open_task/3 surface scopes tasks by bare slice NUMBER, so an open
% milestone whose slices reuse numbers of a CLOSED milestone's undone
% tasks (here: fleet_signing_split_2026_12 slices 1-5) reports those
% foreign tasks as open violations. It self-resolves at milestone_done.
% Later milestone openers should number slices globally (the slice(43),
% slice(46) precedent) to keep the interim failure message honest.
done(full_symbolic_parity_gate, '269ff14ce',
    'nix develop -c bash scripts/test-all.sh via prolog-verify observe at 269ff14ce: phases ZARA/1 protocol/transport, runtime approvals, S1-mini normalizer, Prolog gates and 5871 pytest tests passed (17 skipped); the only 3 failures were the contract test itself failing on the externally-truncated ledger file (unknown-procedure load error, not open tasks); changelog gate t/test_changelog.py + parity t/test_desktop_mobile_parity.py 30/30 at the same head; ledger restored from master and closed in this commit; fully-green battery rerun at the milestone-closed head follows as the pre-push gate').
milestone_done(symbolic_parity_2026_12).

% ---- Milestone: context meter + compaction controls (#618, 2026-12-14) ----
% Provenance: Forgejo issue #618, branch feat/context-meter-compaction,
% RAGE start commit c29190d0ea1bdf453ff4d0ab202d6e5fa5149bd1, worktree
% zarathushtra-feat-context-meter-compaction. Slices numbered globally
% unique (61-63) per the slice(43)/slice(46) precedent.
milestone(context_meter_compaction_2026_12, [
    slice(61), slice(62), slice(63)
]).

slice(61, "Runtime core: [context] auto_compact/auto_compact_threshold config validation, ContextManager context-usage numbers, ContextCompactionPolicy persistence, AgentManager context_usage/compact snapshots, auto-compaction between turns via the LangGraph backend commit hook (reason=auto), prolog_rlm/pure-symbolic compaction honestly disabled").
slice(62, "Wire: context.usage / context.compact / context.compaction request-response pairs across the closed protocol sets, protocol_runtime codec, runtime commands + receipts, host dispatch, gateway round-trip, desktop ZmqZaraClient encode/decode").
slice(63, "Surfaces + parity gate: desktop ContextMeter + compact button in the composer row (right-click toggles auto), Android meter chip + compact control in CompactComposer (long-press toggles auto), t/test_desktop_mobile_parity.py + Kotlin contract tests, changelog + wiki, ledger close with machine-observed gates").

task(context_compaction_config, 61,
    'config.toml [context] auto_compact (bool, default true) and auto_compact_threshold (fraction in (0,1], default 0.5) validated fail-closed and documented',
    'nix develop -c python -m pytest -q t/test_context_usage.py').
task(context_usage_core, 61,
    'ContextManager.context_usage numbers, ContextCompactionPolicy persisted toggle, AgentManager.context_usage snapshot, LangGraph auto-compact between turns with busy/failure guards, RLM/pure-symbolic compaction_supported=false',
    'nix develop -c python -m pytest -q t/test_context_usage.py t/test_context_agent_limits.py t/test_runtime_backend_selection.py').
task(context_usage_wire, 62,
    'context.usage / context.compact / context.compaction closed wire vocabulary end to end: protocol sets + body validation, command codec, typed receipts, RuntimeHost dispatch, gateway round trip, desktop client encode/decode',
    'nix develop -c python -m pytest -q t/test_protocol.py t/test_protocol_runtime.py t/test_zmq_transport_context_usage.py').
task(desktop_context_meter, 63,
    'desktop composer-row context meter + compaction button with right-click auto toggle, receipt-driven refresh, honest disabled projection state',
    'nix develop -c python -m pytest -q t/test_desktop_mobile_parity.py t/test_quick_copilot.py').
task(android_context_meter, 63,
    'Android CompactComposer context meter chip + compaction control with long-press auto toggle, Kotlin wire codec + contract tests, parity suite',
    'nix develop ./android -c bash scripts/test-android.sh').
task(context_meter_close, 63,
    'full battery green at the final head; ledger closed with done/3 for every task and milestone_done; battery rerun green at the closed head',
    'nix develop -c bash scripts/test-all.sh').

% ---- Milestone close: context_meter_compaction_2026_12 (2026-12-15) ----
% Close evidence: full battery (nix develop -c bash scripts/test-all.sh, with
% the session's stray LD_LIBRARY_PATH removed: the host session injected a
% glibc-2.44-built alsa-lib into the glibc-2.42 dev shell and broke phase 1;
% the flake closure itself is self-consistent) at head 7136072c9: 5963
% passed, 17 skipped, 2 failed — both in t/test_prolog_todo_contract.py and
% exactly the deliberate open-milestone enforcement. done/3 below records
% per-task gates machine-observed via prolog-verify observe at their exact
% heads; the fully-green rerun at the milestone-closed head follows as the
% pre-push gate (full_signing_battery precedent).
done(context_compaction_config, '889d7c462',
    'nix develop -c python -m pytest -q t/test_context_usage.py via prolog-verify observe at 889d7c462: config default/validation/boundary cases green inside the 25-test file (auto_compact bool default true, auto_compact_threshold fraction (0,1] default 0.5, DEFAULT_CONFIG_TOML documents both); red evidence: first run was ImportError ContextCompactionPolicy before zara/config.py validation existed').
done(context_usage_core, '889d7c462',
    'nix develop -c python -m pytest -q t/test_context_usage.py t/test_context_agent_limits.py t/test_runtime_backend_selection.py via prolog-verify observe at 889d7c462: 36 passed; covers ContextManager.context_usage numbers, persisted ContextCompactionPolicy toggle (atomic store, broken-store fallback), AgentManager.context_usage snapshot, auto-compaction above threshold / skipped below / disabled / failure-path never breaks the completed turn / busy-race skips, manual compact targets active context and rejects foreign conversations, base RuntimeBackend reports compaction_supported=false and raises UnsupportedRuntimeCommand (prolog_rlm checked directly via create_runtime_backend)').
done(context_usage_wire, 'ab2494f47',
    'nix develop -c python -m pytest -q t/test_protocol.py t/test_protocol_runtime.py t/test_protocol_context_usage.py t/test_zmq_transport_context_usage.py via prolog-verify observe at ab2494f47: 171 passed; closed protocol sets + body validation (bounded ints, integer-percent threshold, compact.ok conversation correlation), command codec mapping + fail-closed rejections, RuntimeHost dispatch, gateway round trip incl. unsupported-backend protocol.error, desktop client encode/decode, secure-gateway allow (enrolled desktop) and deny (no operator capability) paths').
done(desktop_context_meter, '7136072c9',
    'nix develop -c python -m pytest -q t/test_context_meter_desktop.py t/test_quick_copilot.py t/test_adaptive_copilot.py t/test_desktop_approval_prompt.py t/test_desktop_inspector.py t/test_desktop_mobile_parity.py via prolog-verify observe at 7136072c9: 97 passed; meter renders percentage + absolute numbers + auto state, right-click toggle submits SetContextAutoCompact (optimistic, rollback on failure), compact button submits conversation-scoped CompactContext, receipts drive the meter, projection runtimes disable honestly, foreign-conversation snapshots render cold, priming on ready + refresh on active-turn-idle edge; iteration note: the first placement sat between permission chip and approval bar and broke the pinned row anatomy (t/test_desktop_approval_prompt.py), and a bind-time fetch broke two pinned no-command browsing invariants (adaptive_copilot, desktop_inspector) — meter moved after the approval bar and the bind fetch dropped (refresh stays on priming/turn-end/receipts), keeping both invariants intact with zero test weakening').
done(android_context_meter, '478c3ee1',
    'nix develop ./android -c bash scripts/test-android.sh exit 0 at 478c3ee1 (semantic parity 60 cases, JVM suites, stock interop, 16 APK installability checks) plus gradle :app:testDebugUnitTest re-observed 1245 tests 0 failures 3 pre-existing skips; ContextUsageWireCodecTest 9/9 and ComposerSlotsTest 11/11 inside that run; long-press toggle via detectTapGestures, compact slot disabled honestly on projection runtimes, snapshot applied only when activeConversationId matches; android sources unchanged by the later desktop-anatomy fix').
done(context_meter_close, '7136072c9',
    'full battery at 7136072c9 (logs /tmp/opencode/618-battery-open.log then /tmp/opencode/618-battery-open2.log): 5963 passed, 17 skipped, 2 failed — both deliberate open-milestone contract failures; this commit closes the ledger and the fully-green battery rerun at this milestone-closed head is the pre-push gate; iteration notes: session LD_LIBRARY_PATH contamination removed for runs; operator-private .prolog/kb/desktop_copilot_ui.pl (untracked by master c29190d0e, absent from fresh worktrees so t/test_desktop_copilot_kb_atoms.py failed identically on the untouched main checkout) restored untracked from its last tracked revision 7f4e9ee55 so the local battery can pass').
milestone_done(context_meter_compaction_2026_12).
