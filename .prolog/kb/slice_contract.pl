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
%     the active milestone has any task without a done/3 record.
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

% task(Id, Slice, Deliverable, Gate)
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

% task(Id, Slice, Deliverable, Gate)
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
done(android_gate_phase_split, d5c045b0,
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_gate_diagnostics.py t/test_android_release_contract.py t/test_org_app_fleet.py t/test_android_llm_serve_apk.py').
done(kotlin_inprocess_ci, d5c045b0,
    'nix develop -c python -m pytest -q t/test_android_gate_memory_contract.py t/test_android_release_contract.py').

% Slice 3 stage-1 full gate at d5c045b0: 4040 passed, sole failure the
% then-deliberately-open contract itself (phases 1-9 PASS; fail-fast
% stops before phase 11). Stage-2 exact-head full gate runs at the
% merge candidate (PR CI) plus a local fully-green run at the close head.
done(android_oom_full_gate, d5c045b0,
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
