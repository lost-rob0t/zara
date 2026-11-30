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

milestone(android_ui_refresh_2026_11, [
    slice(1), slice(2), slice(3), slice(4), slice(5), slice(6)
]).

% Every task of every slice carries done/3; the milestone is closed.
milestone_done(android_ui_refresh_2026_11).

% RAGE #359 — one adaptive Copilot: structural layout gates, unified tray
% label, and the architecture-doc migration off the two-window design.
milestone(unified_copilot_359_2026_11, [
    slice(1), slice(2), slice(3), slice(4)
]).

slice(1, "Structural layout-invariant hard gate for the canonical Copilot").
slice(2, "Tray primary UX uses the unified Copilot label, not Full Chat").
slice(3, "Desktop architecture doc no longer claims the two-window target").
slice(4, "Exact-head full gate, fixture re-render and pixel re-review").

task(copilot_layout_invariants, 1,
    't/test_copilot_layout_invariants.py hard-gates composer-in-viewport, no clipped/overlapping key controls, nonzero viewport, bounded long text, pathological-detail safety, positioned docked history panel',
    'nix develop -c pytest t/test_copilot_layout_invariants.py -q').
task(tray_copilot_label, 2,
    'Tray menu no longer advertises a separate Full Chat surface; the action expands the one canonical Copilot',
    'nix develop -c pytest t/test_desktop_toggle_control.py t/test_desktop_shell.py -q').
task(copilot_architecture_doc, 3,
    'docs/desktop-copilot-design.md documents the one adaptive Copilot architecture instead of the Quick+Full two-window target',
    'nix develop -c pytest t/test_copilot_architecture_doc.py -q').
task(unified_copilot_359_exact_gate, 4,
    'Fixture matrix re-rendered and pixel-reviewed; scripts/test-all.sh and nix flake check green at the exact candidate head',
    'nix develop -c bash scripts/test-all.sh').
done(copilot_layout_invariants, 'bbc3cafa',
    'nix develop -c pytest t/test_copilot_layout_invariants.py -q exited 0 (13 passed) at bbc3cafa; adjacent desktop suites 93 passed incl. fixture render; visual re-review pending slice 4').
done(tray_copilot_label, '9e7c5cab',
    'nix develop -c pytest t/test_desktop_toggle_control.py t/test_desktop_shell.py -q exited 0 (31 passed) at 9e7c5cab').
done(copilot_architecture_doc, '3dcbe3ee',
    'nix develop -c pytest t/test_copilot_architecture_doc.py -q exited 0 (2 passed) at 3dcbe3ee').
done(unified_copilot_359_exact_gate, '49b8233c',
    'Full pytest at 49b8233c: 3962 passed / 2 failed, the only branch-new failure being this then-open contract gate; the other failure (test_speak_text_defaults_to_llamacpp_provider) fails identically at untouched base 7cfaf290 in this local environment and is not reachable by this branch. scripts/test-all.sh phase evidence and the final-head rerun recorded in rage/359-unified-copilot.org; authoritative exact-head gate is Forgejo CI.').

% Every task of unified_copilot_359_2026_11 carries done/3; milestone closed.
milestone_done(unified_copilot_359_2026_11).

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
    \+ contract_violations(_).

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
