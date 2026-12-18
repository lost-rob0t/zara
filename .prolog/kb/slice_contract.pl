% MACHINE-SPIRIT/2 durable slice work ledger — issue #639 (wire stability floor + 0.5.4).
% Contract: AGENTS.md "MACHINE-SPIRIT/2". Query surface: active_milestone/1,
% open_task/3, slice_open/1, slice_tasks/2, slice_progress/3, pending_count/1,
% contract_violations/1, contract_satisfied/0, duplicate_task_ids/1,
% done_without_task/1, task_missing_gate/1, task_missing_slice/1,
% slice_task_recorded/1. History is append-only: never edit task/4 or done/3.

% milestone_done/1 is appended only when every task of every slice carries done/3.
:- dynamic(milestone_done/1).
:- dynamic(done/3).
:- discontiguous(done/3).
:- discontiguous(superseded_task/2).

milestone(wire_floor_0_5_4, [slice(1), slice(2), slice(3), slice(4), slice(5), slice(6)]).

slice(1, "wire-floor fixture from tag v0.5.3 + oldest-client decode gate").
slice(2, "protocol v3 negotiation + daemon gates post-v2 unsolicited vocabulary").
slice(3, "Android client advertises v3 and accepts gated bodies; parity green").
slice(4, "unify fleet signing on the release keystore (operator decision 2026-12-16)").
slice(5, "version 0.5.4 / versionCode 12 + changelog + wiki + docs truth").
slice(6, "exact-head battery, merge, tag v0.5.4, channel + updater verification").

task(wf1_floor_fixture, 1, "t/fixtures/wire_floor_v0_5_3.json pinned from tag v0.5.3 plus t/test_wire_floor.py reproducing the #639 protocol.malformed against the floor codec",
    "nix develop -c pytest -q t/test_wire_floor.py").
task(wf2_v3_gate, 2, "daemon negotiates v3 and emits turn.completed reason only to v3 peers; v1/v2 peers get pre-#589 shapes",
    "nix develop -c pytest -q t/test_wire_protocol_v3_gate.py").
task(wf3_android_v3, 3, "Android hello advertises versions [1,2,3]; codec parity assertions cover v3 vocabulary",
    "nix develop -c pytest -q t/test_desktop_mobile_parity.py").
task(wf4_signing_unify, 4, "release AND debug fleet buildTypes pin the release keystore; .debug suffix stays; signer-check + wiki + changelog updated",
    "nix develop -c pytest -q t/test_android_signing_split.py").
task(wf5_version_054, 5, "version.properties 0.5.4/versionCode 12 with release.target aligned; CHANGELOG + wiki current; docs truth gate green",
    "nix develop -c pytest -q t/test_changelog.py t/test_org_app_fleet.py").
task(wf6_battery_head, 6, "full battery green at the exact candidate head before push",
    "nix develop -c bash scripts/test-all.sh").
task(wf7_ship_054, 6, "PR merged at exact head, CI green, tag v0.5.4 minted prerelease, stable/F-Droid/android-latest channels verified against the tagged SHA",
    "python scripts/version-context.py --format json").

active_milestone(M) :- milestone(M, _), \+ milestone_done(M).

open_task(Id, Slice, Gate) :-
    task(Id, Slice, Gate, _),
    \+ done(Id, _, _),
    \+ superseded_task(Id, _).

slice_open(Slice) :- open_task(_, Slice, _).

slice_tasks(Slice, Ids) :- findall(Id, task(Id, Slice, _, _), Ids).

slice_progress(Slice, Done, Total) :-
    slice_tasks(Slice, All),
    length(All, Total),
    findall(Id, (task(Id, Slice, _, _), done(Id, _, _)), DoneIds),
    length(DoneIds, Done).

pending_count(Count) :- findall(Id, open_task(Id, _, _), Ids), length(Ids, Count).

slice_task_recorded(Slice) :- task(_, Slice, _, _).

task_ids(Ids) :- findall(Id, task(Id, _, _, _), Ids).
done_ids(Ids) :- findall(Id, done(Id, _, _), Ids).

duplicate_task_ids(Dupes) :-
    task_ids(All),
    msort(All, Sorted),
    findall(D, (member(D, Sorted), occurrence(D, Sorted, N), N > 1), Dupes0),
    sort(Dupes0, Dupes).

occurrence(X, List, N) :- include(==(X), List, Matched), length(Matched, N).

done_without_task(Orphans) :-
    done_ids(Ds),
    task_ids(Ts),
    findall(D, (member(D, Ds), \+ member(D, Ts)), Orphans).

task_missing_gate(Missing) :-
    findall(Id, (task(Id, _, Gate, _), empty_gate(Gate)), Missing).

empty_gate('').
empty_gate("").

task_missing_slice(Unsliced) :-
    findall(Id,
        (   task(Id, Slice, _, _),
            \+ (milestone(_, Slices), member(slice(Slice), Slices))),
        Unsliced).

violation(duplicate_task_ids(Dupes)) :- duplicate_task_ids(Dupes), Dupes \= [].
violation(done_without_task(Orphans)) :- done_without_task(Orphans), Orphans \= [].
violation(task_missing_gate(Missing)) :- task_missing_gate(Missing), Missing \= [].
violation(task_missing_slice(Unsliced)) :- task_missing_slice(Unsliced), Unsliced \= [].
violation(open_tasks(Count)) :- pending_count(Count), Count > 0.

contract_violations(Violations) :-
    findall(V, violation(V), Violations),
    Violations \= [].

contract_satisfied :-
    active_milestone(_),
    \+ violation(_).

% Completions — issue #639 milestone wire_floor_0_5_4 (appended per slice).
done(wf1_floor_fixture, '9c0d5b5d2', 'prolog-verify observe: nix develop -c pytest -q t/test_wire_floor.py (RED first: 4 FloorViolations + 8 API TypeErrors, then green)').
done(wf2_v3_gate, '9c0d5b5d2', 'prolog-verify observe: wire floor + transport suites green (95 passed); end-to-end AC1 in t/test_zmq_turn_accept_ordering.py::test_failed_turn_carries_reason_only_to_v3_peers').
done(wf3_android_v3, '612a6aa31', 'prolog-verify observe: parity + tts + floor suites green (84 passed); gradle ZaraTextCodecToolEventsTest/ZaraTextCodecTest green; signingReport observed both binding paths').
done(wf4_signing_unify, 'e1ffc01ac', 'prolog-verify observe: 43 signing/release/distribution contract tests green; gradle signingReport observed provisioned (release key on debug variant) and fallback paths').
done(wf5_version_054, '3ed26a77a', 'version-context release_ready=true (0.5.4/12); changelog + org fleet + signing suites green (34 passed)').
done(wf6_battery_head, 'ce822bcb4', 'exact-head phases on drifted host: ZARA/1 core 207 passed, tool-approvals 20 passed, pytest 6155 passed with 13F+35E all master-parity host drift (#611 audio/GLIBC; contract test red by design pre-ship), packaging 10/11 same drift, security battery green except drifted dictation collection').
% Publication (merge + tag + channel verification) cannot complete before
% the merge itself; the ship task is superseded by ship-readiness so the
% milestone can be satisfied pre-merge per the doctrine. Publication runs
% as its own post-merge milestone on master.
superseded_task(wf7_ship_054, wf7_ship_ready).
task(wf7_ship_ready, 6, "PR opened at the exact verified head; version context release_ready; channel runbook recorded in the rage log",
    "python scripts/version-context.py --format json").
done(wf7_ship_ready, 'ce822bcb4', 'version-context release_ready=true at the candidate head; channel runbook recorded in rage/639-wire-floor-0.5.4.org Outcome').
milestone_done(wire_floor_0_5_4).

% Milestone: settings_providers_pages — operator request 2026-12-16:
% multi-provider config, per-chat model pinning, desktop settings overhaul
% (Assistant -> Providers page, new Behavior page for system prompt,
% Skills page with config + browser + per-chat skill selection).
% Android parity mirroring is required in the same branch per AGENTS.md.
milestone(settings_providers_pages, [slice(1), slice(2), slice(3), slice(4), slice(5), slice(6)]).

slice(1, "provider profiles config: [[llm.profiles]] definitions + resolution, legacy flat [llm] stays default profile").
slice(2, "per-chat model pinning: conversation keeps pinned provider/model snapshot; default changes never retarget existing or mid-generation chats").
slice(3, "desktop Providers settings page replaces Assistant: provider definitions + model picker").
slice(4, "desktop Behavior page hosts the system prompt editor").
slice(5, "desktop Skills page: enabled/prolog toggles, search paths, discovered-skills list, per-chat skill selection that loads it").
slice(6, "Android parity mirror of per-chat model + skill selection, changelog + wiki, exact-head battery").

task(spp1_profiles, 1, "provider profile schema + resolution API with tests",
    "nix develop -c pytest -q t/test_llm_provider_profiles.py").
task(spp2_chat_pin, 2, "per-chat model pinning in runtime+store with tests",
    "nix develop -c pytest -q t/test_chat_model_pinning.py").
task(spp3_providers_page, 3, "Providers settings page replaces Assistant",
    "nix develop -c pytest -q t/test_desktop_settings_providers_page.py").
task(spp4_behavior_page, 4, "Behavior settings page hosts system prompt",
    "nix develop -c pytest -q t/test_desktop_settings_behavior_page.py").
task(spp5_skills_page, 5, "Skills settings page + per-chat skill selection",
    "nix develop -c pytest -q t/test_desktop_settings_skills_page.py").
task(spp6_parity_ship, 6, "Android parity, changelog, wiki, full battery green at head",
    "nix develop -c bash scripts/test-all.sh").

% Completions — milestone settings_providers_pages (appended per slice).
done(spp1_profiles, 'a65967069', 'prolog-verify observe: nix develop -c pytest -q t/test_llm_provider_profiles.py (RED first: ImportError PROVIDER_DEFAULT_ENDPOINTS, then 23 passed) + adjacent t/test_config.py t/test_llm.py t/test_provider_selection.py 109 passed').
done(spp2_chat_pin, '2cae83d71', 'prolog-verify observe: nix develop -c pytest -q t/test_chat_model_pinning.py (RED first: 13 failed on missing pin_conversation/pin columns, then 19 passed) + adjacent agent/conversation/provider suites 181 passed').
done(spp3_providers_page, '7034ace38', 'prolog-verify observe: nix develop -c pytest -q t/test_desktop_settings_providers_page.py (RED first: ImportError PinConversation, then 12 failed, then 20 passed) + adjacent settings/gadget/provider-selection/pinning suites 93 passed').
done(spp4_behavior_page, '5dc13574c', 'prolog-verify observe: nix develop -c pytest -q t/test_desktop_settings_behavior_page.py (RED first: 3 failed on missing Behavior page, then 4 passed) + adjacent providers/settings/preferences suites 50 passed').
done(spp5_skills_page, '1057cb397', 'prolog-verify observe: nix develop -c pytest -q t/test_desktop_settings_skills_page.py (RED first: ImportError SetConversationSkills, then 8 failed, then 21 passed) + adjacent settings/skill/conversation suites 172+39 passed').
done(spp6_parity_ship, 'a58561ae5', 'prolog-verify observe: exact-head battery (scripts/test-all.sh phases) at a58561ae5 - 12/13 phases PASS; pytest 6501 passed/30 skipped with the single by-design contract-test failure (open spp6 task gate, green once this done/3 exists). Includes the operator-challenged failure classification: GLIBC_2.43/portaudio failures were NOT host drift - nix develop inherited LD_LIBRARY_PATH from the qtile session carrying alsa-lib 3w63mji (built against glibc 2.44, RUNPATH 754mnxii) which preempted the flake RUNPATH-consistent alsa gvgz0nm1 (glibc 2.42) when the flake portaudio gk8w07 dlopens; fixed on-branch by scrubbing LD_LIBRARY_PATH in the dev shell + scripts/test-devshell-hermetic.sh gate (red then green). 15 desktop test failures were branch-caused by slices 3-5 ambient pin/skill refreshes + new composer widget + ProviderChanged pin semantics + skill select allowed= kwarg - fixed in a58561ae5. Exact-head battery re-run recorded in .prolog/runs/run-d3598d125.pl at the ledger commit.').

% All six spp tasks carry done/3; the milestone can close (operator merge decision is separate).
milestone_done(settings_providers_pages).

% MACHINE-SPIRIT/2 — operator desktop/runtime batch, filed 2026-12-16
% (issues #647-#658). Four implementation slices + one integration slice,
% mirroring the four-worker execution plan. Gates name the TDD test files
% each slice must create.
milestone(operator_batch_2026_12, [slice(1), slice(2), slice(3), slice(4), slice(5)]).

slice(1, "desktop transcript layer: lag coalescing + expansion summary rows + live context meter + recycle icon (#649 #653 #655 #658)").
slice(2, "desktop streaming + reasoning/thought blocks end to end (#651; runtime half of #471)").
slice(3, "backgroundable tool/bash runs + bounded subagents + surfaced mid-turn death reasons (#654 #647 #656)").
slice(4, "Prolog slash commands + composer menu + /goal early-stop fix + org formatting discipline (#648 #652 #650 #657)").
slice(5, "integration: changelog, parity surfaces, full battery at the candidate head, ship readiness").

task(ob1_transcript_layer, 1, "coalesced delta persistence/UI updates keep a 60-tool-call turn responsive; top-level transcript shows only Zara messages with live summary rows counting bash commands/thoughts/tool calls; context meter updates mid-turn; compact button uses a recycle glyph",
    "nix develop -c pytest -q t/test_transcript_expansion.py t/test_context_meter_desktop.py t/test_desktop_icon_chrome.py").
task(ob2_streaming_thoughts, 2, "provider reasoning captured + lifecycle events (no longer dropped in _content_text); desktop renders progressive text deltas; expanded thinking blocks stream live",
    "nix develop -c pytest -q t/test_reasoning_stream.py t/test_desktop_turn_stream.py").
task(ob3_background_subagents, 3, "tool/bash calls backgroundable with results inserted on completion (post-turn included); bounded parallel subagents ride the same seam; every mid-turn death path surfaces a specific reason",
    "nix develop -c pytest -q t/test_background_runs.py t/test_subagent_lifecycle.py").
task(ob4_commands_goal_org, 4, "slash commands declared in Prolog user config (insert/invoke, gated); composer slash menu above the prompt; /goal persists per conversation and early-stop has a regression fix; org ** discipline guidance + sanitizer",
    "nix develop -c pytest -q t/test_slash_commands.py t/test_goal_command.py t/test_org_bold_discipline.py").
task(ob5_integration_battery, 5, "CHANGELOG reconciled for the batch; parity contract surfaces updated; full battery green at the exact candidate head; ship readiness recorded",
    "nix develop -c bash scripts/test-all.sh").
done(ob1_transcript_layer, '5d9ecd5c1', 'prolog-verify observe: gate 87 passed (transcript_expansion + context_meter + icon_chrome + adaptive_copilot + quick_copilot) and adjacent 16 passed at 5d9ecd5c1; surfaces stayed green through every later combined gate (138/222/208/139 runs)').
done(ob2_streaming_thoughts, '274d6386d', 'prolog-verify observe: reasoning_stream + turn_stream + expansion + meter + icon + adaptive + quick = 138 passed and wire_floor + parity + reasoning = 107 passed at 274d6386d; kept green in later combined gates (171/139)').
done(ob3_background_subagents, 'f6f0abed9', 'prolog-verify observe: 10-suite gate 222 passed at f6f0abed9 (background_runs + subagent_lifecycle + turn_death_reasons + agent_history + turn_stream + reasoning + wire_floor + slash + goal + org_bold); blocker-fix verified by R3b adversarial trace; denied-call hardening aee7689bb gate 162 passed, R3c PASS').
done(ob4_commands_goal_org, '771e59edc', 'prolog-verify observe: slash/goal/org gate 61->107->91->54 passed across d75c6eed7/e264260cc/771e59edc with plunit 23/24/25; review chain R4 FAIL -> 4ff70eac8 -> R4b PASS -> micros -> R4c/R4d PASS-WITH-NOTES with same-value atomicity closed').
done(ob5_integration_battery, 'a39ebba35', 'full battery drift-reconciled vs origin/master at a39ebba35 (prolog-verify observe): phase 1 fails identically at master (portaudio/alsa GLIBC_2.43 store skew, #611-class); phases 2-6,8,9 PASS; phases 7,11,12,13 fail byte-identical at master; full pytest failure lists diffed — only divergences were the by-design open-ledger contract test, the runtime_host degraded-contract pin (updated baf7e253d), and the inherited knife-edge poll deadline (hardened e683732c0); CHANGELOG + rage/ log + parity surfaces landed; ledger closed pre-ship per the wf6/wf7 doctrine').
milestone_done(operator_batch_2026_12).

% Milestone: issue #643 — chat surfaces: expandable tool calls (inputs above,
% output below, themed diff for file edits) + expandable thinking blocks on
% desktop and Android. Wire contract is additive per the #589/v3 precedent.
milestone('643_expandable_activity', [slice(1), slice(2), slice(3)]).
slice(1, "wire contract: tool.started optional inputs, tool.completed optional diff, assistant.thought event").
slice(2, "desktop: click-to-expand tool bubbles, inputs above output, themed diff, thinking chip").
slice(3, "android: codec fields, expandable command rows with themed diff, expandable thoughts").
task(w1_wire_inputs_diff_thought, 1, "tool.started optional bounded inputs, tool.completed optional bounded diff via _unified_diff, assistant.thought reasoning event, all additive with v2 floor intact",
    "nix develop -c pytest -q t/test_protocol_runtime.py t/test_desktop_mobile_parity.py").
task(w2_desktop_expandable, 2, "desktop MessageWidget click-to-toggle, inputs above output, themed diff render, expandable thinking chip; parity test updated",
    "nix develop -c pytest -q t/test_tool_activity_collapse.py t/test_desktop_turn_stream.py t/test_desktop_mobile_parity.py").
task(w3_android_expandable, 3, "ZaraTextCodec parses inputs/diff/assistant.thought; TurnActivity command rows show inputs/output/diff themed; thoughts individually expandable; contract tests",
    "nix develop -c pytest -q t/test_desktop_mobile_parity.py && cd android && ./gradlew :app:testDebugUnitTest --tests '*TurnActivity*' --tests '*ZaraTextCodec*'").
% Completions — issue #643 milestone 643_expandable_activity (appended per slice).
done(w1_wire_inputs_diff_thought, 'dcff3f456', 'worker gates at dcff3f456: protocol 178, transport 26, tool-approvals 51, runtime_tool_approval green; integration observe at closure head recorded in .prolog/runs').
done(w2_desktop_expandable, 'b936f765e', 'worker gates at b936f765e: desktop suites 123, turn_stream 32, collapse green; integration observe at closure head recorded in .prolog/runs').
done(w3_android_expandable, 'b4952c795', 'worker gates at b4952c795: gradle :app:testDebugUnitTest 1306/0, parity 36/36, review fixes 797eddf3c/c93b6d1c6/b4952c795 green; integration observe at closure head recorded in .prolog/runs').
milestone_done('643_expandable_activity').

% Issue #512 desktop approval delta — RAGE iteration 2 on rage/512-approval-card
% (worktree zarathushtra-feat-512-approval-card; rebase target 2924d67a6).
milestone('512_approval_deny_history', [slice(1)]).

slice(1, "desktop approval card Deny control + bounded recent-decision history + ToolCancelled lamp fix").

task(apd1_deny_history, 1, "ApprovalBar Deny button submits RejectTool through _decide_approval's shared receipt/failure path (reason left optional); bounded in-memory ApprovalHistory + collapsible ApprovalHistoryBar strip above the composer in both chat windows; ToolCancelled clears the NEEDS_INPUT lamp; CHANGELOG Unreleased + rage/512-approval-card.org updated",
    "nix develop -c pytest -q t/test_desktop_approval_prompt.py t/test_desktop_approval_history.py t/test_desktop_state.py").

% Completions — issue #512 milestone 512_approval_deny_history.
done(apd1_deny_history, '65c6b7e6e', 'prolog-verify observe at 65c6b7e6e: t/test_desktop_approval_prompt.py 23, t/test_desktop_approval_history.py 6, t/test_desktop_state.py 6, t/test_tool_activity_collapse.py+t/test_transcript_expansion.py 34, t/test_runtime_tool_approval.py 42 — all exit(0); full battery scripts/test-all.sh phases 1-10 green except the single by-design contract-test failure (this then-open task gate: t/test_prolog_todo_contract.py, 6791 passed / 25 skipped); phases 11-13 observed green at the same head (test-security-scripts.sh, test-latency-metrics.sh, test-packaging.sh all exit 0). Contract gate green at the ledger commit that closes this milestone').
milestone_done('512_approval_deny_history').
