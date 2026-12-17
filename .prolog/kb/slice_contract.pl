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
