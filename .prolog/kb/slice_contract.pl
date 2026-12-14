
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
