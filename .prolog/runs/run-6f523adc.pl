% Run journal: PR 398 review-fix iteration (worktree zarathushtra-pairing-cli-unfuck).
% Fix head: 6f523adc on branch pairing-cli-unfuck (PR head was b64fa6a6).
% Provenance: Forgejo review verdict FIX at pulls/398#issuecomment-21713;
% landing owned by the review->fix->CI->merge FIFO pipeline. The earlier
% landing automation land-398-b64fa6a6 was paused 2026-12-08T23:22Z
% (runCount 0) so the pipeline owns the merge.

todo(review_398_dead_eventfilter, done('6f523adc')).
todo(review_398_regression_guard, done('6f523adc')).
todo(review_398_changelog_removal_entry, done('6f523adc')).
todo(review_398_master_union_merge, done('505757f1')).

observation(review_fix_scope, '6f523adc: removed dead CopilotWindow.eventFilter (unreachable since b64fa6a6 uninstalled the app-wide filter), the prepare_for_quit override (its only remaining job was application.removeEventFilter(self)), and the imports that only the dead code used (shiboken6, QEvent, QApplication). Also removed the pre-existing unused SteeringQueueBar import in t/test_agent_steering.py while in the file').

observation(guard_not_red_green, 'The new test_copilot_window_never_installs_an_application_event_filter asserts via inspect.getsource(CopilotWindow.__init__) that installEventFilter never returns; it is NOT red-green because the behavior removal already landed in b64fa6a6 - the guard locks the fixed state, and the commit message says so').

observation(merge_union, 'Merging origin/master (2b8e3124) at 505757f1 auto-resolved cleanly: .prolog/kb/slice_contract.pl kept both sides (prolog_rlm_context_2026_12 milestone block appended alongside the pairing/steering/runner_budget blocks; all 12 milestones carry milestone_done/1) and CHANGELOG.md kept both Added entries. No ledger facts deleted').

observation(changelog_entry, 'Unreleased/Changed entry: clicking outside the open history palette no longer dismisses it (the outside-click path needed the app-wide mouse filter that ran on Qt dispatching thread and could crash on concurrent widget teardown); Escape, the History header button, and Ctrl+K still dismiss').

observation(evidence_focused, 'nix develop -c pytest t/test_agent_steering.py t/test_desktop_mobile_parity.py -x -q -> 18 passed, 1 warning in 4.19s, exit 0 at 6f523adc (after the dead-test removal + guard addition)').

observation(handoff_pl_not_consultable, 'As of HEAD 6f523adc, .prolog/handoff.pl has PRE-EXISTING SWIPL syntax errors (line 2 col 1264 Operator expected; line 6 col 424 Unexpected end of file - unbalanced quote in handoff(state)) that predate this run; nothing in t/ scripts/ or CI consults it, so it functions as prose KB only. Append-only contract kept: this run appended valid facts (verified consultable standalone) without rewriting the broken history. Do not treat handoff.pl as machine-queryable until someone deliberately repairs it').
