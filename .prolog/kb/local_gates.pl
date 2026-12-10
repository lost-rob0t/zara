% Local gate mechanics: the pre-push battery and the slice-ledger close
% choreography. Verified 2026-12-08 in the agent-chat-tools worktree;
% hook inspected live at core.hooksPath ->
% /home/unseen/git/worktrees/zarathushtra-ci-cd-v2/.githooks; battery run
% logs /tmp/opencode/test-all-agent-chat{,-2}.log (exit 1 then exit 0).
%
% Distinct from ci_forgejo_gate.pl, which records the remote Forgejo
% instance's CI contracts; this file records how LOCAL gates behave.

% core.hooksPath is redirected worktree-globally, so .git/hooks is not
% where hooks live; inspect the redirected path.
hooks_path_redirected('core.hooksPath -> <ci-cd-v2-worktree>/.githooks').

% The hook inherits the pushing shell's PATH. A stale ~/.nix-profile
% symlink makes "nix: command not found" fail the push instantly
% (verified 2026-12-08, push-4); remedy: prepend
% /nix/var/nix/profiles/default/bin (the daemon profile) before pushing.
nix_path_remedy(prepend, '/nix/var/nix/profiles/default/bin').

% Harness-bound shells cap long command trees: two push attempts died at
% ~14-15 min inside the pre-push battery (right before the ALL PHASES
% PASSED banner), while standalone 14:20 batteries completed. Verified
% remedy (push-3): launch the push detached so it survives the shell -
%   setsid nohup bash -c 'git push ... > log 2>&1; echo exit:$? >> log' &
% then check the log file instead of the streamed output.
push_runtime_cap(killed_long_harness_commands, 'use setsid-detached push + log file').

% Every real push runs the complete ZARA-021 battery in the pusher's
% checkout; a push therefore takes a full test-all run (~14 min), never
% network time. Do not misattribute push latency to ssh/remote slowness.
pre_push_gate(full_battery, 'nix develop -c bash scripts/test-all.sh').
pre_push_gate(exemption, master_fast_forward).
pre_push_worktree_check(refuses_primary_worktree,
    'escape hatch ZARA_PRE_PUSH_SKIP_WORKTREE_CHECK=1; remedy is pushing from a linked worktree').

% The ledger gate t/test_prolog_todo_contract.py runs swipl with this
% exit-code map and reads the WORKING-TREE slice_contract.pl, not HEAD.
ledger_gate_exit(1, duplicate_task_ids).
ledger_gate_exit(2, done_without_task).
ledger_gate_exit(3, task_missing_gate).
ledger_gate_exit(4, task_outside_milestone_slices).
ledger_gate_exit(6, open_tasks_remain_in_active_milestone).
ledger_gate_exit(7, milestone_neither_active_nor_closed).

% Close choreography: because the battery includes the ledger gate, a
% milestone must be closed in the working tree (append done/3 for every
% task + milestone_done/1) BEFORE running test-all, then the ledger is
% committed. Running the battery with the milestone still open fails at
% phase 10 with ledger_gate_exit(6).
ledger_close_order([
    step(1, append_done_records_working_tree),
    step(2, run_full_battery),
    step(3, commit_ledger),
    step(4, rerun_contract_test_at_final_head)
]).

% prolog-verify observe is broken inside the flake env (GLIBC/libswipl
% mismatch, per .prolog/handoff.pl 2026-12-01); the accepted evidence
% fallback is exact command + exit code recorded in done/3 evidence text.
evidence_fallback(exact_command_and_exit_code).

% Battery environment hazard, diagnosed 2026-12-10 during #448 (runs
% battery-448-run2/3/4 + a solo pytest-phase reproduction): /tmp is a
% 16G tmpfs shared with desktop/agent scratch and sits near quota; the
% battery's TEST_ROOT (mktemp -d) and pytest tmp dirs land on it, so
% near-quota runs fail with clustered test failures and a pytest
% INTERNALERROR, nondeterministically (a rerun with headroom passes).
% Diagnostic signature: many F's in one progress region, no per-test
% assertion text, INTERNALERROR in pytest_runtest_protocol, and shell
% writes start failing with "Disk quota exceeded". Remedy: point TMPDIR
% at roomy disk storage for the battery (both mktemp and pytest honor
% it); never pipe observe battery output through tail - capture the
% full log to a file, the failure banners live far above the tail.
battery_tmpfs_quota_hazard(symptom, clustered_failures_plus_internalerror).
battery_tmpfs_quota_hazard(diagnostic, disk_quota_exceeded_on_small_writes).
battery_tmpfs_quota_hazard(remedy, tmpdir_on_root_disk).
battery_log_capture_rule(capture_full_log_to_file, never_tail_pipe).
