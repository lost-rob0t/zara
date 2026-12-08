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
