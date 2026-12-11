% Python test-suite isolation failure modes observed on this repo (verified
% 2026-11-29 during the Android UI refresh merge; all three were CI-blocking).

% Failure mode 1: stale hand-rolled fakes vs production kwargs.
% zara/daemon_client.create_daemon_client passes curve_client=<CurveClientConfig>
% to the transport at call time; test fakes declaring __init__(self, endpoint)
% crash with "unexpected keyword argument". Fix pattern: fakes accept
% curve_client=None. Symptom signature: "got an unexpected keyword argument".
pytest_fake_signature_fix("cli_client fakes", "def __init__(self, endpoint, curve_client=None)").

% Failure mode 2: pyswip owns ONE process-wide SWI runtime. Integration tests
% that boot real server profiles assert user facts into shared modules
% (kb_config:wake_word/1), and re-consulting a packaged file does NOT retract
% dynamic facts - so order-dependent tests see asserted facts instead of the
% packaged state. Fix pattern: inside the order-sensitive test, reset the
% dynamic predicate before asserting, e.g.
%   engine.query_all("kb_config:retractall(wake_word(_))")
% Verified in t/test_wake_words.py (failed in full-suite order, passed alone).
pyswip_ordering_fix("reset asserted dynamic facts in-test", "kb_config:retractall(wake_word(_)) before assert").

% Failure mode 3: deleted-file path tuples in source-wiring tests.
% Tests that read shipping sources by path (ANDROID / "ui/PairingZaraApp.kt")
% crash with FileNotFoundError when the shipped file is deleted. Sweep the
% whole test tree for the deleted path when removing shipped files, not just
% the obvious test file: grep -rn "<filename>" t/ (the stray reference lived in
% t/test_android_local_session_api_contract.py).
deleted_source_cleanup_rule("grep the full test tree for the deleted path").

% Fleet live-contact incident (2026-11-30/12-01, desktop selfmod wave):
% agents ran tests with ambient env, and test-module import resolves the
% default config/DB — reads are harmless, but ensure-path writers
% (config.toml/config.pl, schema_migrations) DO touch live state when the
% target is absent. Verified: live zara.db was NOT modified (mtime
% unchanged through the whole wave).
fleet_live_contact_rule(fenced_home_xdg_in_the_same_command_as_every_pytest_run).
fleet_live_contact_rule(orphaned_test_processes_hold_live_files, 'a killed-in-name-only pytest held the live zara.db open for 2h37m; verify by pid, not by claim').
conftest_unconditional_fence(worktree_slice_ade_and_slice_self_source, 'force-set HOME+XDG roots honoring only ZARA_TEST_XDG_ROOT; setdefault is a no-op under exported XDG vars').

% Failure mode 4 (2026-12-11, PR #519 fast-gate convergence; runs 724 and
% internal 17653 / artifact 517, heads 3b3c04776 and f40e89926): a fake
% "nonexistent" config path is only isolation IF the test process cannot
% create it. t/test_zara1_tool_approvals.py used class-level
% ApprovalConfig.config_dir = Path('/nonexistent-zara1-approval-config');
% ChatApprovalPolicy._save_store() does parent.mkdir(parents=True,
% exist_ok=True) and swallows OSError. As a non-root developer the mkdir
% at / fails and every test is accidentally isolated; the fast-gate job
% runs in a root container where the directory IS created, so the fake
% config dir becomes a real shared store. test_approval_policy_round_trip
% then persists conversation-1 -> allow_all and the NEXT test in file
% order (allow-always round trip) loads it in _load_store(), so
% ToolRegistry.requires_approval returns False at the allow_all check
% before configured required_tools are consulted: the gate never fires
% and the tool runs ungated (CI signature: ToolQueued -> ToolStarted ->
% ToolCompleted with no ToolWaitingForUser). pytest -x stops the phase
% at that test, so exactly 14 of 18 ran (1 failed, 13 passed).
root_container_materializes_fake_config_paths(fast_gate_job).
approval_store_persistence_asymmetry(non_root_dev_swallows_oserror, root_ci_persists_allow_all).
cross_test_chat_approval_leak(shared_config_dir, 'conversation-1 allow_all disables the gate in later production-host tests').
self_contained_fixture_fix(per_test_tmp_path_config_dir, 'ApprovalConfig takes its own config_dir; every build_production_host caller passes tmp_path/approval-config').
% Reproduction protocol: RED needs the CI-like condition (writable shared
% config dir), not empty HOME/XDG alone - the single failing test passes
% under empty HOME/XDG at the pre-fix head, refuting the ambient-user-
% config hypothesis. The developer-side red proof used a throwaway pytest
% plugin (outside the repo) that pointed the class attr at one shared
% writable dir, mirroring the root container; full file under -vv -x then
% reproduced the CI failure byte-for-byte and the store contained
% conversation-1 -> allow_all.
red_first_protocol(fake_ambient_state_as_plugin, 'reproduce the CI machine condition, not just env hygiene').

% Round 3 (2026-12-11, fast-gate artifact 528, head 646a7b4fe): the SAME
% failure mode recurred one phase later in t/test_runtime_tool_approval.py
% (ApprovalConfig.config_dir = Path("/nonexistent-zara-approval-test-config"),
% 5 failed / 39 passed: allow-always memory from
% test_allow_tool_always_approves_pending_run_and_records_memory poisoned
% every later waiting assertion, and test_set_chat_approval_policy_allow_all's
% persisted allow_all made fetch_chat_approval_policy see allow_all instead
% of ask). Fixing only the consumed failure guarantees the next fixture
% file re-trips it; sweep the whole test tree in one round instead.
sweep_rule(round_3_pr519, 'after one confirmed leak, grep the WHOLE test tree: config_dir = Path("/nonexistent"), ApprovalConfig(, ChatApprovalPolicy(, FileAccessPolicy(, approval_policies.json, file_access_modes.json, "/nonexistent in t/*.py - and classify by leak capability, not by grep hit').
leak_capability_criterion(store_attached_and_persisted_mutation_possible,
    'a fixed config_dir can only leak when the config exposes get_approval_policy_config/get_file_access_config AND some test persists a mutation (allow_tool_always/set_policy); a store attached but never written is inert, and a config without those hooks attaches no store at all').
inert_fixed_dir_example('t/test_query_prolog_gate.py GateConfig: store attached at a fixed path but no test persists; verified green under the round-3 CI-sim plugin with no store file written - left unchanged, one allow-always test away from the same bug').
no_store_examples('t/test_agent_turn_failure_history.py, t/test_shell_tools.py, t/test_task_turn_context.py, t/test_max_steps_turn_commit.py, t/test_task_host_wiring.py: fixed config_dir but no get_approval_policy_config/get_file_access_config, so AgentManager attaches no policy store; config_dir only reaches the disabled UserHookLoader').
ci_sim_plugin_round3('/tmp/opencode/ci-sim/zara_ci_root_sim.py',
    'patches ChatApprovalPolicy/FileAccessPolicy.__init__ to redirect any store_path under /nonexistent-zara* to one shared writable dir (PYTEST_PLUGINS env var injects it into EVERY pytest process, which is how scripts/test-fast.sh phases get the CI condition); once fixtures use tmp_path the plugin is provably inert - the shared dir is never even created').
