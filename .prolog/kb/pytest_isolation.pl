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
