handshake_timeout_possible_cause(no_listener).
handshake_timeout_possible_cause(wrong_endpoint).
handshake_timeout_possible_cause(curve_rejection).
android_connection_diagnostic(server_hello_timeout, hello_stage).
android_connection_diagnostic(capability_negotiation_timeout, capability_stage).
android_server_trust_change(explicit_user_action).
android_server_trust_change(preserves_client_identity).
android_server_trust_change(invalidates_session_and_conversation).
startup_blocker(security_init, runtime_lease_held).
diagnostic_command(runtime_lease_holder, lslocks).
diagnostic_command(daemon_status, 'systemctl --user status zara-server.service').
diagnostic_command(daemon_logs, 'journalctl --user -u zara-server.service').
diagnostic_command(lease_owner_metadata, 'cat $XDG_RUNTIME_DIR/zarathushtra/zara-server.lock').
diagnostic_command(unit_restart_counter, 'systemctl --user show zara-server.service -p NRestarts --value').
remote_listener(default_endpoint, 'tcp://0.0.0.0:6060').
remote_listener(primary_transport, owner_private_ipc).
remote_listener(authentication, curve_zap).
remote_listener(client_authorization, enrolled_public_key).
remote_listener(home_manager_profile, 'unseen@flake').
remote_listener(security_state, '$HOME/.local/state/zarathushtra/security').
recovery_invariant(runtime_lease_held, stop_confirmed_owner_not_unlink_lock).
desktop_start_completion_owner('zara/desktop/controller.py', client_start_completed).
desktop_start_invariant(future_completion, queued_qt_delivery).
desktop_start_invariant(daemon_attachment, does_not_require_runtime_started_event).
desktop_start_regression_test('t/test_desktop_shell.py').

%% Verified 2026-11-28 installed-daemon crash-loop investigation
%% (run journal .prolog/runs/run-4d40380e-crash-loop.pl, worktree lease-forensics).
crash_loop_root_cause(rogue_dev_server_holds_runtime_lease).
crash_loop_amplifier(exit_2_already_running_restarts_forever_under_restart_on_failure).
crash_loop_amplifier(agent_sessions_start_unmanaged_zara_servers_that_outlive_the_session).
lease_owner_forensics(lock_metadata_carries_pid_and_started_ns).
lease_owner_forensics(owner_cmdline_resolved_from_proc_pid_cmdline).
wake_config_invariant(stt_model_must_be_a_valid_whisper_cpp_model_name).
wake_config_incident(invalid_stt_model_small_v3_turbo_edited_into_config_at_2026_11_28_20_52).
agent_session_conflict(session_dd302dcf_supervised_fork_dev_daemons_that_sigterm_the_installed_owner).
agent_session_conflict_resolution(operator_killed_session_then_installed_unit_reclaimed_lease).
restart_guard('RestartPreventExitStatus=2', applied_in_dotfiles_zara_nix_and_switched).
restart_guard_verified(behaviour, exit_2_fails_once_without_restart_scheduling).
restored_service_state(all_four_zara_units_active_with_journald_logging).
