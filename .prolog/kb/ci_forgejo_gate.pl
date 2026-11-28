% Forgejo CI gate — verified root causes and contracts for the red CI/CD
% blocker (issue #383, PR #384).
% Provenance: session 2026-11-28; evidence runs 209/210-212 on
% git.starintel.actor/nsaspy/zara; head c3f18ece.

% actions/upload-artifact@v4 detects a non-GitHub server and aborts with
% GHESNotSupportedError AFTER every test has passed, vetoing green jobs.
% The instance (Forgejo 17.0.1) has never stored an artifact: the
% repo-wide actions artifact API returns [].
artifact_action_v4_incompatible(forgejo_17_0_1, ghes_not_supported_error).
artifact_api_instance_wide_empty(verified_2026_11_28).

% Consequence: any job whose success depends on artifact delivery is
% structurally always-red on this instance. The dual-surface screenshot
% gate therefore renders desktop fixtures deterministically from the
% exact source SHA inside the android job and validates both manifests
% in-job (validate-ui-evidence.py fails closed on missing manifests).
dual_surface_evidence(in_job_android_gate).
evidence_job_artifact_transport(removed).

% Workflow contract tests pin the invariants; all three were demonstrated
% RED against pre-fix master (10 fatal artifact lines + 60s readiness).
regression_test(artifact_steps_best_effort, 't/test_cross_platform_evidence_gate.py::test_ci_artifact_steps_are_best_effort_on_forgejo').
regression_test(evidence_without_artifact_transport, 't/test_cross_platform_evidence_gate.py::test_ci_dual_surface_validation_does_not_depend_on_artifact_transport').
regression_test(cold_nix_readiness_window, 't/test_cross_platform_evidence_gate.py::test_android_interop_fixtures_allow_cold_nix_readiness').

% The shared runner is local: forgejo-runner 13.1.0, user unit
% forgejo-runner-repo.service, capacity 1, labels [nix host ubuntu-latest],
% job workdirs under ~/.cache/act. Wedge symptom: one "connection reset
% by peer" during polling followed by zero fetch attempts for hours while
% runs sit in waiting/blocked; a service restart recovers immediately.
runner_local('forgejo-runner-repo.service', capacity_1).
runner_wedge_symptom(connection_reset_then_silent_poller).
runner_recovery(systemctl_user_restart).

% Android gate fixture readiness needs minutes, not 60s: cold nix develop
% on the runner copies store paths from cache.nixos.org while the window
% closes; readiness loops use seq 1 7200.
fixture_readiness_budget(cold_nix, seq_7200).

% Forgejo v17 API quirks (verified with an authenticated tea token):
% /actions/runs/{id}/jobs works WITH auth (issue #383 evidence was
% gathered unauthenticated); run ids in the API differ from run numbers
% in html_url (jobs/logs key on the internal id); no rerun API; the
% tasks/{id}/logs endpoint 404s; job logs need the web session.
forgejo_api(jobs_endpoint_requires_token).
forgejo_api(run_id_ne_run_number).
forgejo_api(no_rerun_endpoint).

% Local gate evidence at head c3f18ece: scripts/test-all.sh 13/13 phases
% (3289 pytest tests), contract tests 21 passed.
gate_evidence(c3f18ece, all_phases_passed).
