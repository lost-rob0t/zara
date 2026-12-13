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

% Push + PR double execution: a pushed PR branch fires BOTH the push event
% and the PR synchronize event with different concurrency groups, doubling
% every heavy suite on one weak runner (the contention behind four transient
% test-job failures on 2026-11-28). All five ci.yml jobs are now gated to
% pull_request || refs/heads/master (commit 3f923013); branch CI is covered
% by the PR run, master keeps direct pushes. Pinned by
% test_ci_runs_one_heavy_instance_per_change.
double_execution(push_event_plus_pr_event, self_contended_weak_runner).
single_instance_gate('pull_request || refs/heads/master').

% Slow-runner timing-window family: three distinct, remotely-verified
% constraints, each widened only on remote failure evidence, none weakening
% an assertion (deadlocks stay bounded by faulthandler_timeout, 180-300s on
% CI pytest phases since 2026-12-08; per-test watchdogs still bound hangs).
timing_window(zara1_protocol_outer_wall, '120s -> 900s', commit('2369b998'), verified_run(232, phase_7_pass)).
timing_window(zara1_tool_approvals_outer_wall, '120s -> 900s', commit('2369b998'), verified_run(232, phase_8_pass)).
timing_window(production_host_lifecycle, 'start/shutdown/join 5s -> 60s', commit('7c7c732d'), verified_run(232, phase_8_pass)).
timing_window(mcp_test_fixture_connect, '5s -> 30s, request 2s -> 10s', commit('42362e72'), verification_pending).

% Second slow-runner widening wave (2026-12-08). Remote evidence: runs
% 415/416 (master 7a56aee2) and 423/424 (PR 398) failed the same
% spawn-heavy families on the git-server runners while every failing test
% passed on a dev host and inside a faithful catthehacker container repro:
%   - security_process_chaos fork-storm join 8s -> 60s
%   - security_admin client socket timeout 1s -> 10s (production surface)
%   - packaged entrypoint shutdown 60s -> 300s
%   - context_summary drain wait 1s -> 30s, subprocess wall 60s -> 300s
%   - installed-restart wheel build 120s -> 300s, phase wall 45s -> 120s
%   - cli context runtime fixture start 5s -> 60s, client start 5s -> 60s
% Also: ci.yml failure reports now dump runner ceilings (nproc, free,
% cgroup memory/pids max+peak) into issue 383 so the next red carries
% the runner's actual limits. Reproduction evidence: full shard-0 file
% list passed in a cold catthehacker/ubuntu:act-latest container with
% nix single-user (766 passed, 1:49) - the container image and code are
% not the variable; the shared runner's budgets are.
timing_window(security_process_chaos_fork_join, '8s -> 60s', run_evidence([415, 416, 423]), reproduced_container_pass).
timing_window(security_admin_socket_timeout, '1s -> 10s', run_evidence([423, 424]), reproduced_container_pass).
timing_window(packaged_entrypoint_shutdown, '60s -> 300s', run_evidence([423]), reproduced_container_pass).
timing_window(context_summary_drain, '1s -> 30s, subprocess 60s -> 300s', run_evidence([423]), reproduced_container_pass).
timing_window(installed_restart_walls, '120s -> 300s, 45s -> 120s', run_evidence([424]), reproduced_container_pass).
% 2026-12-08 CONFIRMED with numbers (run 425 failure report, first
% ceiling-instrumented report): the git-server runner caps each job
% container at memory.max = 2147483648 (2 GiB); the shard reported
% memory.peak = 2179121152 (2.03 GiB) - pinned AT the ceiling while
% t/test_context_summary_work drained. Host itself: 20 cores, 48 GiB,
% 43 available - the ceiling is the runner's per-container memory cap,
% not load. This explains the whole red-shard saga: cgroup OOM kills
% SIGKILL the fattest spawn-heavy processes (fork-storm children
% exitcode=-SIGKILL, admin threads mid-request, sqlite locks left held,
% packaged servers rc=-9) with victims rotating by which tests co-peak
% per shard. The widening slice (8f896efa) already turned shards 0/2/3
% green; the remaining red needs the runner container memory raised
% (server-side runner config, >= 6g recommended) - no test change can
% fix a hard 2 GiB ceiling.
timing_window(cli_context_runtime_start, '5s -> 60s', run_evidence([423]), reproduced_container_pass).

% 2026-12-08 CONFIRMED with numbers (run 425 failure report, first
% ceiling-instrumented report): the git-server runner caps each job
% container at memory.max = 2147483648 (2 GiB); the shard reported
% memory.peak = 2179121152 (2.03 GiB) - pinned AT the ceiling while
% t/test_context_summary_work drained. Host itself: 20 cores, 48 GiB,
% 43 available - the ceiling is the runner's per-container memory cap,
% not load. This explains the whole red-shard saga: cgroup OOM kills
% SIGKILL the fattest spawn-heavy processes (fork-storm children
% exitcode=-SIGKILL, admin threads mid-request, sqlite locks left held,
% packaged servers rc=-9) with victims rotating by which tests co-peak
% per shard. The widening slice (8f896efa) already turned shards 0/2/3
% green; the remaining red needs the runner container memory raised
% (server-side runner config, >= 6g recommended) - no test change can
% fix a hard 2 GiB ceiling.
% 2026-12-08 CORRECTION (operator called it): run 425 shard 4's real failure
% was NOT a host-start cascade. The assert list proves the test progressed:
% first.done() ok, work.state "draining" ok, restart ok, transfer ok,
% calls == [1] ok - the summarizer callback STARTED but never completed
% (finished.wait(30) expired with release already set). Measured fact:
% identical shard-4 file list runs 15x slower on the runner (pytest wall
% 528s) vs a faithful 2 GiB-capped container repro (34s) - the same files,
% image, order. The restart-path waits now carry slow-runner margins
% (finished.wait 120s, host.join 60s) and ci.yml dumps cpu.max +
% cpu.stat throttle counters + loadavg so CPU-quota throttling is proven
% or refuted with numbers on the next run.
runner_budget_diagnosis_corrected(callback_started_never_completed, measured_15x_pytest_wall_delta).

% Failure self-reporting: the test job tees the gate log to ARTIFACT_DIR and,
% on failure, posts phase markers + log tail to issue #383 via the Actions
% token (commit 950f8303, enriched d58a6581). Forgejo v17 has NO job-log API
% route (all /logs endpoints 404) and no artifact backend, so this comment
% channel is the only machine-readable failure evidence. Verified: four
% reports landed 2026-11-28 (runs 226, 230, 232, 238).
failure_evidence_channel(issue_comment_via_actions_token).
failure_evidence_pattern('tee log + grep markers/error lines + tail, POST /issues/383/comments').

% forgejo-runner exec pitfalls (verified 2026-11-28): it is NOT a faithful
% reproduction of the real runner context. The mock pull_request event made
% every ungated step evaluate '' -> false and skip; the default container is
% node:20-bullseye (not the label's catthehacker image); FORGEJO_API_URL is
% the relative '/api/v1', crashing node actions with ERR_INVALID_URL; and
% exec cannot run while the daemon service holds ~/.cache/actcache/bolt.db
% (single-writer lock, Open timeout) - stop forgejo-runner-repo.service first.
% Postscript 2026-12-07: that desktop runner service was registered on the
% live instance with a job-matching label and stole zara CI jobs (see
% forgejo_ci_platform.pl rogue_local_runner/2); the operator ordered it
% removed - service stopped and disabled. Do not re-enable it for exec
% experiments without unregistering the label first.
exec_mode_not_faithful(mock_event_skips_steps).
exec_mode_not_faithful(default_image_node20_bullseye).
exec_mode_not_faithful(relative_api_url_breaks_node_actions).
exec_mode_bolt_db_conflicts_with_running_daemon.

% Run lookup pitfall: the org workflow and the CI workflow share the commit
% title for one push, so run lookup BY TITLE returns the wrong run (bit twice:
% runs 16057, 16113 are org runs that shadow CI runs). Identify CI runs by
% JOBS (a run containing a job named 'test'), never by title.
run_lookup_by_title(collides_across_workflows).
run_lookup_by_jobs(reliable).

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

% ---- Runner landscape update 2026-11-30 (supersedes the single-runner
% facts above on capacity and attribution, not on local runner config) ----
% Jobs are claimed by whichever runner offers the matching label. The
% jobs API does not expose the runner name; attribution came from the
% job-page HTML ("runner <name> (<uuid>)") for runs 386/387.
%   - source-build-ubuntu-latest: remote build runner, claimed the
%     2026-11-30 ci.yml test job AND both android-latest 24s failures;
%     capacity 10 per user report (unverifiable without admin scope).
%   - arh-repo-runner: local forgejo-runner-repo.service, capacity 1
%     (config untouched since 2026-09-06), labels [nix host
%     ubuntu-latest:docker catthehacker], timeout 3h.
%   - arh-host-runner: local, labels [nix host] only, capacity 1.
% The instance-side ~3h job timeout applies to every runner; runner-side
% timeout config varies. Evidence the new runner exists: two jobs created
% the same second (2026-11-30T18:12:01Z) ran concurrently - impossible on
% the local capacity-1 daemon.
runner_claiming_zara_ci('source-build-ubuntu-latest', remote, capacity_10_user_reported, provenance('user statement 2026-11-30; jobs-page HTML runs 386/387')).
runner_local('arh-repo-runner', forgejo_runner_repo_service, capacity_1, labels([nix, host, 'ubuntu-latest:docker-catthehacker'])).
runner_local('arh-host-runner', forgejo_runner_service, capacity_1, labels([nix, host])).
runner_attribution_channel(jobs_page_html).
runner_oom_signature(sigkill_minus_nine, gradle_daemon_disappeared, truncated_log, missing_failure_report).
runner_capacity_reality(slots_10, host_memory_insufficient_for_concurrent_heavy_jobs).
concurrency_tempering(shared_group_zara_gate, pytest_max_parallel_2, nightly_chained_needs_graph).

% --- Verified 2026-12-01: plugin catalog PR #394 CI evidence ---
forgejo_ci_known_flake('t/test_server.py::test_supervisor_shutdown_cancels_active_runtime_turn',
    submit_wall_0_5s_under_shared_runner_load, startup_degraded_warning_precedes_timeout).
forgejo_ci_preexisting_red(master_18e90575, [daemon_lifecycle_security_scripts, pytest_shard_4, android_latest_build]).
forgejo_ci_merge_rule(operator_authorized_merge_allowed, when_single_failure_is_pre_existing_master_red_and_passes_locally_at_head).
forgejo_ci_shard_load_effect(seven_concurrent_jobs_on_source_build_ubuntu_latest, job_duration_60m_vs_53m_baseline).

% Verified 2026-12-08: android-latest run 444 (b5416def) and twelve
% predecessors (388/394/397/400/402/406/408/410/413/415/435/439) died at
% the same site: the combined gradle invocation compiled and assembled
% all fifteen APKs while both interop fixtures stayed resident beside
% the gradle daemon and a second Kotlin compile daemon JVM.
android_latest_oom_kill_site(gradle_combined_phase, org_core_compile_kotlin).
android_latest_oom_fix(fixture_teardown_before_assembly, scripts_test_android).
android_latest_oom_fix(kotlin_in_process_ci, android_latest_gradle_opts).
regression_test(android_gate_memory_contract, 't/test_android_gate_memory_contract.py').

% Verified 2026-12-08: fast-gates failure reports (PR #411, runs
% 449/451/453) came back EMPTY on issue #383 because the "Report failure
% summary" step only greps $ARTIFACT_DIR/test-fast.log; a death in
% checkout, exact-source, whitespace, or Install Nix leaves no log at
% all. Fix: Install Nix tees to artifacts/install-nix.log and the report
% includes its tail (or names the pre-install death); pinned by
% t/test_ci_action_ref_portability.py::test_fast_gates_capture_the_install_log.
fast_gates_report_gap(report_step_only_read_test_fast_log, pre_test_fast_deaths_invisible).
fast_gates_report_fix(install_log_tee_plus_report_tail, 'ci.yml @ 3397d672').

% Verified 2026-12-08: the single-user install path previously only
% emptied build-users-group; the operator's container recipe also needs
% the nixbld group to exist with the invoking user as a member. The
% script now provisions both (guarded, best-effort) before install;
% pinned by test_single_user_install_provisions_the_build_group.
single_user_install_recipe(groupadd_system_nixbld_plus_gpasswd_a, 'scripts/install-nix-portable.sh @ 3397d672').

% Verified 2026-12-08: releases.nixos.org publishes install.sha256 as a
% BARE digest (no "hash  filename" line), so sha256sum -c needs the
% standard line rebuilt before verifying the pinned installer.
nix_installer_checksum(bare_digest_format, rebuild_line_before_sha256sum_c).

% Forgejo v17 fact (reconfirmed): no job-log/rerun API (404); verdicts
% come from /api/v1/repos/nsaspy/zara/commits/<head>/status plus #383
% report comments - so report completeness is the only failure evidence
% channel for pre-test-fast step deaths.
forgejo_ci_evidence_channels([commit_status_api, issue_383_report_comments]).

% Verified 2026-12-08 (review 21716 fix round): the fast-gates first shell
% step resets $ARTIFACT_DIR (rm -rf before mkdir, before the Install Nix
% tee), so a reused self-hosted workspace cannot feed the failure report a
% prior run's install-nix.log or test-fast.log as this run's evidence.
% Pinned by test_fast_gates_run_starts_from_a_fresh_artifact_dir.
fast_gates_artifact_dir_reset(first_shell_step_rm_rf_before_mkdir, 'ci.yml @ 535e5c2f').

% Verified 2026-12-08 (review 21716 finding 2): master-era ledgers carry
% claim/6 and claim_released/4 with an ISO-timestamp last argument; the
% claim/7 allowlist degraded such a file to error while ProjectKB.__init__
% discarded the load report, silently dropping all history on upgrade.
% The loader now migrates legacy terms as data: claim/6 -> occurrence 0,
% a timestamped release cancels occurrence 0; new claims start at 1
% (next_claim_occurrence/4 counts prior claims), so 0 never collides.
% Pinned by test_legacy_master_ledger_loads_with_claims_as_left.
legacy_claim_migration(claim6_to_occurrence0, 'modules/project_kb.pl @ 5e7e46b1').
legacy_claim_migration(new_occurrences_start_at_1, next_claim_occurrence_count_plus_1).

% Verified 2026-12-08: slice numbers are only unique inside their own
% milestone. open_task/3 matches task(Id, Slice, ...) against the ACTIVE
% milestone's slice list, so an orphaned task fact in a closed milestone
% whose slice number collides with an active slice is counted as open and
% can only be cleared by recording its done/3 (append-only; superseded_task/2
% documents the move). Keep slice numbering collision-aware or expect this.
slice_number_scope(per_milestone_only, open_task_matches_colliding_slices).

% Verified 2026-12-08: unquoted digit-leading atoms (e.g. 697a7a5a) in
% done/3 facts are a Prolog syntax error that swipl recovers from at load,
% so the record silently vanishes from queries while the closed milestone
% hides the loss. Always quote commit SHAs in ledger facts.
ledger_atom_quoting(quote_commit_shas, digit_leading_atoms_fail_parse_silently).

% Verified 2026-12-08 (run 454, head 9ba20a5b): the phase-split +
% in-process-Kotlin mitigation did NOT clear the kill. Phase 1's unit
% tests still compile every module (testDebugUnitTest), so the daemon
% died at :org-core:compileDebugKotlin with both fixtures resident,
% same ~2min-into-compile signature as runs 388-447. The kill condition
% is compile work resident beside the two server stacks; heap caps and
% JVM count are secondary.
android_latest_oom_kill_condition(compile_beside_resident_fixtures, verified_run(454)).
android_latest_oom_fix_iter2(assemble_before_fixtures_start, scripts_test_android).
android_latest_oom_fix_iter2(failure_report_carries_ceilings, android_latest_report_step).

% --- Prolog CI planner (2026-12-09, branch feat/ci-prolog-planner) ------------
% Run 497 (PR 419 head db4b3a39, 2026-12-08) spent the whole zara-gate
% lock slot on a KB-only commit: +10 lines in
% .prolog/kb/agent_tool_domains.pl re-ran fast-gates, all six pytest
% shards and the security battery. Measured on that run: 8 jobs, summed
% compute 31:19, wall span 8:56 (warm runner store; cold-store runs of
% the same battery historically take 30-90+ min per shard).
run497_kb_only_commit_recomputed_everything(db4b3a39, eight_jobs_compute_31m19s_wall_8m56s).

% The planner: kb/ci_policy.pl facts (surface domains x gate
% requirements) + modules/ci_planner.pl pure logic, consulted by the
% ci.yml plan job through the swipl CLI. Protocol: rows
% row(Gate,bool) printed as KEY=true/false; exit 0 on success; throw or
% unparseable output -> the job writes all-true outputs and a
% planner-fallback-full-battery summary (fail closed).
ci_planner_protocol(swipl_cli, rows_projected_to_job_outputs).
ci_plan_job_fallback(all_gates_true, planner_error_or_unparseable_output).

% Gate semantics pinned by t/test_ci_planner_contract.py:
% KB/.zara/.prolog surfaces -> prolog_gates only (module load, resolver
% corpus, planner + prolog contract pytest); python surfaces -> full
% battery (the focused prolog tests run inside the shards, so no
% separate prolog job for them); docs -> no gate job; unknown surfaces
% and empty diffs -> every gate. Tiering is a workflow concern: the
% pytest shards and security scripts run only on master pushes because
% agents run the full battery pre-push via the hook.
ci_planner_gate_semantics(knowledge_surfaces_prolog_gates_only).
ci_planner_gate_semantics(python_surfaces_full_battery).
ci_planner_gate_semantics(docs_no_gate).
ci_planner_gate_semantics(unknown_or_empty_fails_closed).
ci_planner_tier_rule(pytest_and_security_merge_only).

% Measured alternative for the run-497 change: the planner selects
% prolog_gates only; scripts/test-prolog-gates.sh (nix develop) ran
% 12s warm locally; the plan job itself is nix-free (apt swipl + git).
prolog_gate_script_wall_warm(seconds(12), scripts_test_prolog_gates).
plan_job_off_nix(apt_swi_prolog_nox).

% --- PR 426 live measurement (2026-12-09, run 541, head 1bc79860) ------------
% First planner-driven run on the forgejo instance. Job shape exactly as
% designed: prolog CI plan (nix-free, 1:21) -> fast regression phases
% (2:43) + prolog phase gates (0:29); the pytest shards and the security
% battery were merge-only skips (absent). Old-style comparison points:
% run 497 (8 jobs, 31:19 compute, 8:56 wall, KB-only commit), run 516
% (29:08), run 519 (25:46). The planner tier cut this CI-touching diff to
% 4:33 summed compute (6.9x less than 497); a KB-only diff runs just plan
% + prolog gates (~1:50 compute, no python suite at all).
planner_run_measured(run_541, pr_426, head_1bc79860, three_jobs_compute_4m33s_wall_4m07s).
planner_speedup_vs_run497(compute_6_9x_less, kb_only_would_be_compute_1m50s).
merge_tier_skips_observed(pytest_shards_absent, security_scripts_absent, run_541).

% Measured 2026-12-09 (run 479 ceilings dump, head db55b8db): the
% ubuntu-latest job container is cgroup-capped at exactly 2 GiB —
% memory.max 2147483648, memory.peak 2151587840. The host has 48 GB;
% the cap is per-container on the remote runner. Phase A (assembly,
% zero fixtures) alone crossed it with a 1536m daemon. Both local
% runners (arh-host-runner, arh-repo-runner) were inactive; android
% jobs run on the remote 2 GiB runner.
runner_container_memory_ceiling(two_gib, verified_run(479)).
android_latest_budget(assembly, daemon_1g_workers_2).
android_latest_budget(fixture_free_tests, daemon_768m_one_worker).
android_latest_budget(single_fixture_interop, daemon_512m_one_worker).
% Run 511 lesson: sizing must be EXPORTED. Plain shell GRADLE_OPTS
% assignments are invisible to gradle, which then honors
% android/gradle.properties (-Xmx2g) and dies at the 2 GiB wall.
android_latest_budget(transport, exported_env_var_not_shell_assignment).

% Verified 2026-12-09 (run 572 full job log, head e569929d): the exported
% sizing DOES reach the daemon - its daemonOpts show -Xmx1g - yet the wall
% still killed it seconds into :org-core:compileDebugKotlin |
% :app:checkDebugDuplicateClasses (memory.peak 2151993344). Runs 509-572
% share the signature. Local MemoryMax=2G cgroup repro attribution: the
% GRADLE_OPTS -D kotlin.compiler.execution.strategy=in-process flag never
% reaches the Kotlin Gradle plugin (PropertiesProvider reads
% gradle.properties, not client system properties), so every CI run
% spawned an UNBOUNDED Kotlin compile daemon beside the gradle daemon -
% three JVMs at the wall: client ~140m, gradle daemon ~1.3g, Kotlin
% daemon ramping to its gradle.properties -Xmx1536m sizing. Heap tunings
% could never fix a second-JVM problem. The pinned gradlew launcher
% parses GRADLE_OPTS through xargs -n1 + sed escaping + eval: quoted
% values survive as one argument; its DEFAULT_JVM_OPTS caps the client
% JVM at -Xmx64m. Measured sizings under MemoryMax=2G (warm cache,
% forced recompilation): in-process Kotlin in a single compile+assemble
% invocation dies (daemon RSS 1966m); a 384m Kotlin daemon beside a 768m
% gradle daemon dies at the dex phase (2187m aggregate, idle-JVM RSS
% never shrinks); the shipped split fits at ~1.6 GiB peak - compile-only
% invocation then assemble-only invocation, in-process Kotlin via
% gradle.properties, 1g SerialGC daemon, one worker. Idle Kotlin daemons
% park their RSS through the whole build, so killing or sizing them
% mid-build is not viable; separating compile and assemble in time is.
android_latest_oom_kill_condition(aggregate_anon_footprint_exceeds_two_gib, verified_run(572)).
android_latest_oom_kill_condition(unbounded_kotlin_daemon_beside_gradle_daemon, reproduced_local_memory_max_2g).
android_latest_oom_fix_iter4(in_process_kotlin_via_gradle_properties, android_gradle_properties).
android_latest_oom_fix_iter4(compile_then_assemble_phase_split, scripts_test_android).
android_latest_oom_fix_iter4(daemon_serial_gc_one_worker_all_phases, scripts_test_android).
android_latest_budget(compile_phase, daemon_1g_serial_gc_one_worker).
android_latest_budget(assembly_phase, daemon_1g_serial_gc_one_worker).
android_latest_budget(fixture_free_tests, daemon_768m_serial_gc_one_worker).
android_latest_budget(single_fixture_interop, daemon_512m_serial_gc_one_worker).
android_latest_budget(gradle_client_jvm, launcher_default_xmx64m_not_sized).
android_latest_budget(jvmargs_quoting, single_quoted_multiflag_value_survives_launcher_parsing).
android_latest_memory_repro(systemd_run_memory_max_2g_local, conservative_forced_recompile_before_ci).

% 2026-12-13 RESOLUTION (runs 789/793/796 escalation): the shard-2 30s stall
% at the first host.submit was NOT the 2 GiB ceiling - the failing shard
% reported memory.peak 864 MB with zero cpu.stat throttling. The stall was
% ChatRecordStore reconciliation: every ListPeerChats/ReadPeerChat dispatch
% re-projected up to MAX_CHAT_LIST (200) conversations with a blocking
% os.fsync per record on the runtime loop thread; under runner I/O
% contention that fixed block exceeded any budget (5s, then 30s via #575).
% Fix: projection writes dropped fsync (rebuildable seam; the
% ConversationStore owns durability) and record_conversation skips
% unchanged records. The daemon-lifecycle miss
% (test_supervisor_shutdown_cancels_active_runtime_turn) carried 0.5s/1.0s
% budgets in the family already widened 5s->60s on run 232; widened to 30s.
chat_record_reconciliation_stall(fsync_per_projection_record_on_loop_thread, fixed_non_fsync_skip_unchanged).
supervisor_shutdown_budget_widened(one_second_to_thirty_seconds, run_evidence([789, 793, 796])).
% The remaining runner-side ceiling: the source-build ubuntu-latest runner
% caps each job container at --memory=2g (infra repo
% modules/forgejo-runner.nix); the cap was sized when the guest had 16 GiB
% (2026-09-08 OOM wedges) and the guest now runs 48 GiB. Operator raises it
% to 6g for ubuntu-latest; measured shard peak 2.03 GiB pinned AT the
% ceiling (run 425).
runner_memory_cap_raise_needed(source_build_ubuntu_latest, two_gib_to_six_gib).

% 2026-12-13 CONFIRMATION: the fix chain went fully green on master.
% 2216c29e: all 13 contexts success (plan, fast-gates, six shards, prolog
% gates, daemon-lifecycle, discord publish, plus the release workflow's
% strict version context + immutable release mint). 6cd839cb: all 10 CI
% contexts success. Run 798 ceilings dump shows memory.max 6442450944 -
% the 6g runner cap live in CI; shard 0 (chat-list home) green for the
% first time since the escalation; run 800 daemon-lifecycle green twice.
ci_383_confirmation_head(fully_green_runs, [2216c29e, 6cd839cb]).
% NEW failure shape observed on run 800 shard 2 (test_customization_
% diagnostics 5s victim): pytest COMPLETED (923 passed, 1 failed) and the
% process was SIGKILLed (exit 137) during teardown; the runner stayed
% wedged ~50 min before failing the job through and the failure-report
% step could not run (container dead, continue-on-error swallowed it), so
% no ceilings dump exists for that run. If a future red shows "job ran
% ~60 min but pytest summary already printed", look at the runner cleanup
% path and capture the container's docker inspect before it is removed.
runner_teardown_sigkill_wedge(observed_run(800, shard_2), no_failure_report_captured).
