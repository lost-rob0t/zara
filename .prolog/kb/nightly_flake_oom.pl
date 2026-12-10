% Nightly flake-gate OOM — verified root cause and the sharded fix
% (Forgejo issue #392, p0 bug "Fix nightly ci").
% Provenance: nightly run 665 / job 24841 (head 0f9f0e90, 2026-12-10,
% log: pytest exit 137 at 59% of the suite), Forgejo Actions tasks API
% run history (runs 665/670 same day), runner memory measurement in
% run 425 (see ci_forgejo_gate.pl), install-nix-portable.sh source.

% scripts/install-nix-portable.sh writes max-jobs = auto into the
% runner's nix.conf, so `nix flake check` builds every check and
% package derivation concurrently (~10 at once on the multi-slot host)
% inside ONE job container.
nightly_oom_cause(flake_check_max_jobs_auto, ten_concurrent_builders_one_container).

% The runner caps each job container's memory (2 GiB measured, run 425).
% The monolithic suite process exceeds that budget under concurrency.
suite_execution(monolithic_single_process, exceeds_container_budget_under_ten_concurrent_builders,
                nightly_665_flake_check_pytest_exit137_at_59pct).

% Run 665's deep-regression job did NOT OOM: the monolithic suite
% passed BOTH hash seeds (4591 passed, 10 skipped per job logs
% 24843/24844) and the job failed because tee could not create
% $ARTIFACT_DIR/deep-regression.log under pipefail (same missing
% mkdir the flake-gates job hit). Solo the monolithic process fits the
% container budget (~1.7 GiB peak measured locally against the 2 GiB
% ceiling) but leaves no headroom for even one concurrent builder -
% which is why the flake check OOMed the moment max-jobs = auto
% co-scheduled ten builders beside it.
deep_regression_665(suite_passed_both_hash_seeds, '4591 passed, 10 skipped').
deep_regression_665(job_failure_cause, tee_missing_artifact_dir_under_pipefail).
monolithic_suite_solo(fits_container_budget, measured_1_7gib_local, no_concurrency_headroom).
suite_execution(shard_six_way, fits_container_budget,
                run_670_all_six_shards_success_same_day).

% The fix (branch fix/392-nightly-ci): the flake carries the suite as
% six sharded checks partitioned at eval time exactly like
% scripts/pytest-shard.py (sorted t/test_*.py, round-robin over 6); the
% nightly flake check runs with --max-jobs 1 so only one shard-grade
% builder occupies the container; hydra excludes the shards under the
% same network-bound rule as commit 118685e8c.
fix(pytest_shard_checks_in_flake, 'pytest-0..5', partition_equals_shard_script).
fix(nightly_flake_check_bound, '--max-jobs 1', pinned_by_contract_test).
fix(nightly_flake_gate_artifact_dir, mkdir_before_tee, failure_report_reachability).
hydra_exclusion(shard_names, ['pytest-0','pytest-1','pytest-2','pytest-3','pytest-4','pytest-5'], network_bound_suite).

% Coverage invariant: nothing was dropped. Every t/test_*.py still runs
% inside `nix flake check`, split across pytest-0..5 instead of one
% process; the ci.yml shard contract was not touched.
coverage(flake_check_suite, complete_partition, six_shards_no_gap_no_overlap).

regression_test(nightly_memory_contract, 't/test_nightly_flake_gate_memory_contract.py').
regression_test(hydra_shard_exclusion, 't/test_hydra_distribution_contract.py::test_root_flake_exposes_hydra_jobs_surface').

% Nix flake evaluation reads the TRACKED tree only: untracked
% t/test_*.py files are invisible to eval-time readDir while the shard
% script sees them, so the partition-equivalence proof
% (nix eval pytest-<i>.PYTEST_FILES vs scripts/pytest-shard.py) is only
% meaningful at a committed head.
invariant(flake_partition_equivalence_requires_committed_head).

% Structured attrs are off for these runCommand derivations
% (__structuredAttrs = false), so PYTEST_FILES exports into the builder
% environment and the shard builder runs pytest on the file list.
invariant(pytest_shard_builder_uses_exported_pytest_files_env).

% The suite stays network-bound: t/test_web_tools.py dials 8.8.8.8:443
% directly, so inside a sealed build sandbox that one test fails
% (KeyError: 'server_hostname' - create_connection dies before the
% recording wrapper) while the other 812 tests of its shard pass. This
% is the pre-existing property the hydraJobs exclusion documents ("the
% network-bound test suite"); CI owns the network gate inside nix
% develop, and the nightly runner auto-disables sandboxing (run 665
% log), so the shards gate with network exactly where the nightly runs.
network_bound('t/test_web_tools.py::test_pinned_https_connection_keeps_tls_identity_on_hostname', external_probe_8_8_8_8_443).
sandbox_property(nightly_runner, auto_disabled, run_665_log_line_485).
sandboxed_local_flake_check(single_known_failure, pytest_2_web_tools_only).

