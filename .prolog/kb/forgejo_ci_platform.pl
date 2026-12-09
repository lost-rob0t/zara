% Forgejo CI platform surface (git.starintel.actor, Forgejo v17.0.2).
% Verified 2026-11-29 during PR 386 (android-ui-refresh) merge automation.

% Endpoint inventory that WORKS:
forgejo_endpoint_ok('/api/v1/repos/{o}/{r}/actions/tasks?limit=N', "task list incl. run_number, status, name; the only working per-job surface").
forgejo_endpoint_ok('/api/v1/repos/{o}/{r}/actions/runs?limit=N', "run list (id = internal db id, NOT the run_number; title/head info present)").
forgejo_endpoint_ok('/api/v1/repos/{o}/{r}/pulls/{i}/merge', "POST body {\"Do\": \"merge\"}; returns HTTP 200 and sets merge_commit_sha").
forgejo_endpoint_ok('/api/v1/repos/{o}/{r}/pulls/{i}', "state/merged/head/mergeable; mergeable reflects conflict status, NOT CI clearance").
forgejo_endpoint_ok('/api/v1/repos/{o}/{r}/commits/{sha}/status', "combined CI status; per-context statuses carry target_url + description").
forgejo_endpoint_ok('HTML job page with API token', "GET /{o}/{r}/actions/runs/{n}/jobs/{i} with 'Authorization: token' renders the page shell incl. data-run-index/data-job-index/data-locale-rerun").

% Endpoints that DO NOT EXIST on v17.0.2 (all 404):
forgejo_endpoint_missing('/api/v1/repos/{o}/{r}/actions/runs/{n}/jobs').
forgejo_endpoint_missing('/api/v1/repos/{o}/{r}/actions/tasks/{task_id}').
forgejo_endpoint_missing('/api/v1/repos/{o}/{r}/actions/tasks/{task_id}/logs').
forgejo_endpoint_missing('/api/v1/repos/{o}/{r}/actions/runs/{n}/rerun').
forgejo_endpoint_missing('/api/v1/repos/{o}/{r}/actions/runs/{n}/jobs/{i}/rerun').

% Job logs: the web AJAX route /{o}/{r}/actions/runs/{n}/jobs/{i}/logs with the
% API token returns "Not found." (actions-handler 404, not API 404) for FAILED,
% CANCELLED, and even RUNNING jobs. Log storage/reporting is broken
% instance-side; HTML job pages need a browser session (API token does not
% authenticate web routes). Consequence: CI failures on this instance are not
% diagnosable from tooling - an operator browser session is required.
forgejo_job_logs_unavailable("v17.0.2", "log storage/reporting fault; rerun web POST also requires session CSRF").

% The instance's test job is red platform-wide (2026-11 history: ~90% of runs
% failed across pushes and PRs; master head 7a81bbef itself failed CI/test).
forgejo_test_job_red_platform_wide("master 7a81bbef red; causes included stale cli_client fakes and pyswip wake-word ordering - both fixed in PR 386").

% Merge automation recipe that worked end-to-end:
forgejo_merge_recipe("POST pulls/{i}/merge {Do:merge} -> 200; then GET pulls/{i} verify merged:true + merge_commit_sha; then GET branches/master confirm head").

% Artifact transport (verified 2026-12-08 during PR 422, run-evidence pending CI).
%
% actions/upload-artifact@v4 / download-artifact@v4 bundle @actions/artifact
% v2, whose isGhes() (toolkit packages/artifact src/internal/shared/config.ts;
% same code in the v4.6.2 bundle) reads GITHUB_SERVER_URL and aborts with
% GHESNotSupportedError on any non-github.com host BEFORE contacting the
% server. The Forgejo instance does serve the artifact v4 API (docs v17.0
% advanced-features: "you must use v3 or patched v4"), so the client-side
% check is the only blocker.
artifact_transport_ghe_abort("v4 actions abort with GHESNotSupportedError on non-github.com hosts before contacting the server; isGhes() reads GITHUB_SERVER_URL (v4.6.2 bundle verified 2026-12-08)").
artifact_transport_fix("step-scoped env GITHUB_SERVER_URL: https://github.com on every artifact step; the runner-routed ACTIONS_RESULTS_URL still targets the instance and the override is a no-op on the GitHub gate host").
artifact_transport_scope_rule("the override must be step-scoped, never job/workflow-scoped: job-level would rewrite GITHUB_SERVER_URL for steps that POST to the real instance API (ci.yml failure-report curl)").
artifact_transport_rejected("@v3 is dead on the GitHub gate host and frozen upstream; christopherhx/gitea-upload-artifact is not mirrored on data.forgejo.org so its slug does not resolve on the Forgejo runner").

% Action slug resolution: bare owner/repo@ref slugs resolve against
% data.forgejo.org (t/test_ci_action_ref_portability docstring; 404s verified
% 2026-12-08 via git ls-remote). The actions org is mirrored there incl. the
% v3/v4 tags of upload/download-artifact.
artifact_slug_host("data.forgejo.org mirrors actions/* (upload-artifact v3+v4 tags, download-artifact, cache, checkout, setup-*); cachix/*, reactivecircus/*, christopherhx/* are NOT mirrored").
