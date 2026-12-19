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

% 2026-12-07: a LOCAL desktop forgejo-runner (forgejo-runner-repo.service,
% user systemd unit, name arh-repo-runner id 11) was registered on
% git.starintel.actor carrying the ubuntu-latest:docker label that ci.yml
% jobs request, so repo CI jobs could silently land on a shared desktop
% host instead of the server-provided runners. Signature of a
% desktop-runner job: spawn-heavy tests fail (fork-storm children stuck,
% admin-socket recv timeouts, packaged-server SIGKILL rc=-9, sqlite locks
% from killed processes) while the identical files pass on the host.
% Victims rotate per scheduling, so it masquerades as flakiness; master
% runs 415/416 and PR runs 412/414/423 all mixed red/green shards from
% this. The operator ordered it killed: service stopped + disabled
% 2026-12-07; reruns now go to the server runners only.
rogue_local_runner(removed_2026_12_07, ubuntu_latest_label_stole_zara_jobs).

% Merge automation recipe that worked end-to-end:
forgejo_merge_recipe("POST pulls/{i}/merge {Do:merge} -> 200; then GET pulls/{i} verify merged:true + merge_commit_sha; then GET branches/master confirm head").

% Artifact transport (verified 2026-12-08 during PR 422 via live probes on
% the instance; probe evidence posted to CI issue #383).
%
% actions/upload-artifact@v4 / download-artifact@v4 bundle @actions/artifact
% v2, whose isGhes() (toolkit packages/artifact src/internal/shared/config.ts;
% same code in the v4.6.2 bundle) reads GITHUB_SERVER_URL and aborts with
% GHESNotSupportedError on any non-github.com host BEFORE contacting the
% server. The Forgejo instance does serve the artifact v4 API end-to-end:
% probe run 504 invoked the real v4 client manually and uploaded +
% downloaded an artifact with exit 0 (CreateArtifact 200 with a signed
% upload URL on git.starintel.actor).
artifact_transport_ghe_abort("v4 actions abort with GHESNotSupportedError on non-github.com hosts before contacting the server; isGhes() reads GITHUB_SERVER_URL (v4.6.2 bundle verified 2026-12-08)").
artifact_transport_transported_ok("Forgejo 17.0.2 serves the artifact v4 API: manual v4 client upload/download round-trip exit 0 (probe run 504); ACTIONS_RESULTS_URL is the runner proxy, signed blob URLs point at the instance").

% act_runner env gap: user-defined step env reaches run: shell steps but NOT
% JS-action processes (probe run 508: a run: step override printed github.com
% while a local JS action with the same step env still saw the runner URL).
% A step-level GITHUB_SERVER_URL override therefore cannot neutralize the
% client-side abort in real artifact steps.
act_runner_env_gap("user step env does not propagate into JS-action processes (probe run 508); run: shell steps do get step env").
artifact_transport_fix("artifact steps use the vendored Gitea-compatible v4 fork as local actions ./.github/actions/gitea-upload-artifact and ./.github/actions/gitea-download-artifact; the fork patches isGhes() to return false, local paths resolve on both gate hosts, and no override is needed").
artifact_transport_rejected("@v3 is dead on the GitHub gate host and frozen upstream; christopherhx fork slugs are not mirrored on data.forgejo.org so owner/repo@ref does not resolve on the Forgejo runner; step env override is dead because of act_runner_env_gap").
artifact_transport_provenance("vendored from ChristopherHX/gitea-upload-artifact@81f940d004763f986ba3582c007fd842dd5cb0d7 and ChristopherHX/gitea-download-artifact@75635f32b4c1c41c4b3d64e8f85210112ed4c9c7 (branch v4); upgrade = re-clone branch v4, verify function isGhes() still returns false in dist/index.js, copy action.yml + dist/index.js + LICENSE; contract enforced by t/test_cross_platform_evidence_gate.py::test_ci_artifact_steps_upload_on_forgejo").

% Action slug resolution: bare owner/repo@ref slugs resolve against
% data.forgejo.org (t/test_ci_action_ref_portability docstring; 404s verified
% 2026-12-08 via git ls-remote). The actions org is mirrored there incl. the
% v3/v4 tags of upload/download-artifact.
artifact_slug_host("data.forgejo.org mirrors actions/* (upload-artifact v3+v4 tags, download-artifact, cache, checkout, setup-*); cachix/*, reactivecircus/*, christopherhx/* are NOT mirrored").
% Local actions (uses: ./path) resolve on this runner after actions/checkout
% (probe run 508 executed a local JS action successfully).
