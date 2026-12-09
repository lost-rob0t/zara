# gitea-download-artifact (vendored)

Vendored copy of https://github.com/ChristopherHX/gitea-download-artifact at
commit `75635f32b4c1c41c4b3d64e8f85210112ed4c9c7` (branch `v4`): a patched
`actions/download-artifact` v4 whose `isGhes()` returns `false`, so the
`@actions/artifact` v2 client permits Gitea/Forgejo servers instead of
aborting with `GHESNotSupportedError` before contacting them.

Why this is vendored as a local action (2026-12-08, PR #422):

- Upstream `actions/download-artifact@v4` aborts on every non-github.com
  host: the client's `isGhes()` reads `GITHUB_SERVER_URL` and throws.
- The Forgejo runner (act_runner) does not propagate user step env into
  JS-action processes (probe evidence in CI issue #383, run 508), so a
  step-level `GITHUB_SERVER_URL` override cannot neutralize the check.
- Local actions resolve on both gate hosts (GitHub Actions and Forgejo
  Actions) with no slug mirroring, and this fork needs no override.

Upgrade procedure: `git clone --depth 1 --branch v4
https://github.com/ChristopherHX/gitea-download-artifact`, confirm
`function isGhes() { return false; }` is still present in `dist/index.js`,
then copy `action.yml`, `dist/index.js`, and `LICENSE` over this directory
and update the commit reference above.
`t/test_cross_platform_evidence_gate.py::test_ci_artifact_steps_upload_on_forgejo`
enforces the contract.
