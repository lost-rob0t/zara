% Forgejo -> Discord announce plumbing — repo events and Actions results
% reach the operator's Discord channel.
% Provenance: session 2026-12-08, operator directive (webhook URL supplied
% out-of-band); contract test t/test_discord_notify_workflow.py.

% Forgejo v17.0.2 delivers every repo event (pushes, PRs, issues,
% releases, everything) to the operator Discord channel through a repo
% webhook. The webhook URL is a secret held outside git: the user-global
% discord-notify config file plus the DISCORD_WEBHOOK_URL Actions secret
% on Forgejo and the GitHub mirror (lost-rob0t/zara).
forgejo_webhook(zara, discord, 'nsaspy/zara').

% Actions results publish through always() notify-discord jobs that fold
% every needed job's needs.<job>.result into one PASS/FAIL verdict
% (success/skipped pass) and post it with jq + curl and mentions
% disabled; no secret configured means skip quietly.
notify_job(ci).
notify_job(nightly).
notify_job(android_latest).

% Agents announce big tasks (start and finish) and major progress with
% the global discord-notify skill; messages are one short factual line
% with an issue/PR/commit reference and carry no credentials, transcript
% content, private paths, or webhook URLs.
announce_skill(zara, 'discord-notify').
announce_policy(big_task_start_and_finish).
announce_policy(major_progress).
announce_policy(sanitized_messages_only).

regression_test(discord_notify_jobs, 't/test_discord_notify_workflow.py::test_notify_discord_needs_every_other_job').
regression_test(discord_notify_secret_mapping, 't/test_discord_notify_workflow.py::test_notify_discord_maps_the_secret_and_every_needed_result').
regression_test(discord_notify_script_contract, 't/test_discord_notify_workflow.py::test_notify_discord_script_skips_without_secret_and_gates_delivery').
regression_test(no_webhook_literal_in_workflows, 't/test_discord_notify_workflow.py::test_no_workflow_embeds_a_discord_webhook_url').
