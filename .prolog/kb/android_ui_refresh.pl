% Android UI refresh architecture (milestone android_ui_refresh_2026_11, head ce40e79a).
% Verified 2026-11-29: 944 unit tests + full scripts/test-android.sh gate green.

% Shared icon system: one file per icon under android/shared-ui/.../ui/icon/,
% registry + parity + distinctness contracts (ZaraIconsContractTest).
android_icon_system(dedicated_files, "ZaraIconRegistry + ZaraIconPathData; 39 vectors; distinctness enforced by test").

% Turn activity: tool.* wire events (queued/started/waiting/completed/failed/cancelled)
% decode in ZaraTextCodec with strict correlation; thoughts = assistant narration
% segments between tool runs (hidden reasoning is not on the wire).
turn_activity_model("TurnActivityTracker", "thoughts between tools + commands by tool_run_id; capped 64 blocks; summary 'n thoughts · m commands ran'").

% Remote streaming: actor exposes a turn stream listener; deltas previously dropped.
remote_streaming_fix("setTurnStreamListener", "accumulated text + live activity snapshots; withStreamingReply projects onto pending turn").

% Conversation store v3: activity blocks persisted, v1/v2 legacy readable, corrupt degrades.
conversation_store_version(3, "activity blocks bounded (64 blocks, 4k thought chars); fail-closed degrade").

% Voice loop: pure state machine drives the orb; mappers convert capture/stream/TTS signals.
voice_loop_states([idle, listening, transcribing, thinking, speaking, error]).
voice_loop_recovery("hands-free re-listen after PlaybackFinished; barge-in -> Listening; Cancel clears transcript; Error recovers via fresh StartListening").

% Voice renderers: registry + Prolog config selection; orb default; VRM seam documented.
voice_renderer_selection("config(voice_renderer, R) via effective/2; VoiceRendererConfig.resolve falls back to orb for unknown atoms").

% Projects drawer: pure projection groups conversations per project (bounded 5 rows).
projects_drawer_projection("projectDrawerItems: registration order, active highlight, recency sort, bounded sub-drawers").

% Logic workspace: Console pane (QueryConsole.lines) + Workspace Browser (LogicWorkspace.browse).
logic_workspace_surfaces("query echo + bounded solutions + honest notices; per-source load state, fact/rule counts, predicate provenance").

% Verified gates at head ce40e79a (prolog-verify observed).
ui_refresh_gate_evidence("944 unit tests; scripts/test-android.sh full gate ok (16 APKs); pytest contract+changelog+parity green").

% Activity chip expansion (2026-12-12, emulator tap-path evidence): the
% collapsed "n thoughts · m commands ran" chip toggled a plain Boolean, so
% tapping never recomposed and the thought/tool rows stayed hidden — the JVM
% state test could not catch non-reactive UI state; only the on-device tap
% path did. Presentation toggles shown by recomposition must be
% mutableStateOf-backed.
activity_chip_expansion(toggle_requires_mutableStateOf).
activity_chip_expansion(jvm_state_test_blind_spot, on_device_tap_path_covers_it).

% Chat transcript ordering (2026-12-12, operator complaint proven by the
% recovery acceptance screenshots): the chat LazyColumn's reverseLayout also
% reversed the stacking of direct item children, so each turn's assistant
% reply rendered ABOVE its user bubble (device bounds: user_top=240,
% assistant_top=101 on the unfixed build). Items with multiple children must
% wrap their content in an explicit Column so intra-item order survives the
% reversed list direction.
chat_turn_order(user_above_assistant, explicit_column_wrapper_required).
chat_turn_order(red_green_evidence, device_bounds_240_vs_101_then_fixed).

% CI state at merge time (2026-11-29): Forgejo git.starintel.actor test job is
% red platform-wide (v17.0.2, actions log APIs absent; ~85% of recent runs
% failed/cancelled across pushes AND PRs). Master head 7a81bbef itself failed
% CI/test. The branch fixed master's reproducible test failures (cli_client
% curve_client fakes, wake-words pyswip ordering) — full pytest 3289 green,
% test-all.sh ALL PHASES PASSED, AGENTIC 10/10, nix flake check green, nix
% build exit 0 locally at the PR head. Remaining blocker is Forgejo-side:
% job logs need a browser session (API 404s); requires operator inspection.
ci_blocker("forgejo_test_job_red_platform_wide", "PR 386 head d30a5eff; local gates all green; logs need web session; github push needs workflow-scope or master sync").
