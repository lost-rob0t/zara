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
