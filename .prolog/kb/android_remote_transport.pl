% Android remote text-session transport — verified 2026-12-09 from two
% ZARA-CHAT-ERROR/1 captures at source_sha 771b40c2 (worktree
% fix/chat-unexpected-message).
%
% Capture 1 (03:54Z, remote): protocol.unexpected_message at
% ZaraTextClientActor.submitTextInternal:292 — the first frame after
% turn.submit was neither turn.accepted nor protocol.error.
% Capture 2 (04:09Z, auto): protocol.server_error at :284 — the server
% itself replied protocol.error to the turn submit.

% The actor serializes every operation on one executor thread over one
% shared dealer queue; any operation that abandons the queue on
% timeout/failure without reporting a session-desyncing typed failure
% leaves its late reply queued, and that reply becomes the NEXT turn's
% first frame — which fails closed as protocol.unexpected_message and
% tears the session down.
text_client_invariant(shared_queue_per_dealer, single_executor_serializes_operations).
text_client_invariant(first_frame_after_turn_submit, turn_accepted_or_protocol_error_only).
text_client_invariant(abandoned_reply, must_report_desyncing_failure).

% reportConnectionFailureIfCurrent is the one teardown trigger; the
% controller (clientReportedFailure) disconnects and reconnects with a
% fresh dealer, which is what clears a poisoned queue.
text_client_failure_reporting(submit_text, reportConnectionFailureIfCurrent).
text_client_failure_reporting(voice_command, reportConnectionFailureIfCurrent).
text_client_failure_reporting(connect, controller_disconnect_on_connect_failure).
text_client_failure_reporting(plugin_catalog, reportConnectionFailureIfCurrent).
% plugin_catalog was the last operation without it — fixed 2026-12-09
% (ZaraTextClientActor.pluginCatalogInternal + ZaraOperation.CATALOG).

% Capture-1 root cause chain.
plugin_catalog_timeout_poisoning(symptom, protocol_unexpected_message_expected_turn_accepted).
plugin_catalog_timeout_poisoning(mechanism, catalog_timeout_5s_leaves_plugin_catalog_completed_queued).
plugin_catalog_timeout_poisoning(recovery_path, transport_timeout_is_desyncing_reconnect_fresh_dealer).
plugin_catalog_timeout_poisoning(regression_layers,
    'ZaraTextClientActorFailureReportTest + RemoteRecoveryInteropTest arm LATE_CATALOG').

% Capture-2 class: server actively rejected the submit; the wire
% server_code (runtime_error, invalid_command, server_backpressure, ...)
% is the actionable field and now survives into snapshots as server_code=.
chat_error_snapshot_field(server_code, zarawireexception_server_code).
chat_error_snapshot_privacy(server_code_allowed, bounded_wire_token_not_free_text).
chat_error_snapshot_privacy(cause_message_forbidden, exception_text_is_private).

% Diagnostics reading rule: cause_code=invalid_argument in a capture is
% the generic IllegalArgumentException classifier (ZaraWireException
% extends it) and carries no signal beyond cause_class; the typed code=,
% server_code=, and frame_0 line number are the real triage surface.
chat_error_capture_triage(cause_code_invalid_argument, no_extra_signal).
chat_error_capture_triage(triage_surface, code_server_code_and_frame_0_line).
