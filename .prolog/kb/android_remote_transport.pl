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

% Second-turn terminal (ZARA-CHAT-ERROR/1 on Android 0.5.1, worktree
% fix/android-second-turn-terminal, 2026-12-12): the daemon's _run_turn
% publishes per successful turn ResponseText -> wire assistant.response,
% THEN AgentCompleted -> wire turn.completed. turn.completed is the
% canonical terminal behind the gateway turn.accepted barrier;
% assistant.response is a mid-turn commit event.
turn_terminal_order(daemon, assistant_response_then_turn_completed).
turn_terminal_order(client_contract, consume_through_turn_completed).

% The client returned the turn at assistant.response, stranding
% turn.completed in the dealer queue; the next submit read it as frame 0
% and failed protocol.unexpected_message ("expected turn.accepted") —
% every second message on one connection, force-reconnect each time.
% Reproduced over real CURVE ZMQ by RemoteRecoveryInteropTest's second
% same-session turn with the client fix stashed.
second_turn_poisoning(symptom, every_other_message_unexpected_message).
second_turn_poisoning(mechanism, assistant_response_early_return_leaves_turn_completed_queued).
second_turn_poisoning(recovery_path, protocol_unexpected_message_is_desyncing_reconnect).
second_turn_poisoning(regression_layers,
    'ZaraTextClientActorTest same-session second turn + RemoteRecoveryInteropTest second turn + recovery fixture assistant.response frame + device second_text_turn_same_session').

% assistant.response records/updates the turn completion: committed text
% outranks streamed text (merge 17216d943, issue #556 commit-time degrade),
% success still comes from assistant.completed/turn.completed agreement.
assistant_response_semantics(text_replaces_completion_when_nonempty).
assistant_response_semantics(terminal_activity, snapshotted_at_turn_completed).

% The strict pre-accept head is intentional and unchanged: protocol.error
% maps to a typed error, anything else fails loud as unexpected message
% (the recovery fixture's OUT_OF_ORDER arm pins it).
pre_accept_head(strict, intentional_fail_loud).

% Terminal-without-assistant-frames (2026-12-12): the daemon publishes
% turn.completed{success:false} with NO assistant frames on backend failures
% and commit-time failures (host.py publishes AgentFailed only on those
% paths), and empty-response successes gate the response frames entirely
% (if result.response). This is the daemon's NORMAL failure shape, not a
% protocol violation — the client used to throw a default
% protocol.malformed wire exception and force-reconnect.
turn_terminal_without_assistant(legal_daemon_shape, agent_failed_or_empty_response_paths).
turn_terminal_without_assistant(client_rule, failed_turn_result_empty_text_no_wire_exception).
turn_terminal_without_assistant(success_semantics, terminal_success_is_authoritative_when_no_completion_recorded).

% Multi-leg non-streaming turns publish one assistant.completed PER LEG with
% that leg's text (zara/agent/graph.py non-streaming path publishes
% stream_events.Completed per ainvoke result unconditionally; the streaming
% path gates tool-call legs out of completion publication). The desktop
% transcript consumes completions as leg boundaries with prefix-dedup or
% append merging (zara/desktop/conversation/service.py AssistantComplete
% arm) — the client mirrors that merge; no duplicate-completion throw
% remains because no impossible sequence remains.
assistant_completed_multi_leg(legal_daemon_shape, per_leg_text_leg_boundary).
assistant_completed_multi_leg(client_rule, prefix_dedup_or_append_merge).
assistant_completed_multi_leg(authority, desktop_conversation_service_leg_boundary_comment).
