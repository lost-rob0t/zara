% Agent steering (mid-generation input queue) — desktop + android mirror.
% Sources: feat/agent-steering branch, commits 8d2f00f3 (desktop),
% ac46387e (docs), 7ff809b8 (android); gap record wiki/agent-steering.org;
% AGENTS.md desktop/android UI mirroring directive.

% Desktop ---------------------------------------------------------------------

desktop_steering_contract(queue_above_composer, ['zara/desktop/windows/quick.py', 'zara/desktop/windows/chat.py']).
desktop_steering_guard_replaced(active_turn_or_pending_request_enqueues_instead_of_silent_drop).
desktop_steering_service_api([enqueue_steering, steering_entries, remove_steering, pop_steering], 'zara/desktop/conversation/service.py').
desktop_steering_state(process_local, not_durable_history).
desktop_steering_flush(idle_conversation_pops_fifo_one_entry_per_completed_turn).
desktop_steering_flush_includes_cancelled_turns(stop_does_not_discard_queued_intent).
desktop_steering_queue_scope(per_conversation, binding_switches_which_queue_renders).
desktop_steering_widget('zara/desktop/chat_widgets.py', 'SteeringQueueBar', zaraSteeringQueue).
desktop_steering_flush_reentry_guard('_steering_flushing', nested_sync_from_shared_state_safe).
desktop_steering_regression_test('t/test_agent_steering.py').

desktop_steering_pitfall(qt_isVisible_false_when_window_hidden, assert_isHidden_instead_in_offscreen_tests).
desktop_steering_pitfall(fullchat_sync_point_is_apply_conversation_update, quick_sync_point_is_sync_from_shared_state).

% Android ---------------------------------------------------------------------

android_steering_contract(queue_strip_above_composer, 'android/app/src/main/java/ai/zara/app/ui/ZaraApp.kt', 'SteeringQueueStrip').
android_steering_holder('android/app/src/main/java/ai/zara/app/ui/SteeringQueue.kt', per_conversation_fifo).
android_steering_composer_typing(enabled_while_operation_busy, enqueue_via_onQueue_action).
android_steering_affordance(test_tag('zara.steering.enqueue'), visible_when_busy_and_text_non_blank).
android_steering_stop_untouched(operation_busy_button_remains_stop).
android_steering_drain_point(submitChatText_completion_paths, 'MainActivity drainSteeringQueue').
android_steering_drain_paths([whenComplete, symbolic_shortcut, submit_catch, cancel_reply]).
android_steering_recursion_pattern(var_drain_lambda_before_val_submitChatText, forward_reference_workaround).
android_steering_state_recomposition(syncSteeringQueueEntries, called_on_enqueue_remove_drain_and_conversation_selection).
android_steering_contract_test('android/app/src/test/java/ai/zara/app/ui/AgentSteeringContractTest.kt', mirrors_t/test_agent_steering.py).

android_steering_pitfall(store_beginTurn_rejects_running_conversation, queue_must_live_beside_store_not_inside).
android_steering_pitfall(reassigned_lambda_has_no_declaration_label, 'return@label unavailable; use if-not-null').

% Mirroring -------------------------------------------------------------------

ui_mirroring_directive(desktop_or_android_ui_work, mirror_behavior_on_the_other_surface_same_branch).
ui_mirroring_enforcement([t/test_desktop_mobile_parity.py, t/test_agent_steering.py, 'android/app/src/test/java/ai/zara/app/ui/AgentSteeringContractTest.kt']).
steering_design_rejection(true_mid_turn_injection, needs_new_runtime_command_and_agent_loop_hook, queue_shape_delivers_behavior_with_zero_protocol_change).
