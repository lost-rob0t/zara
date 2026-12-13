desktop_conversation_renderer(canonical, 'zara/desktop/windows/copilot.py').
desktop_message_renderer('zara/desktop/chat_widgets.py', semantic_bubbles).
desktop_new_chat_invariant(empty_conversation, clears_rendered_message_widgets_immediately).
desktop_plugin_tool_projection(runtime_tool_event, generic_activity_bubble).
desktop_plugin_tool_invariant(tool_name, arbitrary_plugin_owned_name).
desktop_visual_fixture('zara/desktop/ui_fixtures.py', restores_qapplication_theme_state).
desktop_visual_environment(x11, display_8_supported_with_qt_xcb).
desktop_ui_regression_test('t/test_adaptive_copilot.py').
desktop_ui_regression_test('t/test_desktop_theme.py').
desktop_ui_regression_test('t/test_copilot_screenshot_fixtures.py').
desktop_design_authority(android, 'android/shared-ui/src/main/java/ai/zara/ui/theme/ZaraTheme.kt').
desktop_android_theme(outrun, default).
desktop_android_theme(starintel, available).
desktop_android_theme(midnight, available).
desktop_android_theme(terminal, available).
desktop_android_theme(light, available).
desktop_theme_projection('zara/desktop/theme.py', deterministic_semantic_roles).
desktop_ui_regression_test('t/test_desktop_mobile_parity.py').

% --- Verified 2026-11-27: high-priority desktop chat slice (feat/desktop-ui-high-priority) ---
desktop_scroll_contract(bottom_pin, 'zara/desktop/chat_widgets.py', 'BottomPinScroller').
desktop_scroll_invariant(pinned_viewport_follows_rangeChanged_until_user_scrolls_above_tolerance).
desktop_scroll_invariant(explicit_user_actions_force_bottom, [submit, new_chat, bind_conversation]).
desktop_scroll_invariant(streaming_updates_never_force_scroll_when_unpinned).

desktop_composer_fit_contract(document_lineCount, 'QPlainTextEdit_document_size_height_is_unreliable').
desktop_composer_invariant(fit_uses_document_lineCount_times_lineSpacing_and_caps_at_maximumHeight).
desktop_composer_floor(external_minimum_height_via_constructor_not_later_setMinimumHeight).

desktop_render_mutation_trap('ConversationService_mutates_MessageRecord_in_place').
desktop_render_rule(message_widget_render_decisions_use_immutable_role_content_signature).
desktop_render_rule(set_action_mode_idempotent_before_repolish).
desktop_flash_cause(per_keystroke_refresh_dynamic_style_from_set_action_mode).

desktop_attachment_contract(compose_turn_text, 'zara/desktop/attachments.py').
desktop_attachment_bounds(eight_files_x_20000_bytes_matching_file_tool_policy).
desktop_attachment_markers('[Attached file: name]' / '[/Attached file: name]').
desktop_attachment_invariant(compose_time_read_failure_blocks_turn_and_keeps_attachment).
desktop_attachment_ui(plus_button_in_prompt_row_chips_wrap_via_ChipFlowLayout_no_scrollbars).

desktop_reply_actions(assistant_only, [copy, regenerate]).
desktop_regenerate_contract(resubmits_latest_user_turn_through_guarded_submit_path).
desktop_tool_activity_contract(collapsed_by_default_per_widget_toggle_wins).
desktop_thoughts_button(global_mode_flips_all_new_activity_follows_mode).
desktop_history_panel_toggle(persisted_QSettings_desktop/copilot/history-panel-visible).

desktop_model_picker(assistant_settings, editable_per_provider_presets).
desktop_model_preset_source(repo_defaults_plus_kb_grounded_z_ai_glm_4_6).
desktop_settings_editable_combo_rule(currentText_wins_when_it_differs_from_selected_item_text).

desktop_permissions_menu(file_tools_roots, settings_tools_privacy_page).
desktop_roots_persistence('SettingsDocument_toml_array_validators_reject_edits_never_touch_file').

desktop_reply_format_control(kb_config_reply_format_1, org_default_markdown_alternative).
desktop_org_renderer('zara/desktop/org_markup.py', detect_split_org_to_html_no_deps).
desktop_org_pitfall('QTextDocument_size_height_stale_use_lineCount').
desktop_prompt_injection(build_agent_system_prompt_reply_format_kwarg).

desktop_daemon_pairing(free_desktop_needs_enrollment_before_zara_1_handshake).
desktop_pairing_recipe(broker_api_mints_uri_then_zara_pair_client_then_approve).
desktop_pairing_evidence('2026-11-27', enrolled_desktop_6f9d6968175b_handshake_green).

voice_daemon_turn_timeout(active_mode_async_cancels_abandoned_turn_before_next_utterance).
voice_back_to_back_invariant(completed_turns_never_cancel_timed_out_turns_always_cancel).

% Icon-first chrome pass (operator UI judgment 2026-12-01, slice-ui-icons
% branch, commit c6d911bb; verdicts recorded in
% planning/desktop-ui-judgment-2026-12-01.org).
desktop_icon_factory(canonical, 'zara/desktop/icons.py').
desktop_icon_discipline(painter_glyphs_over_existing_semantic_roles_only).
desktop_icon_button_protocol(make_icon_button_clears_text_keeps_tooltip_and_accessible_name).
desktop_status_contract(icon_glyph_per_desktop_runtime_state, no_state_text).
desktop_status_animation(states(starting, thinking, tool_running, listening), spinner_90ms).
desktop_status_spinner_protocol(compare_and_clear_token_is_engine_side, spinner_applies_immediately_on_start).
desktop_message_action_style(flat, border_none, kills_inherited_boxed_border).
desktop_black_line_root_cause(inherited_global_qpushbutton_box_style_on_zaraMessageAction).
desktop_header_density(icon_buttons_removed_the_compact_text_swap_paths).
desktop_fixture_pattern(synthetic_wire_events_and_real_set_status_through_real_render_path).
desktop_fixture_limitation(no_daemon_renders_honest_empty_inspector, inspector_facts_state_tasks_shots_identical_without_transport).
desktop_first_run_hint(explicit_dismiss_button, qsettings_once_means_once, dismiss_hides_label_and_row).
desktop_parity_migration(icon_first, calm_console_c8_equal_or_stronger_icon_assertions).
desktop_ui_regression_test('t/test_desktop_icon_chrome.py', gates_15).
desktop_open_judgment_items(expanded_mode_rationale_owed, inspector_autocomplete_and_interaction_review_deferred, per_message_chip_click_toggle, tool_row_clipping_recheck, smallest_size_recheck).

% Verified 2026-12-10: fork placement parity (#445 desktop mirror of the
% Android ZaraApp user row, feat/fork-inline-placement). User rows render
% [stretch, bubble, fork] in one horizontal band; the below-bubble
% reply_actions row is assistant-only (copy, regenerate).
desktop_fork_placement(user_bubble_inline, android_parity).
