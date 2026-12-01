% Plugin catalog projection — issue zara#655, verified 2026-12-01.
% Worktree ui/655-plugin-catalog; prolog-verify check green at c92cfa74/fb075da8 lineage.

plugin_catalog_projection(canonical_source, 'zara/plugins/catalog.py').
plugin_catalog_projection(input, plugin_manager_diagnostics).
plugin_catalog_projection(configuration_provider, get_plugin_config_name_only).
plugin_catalog_invariant(read_only, no_loader_no_capability_no_authority_decisions).
plugin_catalog_invariant(redacted, configuration_values_never_enter_entries).
plugin_catalog_invariant(bounded, max_entries_256_truncation_flag).
plugin_catalog_invariant(sorted_by_name, deterministic_render_order).
plugin_catalog_health(running, ready).
plugin_catalog_health(loaded, ready).
plugin_catalog_health(installed, ready).
plugin_catalog_health(disabled, disabled).
plugin_catalog_health(unavailable, unavailable).
plugin_catalog_health(stopped, degraded).
plugin_catalog_health(failed, error).
plugin_catalog_health(incompatible, error).

% Manager-side state extension: disabled plugins stay visible.
plugin_manager_state_extension(disabled_state, config_disabled_plugins_appear_in_diagnostics).
plugin_manager_diagnostic_fields(name, version, plugin_type, state, error, tools, source).
plugin_manager_source_classification(builtin, first_search_path_is_zara_plugins_builtin).
plugin_manager_source_classification(user, configured_search_paths).
plugin_manager_test_trap(position_index_lookups_break_when_disabled_entries_lead).
plugin_manager_test_rule(use_name_keyed_diagnostic_lookups_in_test_suites).

% ZARA/1 wire surface.
plugin_catalog_wire(request_type, 'plugin.catalog').
plugin_catalog_wire(response_type, 'plugin.catalog.completed').
plugin_catalog_wire_receipt('zara/runtime/commands.py', RequestPluginCatalog_PluginCatalogReceipt).
plugin_catalog_wire_validator('zara/protocol.py', _validate_plugin_catalog_envelope).
plugin_catalog_wire_bounds(entries_max_256, capabilities_max_32, field_bytes_max_256).
plugin_catalog_wire_reject(oversized_entry_list, structural_protocol_violation).
plugin_catalog_wire_android_decoder('android/app/src/main/java/ai/zara/app/plugins/PluginCatalog.kt', PluginCatalogWire).
plugin_catalog_wire_allowlist_trap(protocol_py_message_type_allowlist_rejects_unknown_types_before_codec).
plugin_catalog_wire_gateway_trap(zmq_gateway_request_dispatch_has_its_own_type_set).

% Surfaces.
plugin_catalog_surface(desktop, 'zara/desktop/windows/settings.py', catalog_provider_keyword).
plugin_catalog_surface(android, 'android/app/src/main/java/ai/zara/app/ui/PluginsSurface.kt', replaces_GatedSurface_issue_655).
plugin_catalog_surface_controller('zara/desktop/controller.py', bridge_host_plugin_catalog).
plugin_catalog_local_android_state(explicit_unavailable, no_on_device_plugin_loader_by_design).

% Regression rules worth remembering.
plugin_catalog_regression_rule(desktop_host_method, 'RuntimeHost.plugin_catalog(health=None)' returns_catalog_object).
plugin_catalog_regression_rule(android_actor_request, override_pluginCatalog_on_TextSessionClient_with_default_failed_future).
plugin_catalog_regression_rule(kotlin_inference, while_true_loop_needs_trailing_throw_for_lambda_return_type).
