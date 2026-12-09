% Verified against Prolog-RLM 96eeedd (branch prolog-rlm commit fff2d60)
% and Zara focused tests.
prolog_rlm_protocol('ZARA-RUNTIME/1').
prolog_rlm_endpoint(discover, '/zara-runtime/v1/discover').
prolog_rlm_endpoint(generate, '/zara-runtime/v1/generate').
prolog_rlm_endpoint(cancel, '/zara-runtime/v1/cancel').
prolog_rlm_sidecar_capability(host_tools, absent, eba3f90).
prolog_rlm_sidecar_capability(buffered_rlm_generation, present, eba3f90).
prolog_rlm_sidecar_capability(context_documents, present, fff2d60).
prolog_rlm_context_documents_bound(max_documents, 16).
prolog_rlm_context_documents_bound(max_content_chars, 131072).
prolog_rlm_context_documents_bound(max_combined_chars, 262144).
prolog_rlm_context_documents_rejected_name([quote, newline, carriage_return, marker_injection]).
% Zara contract: prolog_rlm backend is opt-in; langgraph remains the default
% conversational backend and keeps its own attachment_context prompt path.
% When backend=prolog_rlm, uploaded context_ids resolve through a principal-
% checked ContextAttachmentStore into context_documents (secret withheld),
% so the sidecar owns context computation (rlm peek/search/slice).
prolog_rlm_zara_backend(default, langgraph).
prolog_rlm_zara_backend(context_documents, 'zara/runtime/prolog_rlm.py submit_turn').
prolog_rlm_zara_backend(store_documents_view, 'zara/context.py ContextAttachmentStore.documents/2').
prolog_rlm_zara_backend(daemon_wiring, 'zara/server_core.py _build_default_host').
% Feature parity (milestone prolog_rlm_parity_2026_12, branch prolog-rlm-parity):
% the prolog_rlm backend keeps Zara's per-chat capabilities when active.
prolog_rlm_parity(query_prolog, present, daemon_engine_binding).
prolog_rlm_parity(memory_provider, present, 'bind_memory_provider + non-task turn persistence + stop summarise').
prolog_rlm_parity(customization_diagnostics, present, canonical_dataclass).
prolog_rlm_parity(file_access_policy, present, 'FileAccessPolicy + scoped_mode into FileTooling; callback binds conversation scope').
prolog_rlm_parity(streaming_deltas, present, 'sidecar cursor-polled events (supports_streaming:true, generation.stream); client AssistantStarted/Delta/Complete; effect-tool turns stay buffered').
prolog_rlm_parity(composed_tools_advice, typed_refusal, 'deliberate sidecar boundary; only authenticated read/effect callbacks bridge').
repository_code_task_authority(status_transitions, 'zara/tasks/store.py').
repository_code_task_state(sqlite, '.zara/task-state.sqlite3').
repository_code_task_state(json_projection, '.zara/tasks/<sha256-principal>.json').
repository_effect_journal_authority(kb_config:file_repository/2).
repository_effect_journal_state('.zara/effects/<sha256-attempt>.json').
repository_effect_journal_duplicate(in_progress, indeterminate).
repository_effect_journal_duplicate(completed, replay_recorded_result).
