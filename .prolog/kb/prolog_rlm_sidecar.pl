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
repository_code_task_authority(status_transitions, 'zara/tasks/store.py').
repository_code_task_state(sqlite, '.zara/task-state.sqlite3').
repository_code_task_state(json_projection, '.zara/tasks/<sha256-principal>.json').
repository_effect_journal_authority(kb_config:file_repository/2).
repository_effect_journal_state('.zara/effects/<sha256-attempt>.json').
repository_effect_journal_duplicate(in_progress, indeterminate).
repository_effect_journal_duplicate(completed, replay_recorded_result).
