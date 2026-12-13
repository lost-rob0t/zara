% Agent tool-domain surface map: how builtin tools are composed, gated,
% and seamed. Verified 2026-12-08 in the agent-chat-tools lane; commits
% 87ada978 (domain scaffold + dots-model chat tools), caf73ca0 (web_fetch
% batching), 5f9ca7b9 (ledger close). Evidence: focused tool suites 106
% passed; full battery exit 0 (4051 passed) at the caf73ca0 tree.

% builtin_tools.py is the composition root only; domain modules own the
% builders. Re-exports keep the historical import surface for plugins,
% runtime/host.py, and tests.
tool_composition_root('zara/agent/tools/builtin_tools.py', get_builtin_tools).
tool_domain_module(core, 'zara/agent/tools/core_tools.py',
    [calculator, get_current_time, query_prolog]).
tool_domain_module(memory, 'zara/agent/tools/memory_tools.py',
    [remember, recall, memory_list, forget]).
tool_domain_module(task, 'zara/agent/tools/task_tools.py',
    [task_create, task_list, task_status, task_cancel, task_resume]).
tool_domain_module(code_session, 'zara/agent/tools/code_session_tools.py',
    [code_session_start, code_session_send, code_session_read,
     code_session_list, code_session_stop]).
tool_domain_module(chat, 'zara/agent/tools/chat_tools.py',
    [chat_spawn, chat_send, chat_act, chat_read, chat_status, chat_list]).
tool_domain_module(web, 'zara/agent/tools/web_tools.py', [web_fetch]).
tool_domain_module(search, 'zara/agent/tools/search_tools.py', [web_search]).
tool_domain_module(shell, 'zara/agent/tools/shell_tools.py', [bash]).

% Gating: tools register only when their dependency is bound or config
% gate is on. There is no always-on external-network tool.
tool_gate(web_fetch, config_section('web'), requires('web.enabled'=true)).
tool_gate(chat_tools, dependency(chat_hub), absent_means_unregistered).
tool_gate(web_search, dependency(search_backend), absent_means_unregistered).
tool_gate(task_tools, dependency(task_service), absent_means_unregistered).
tool_gate(code_session_tools, dependency(code_session_manager),
    absent_means_unregistered).

% web_fetch contract: batch known URLs in ONE call to save tool round
% trips (the tool description instructs this); up to 8 deduped URLs,
% per-URL labeled blocks, failures stay inline. Fail-closed SSRF guards.
web_fetch_guard(schemes_http_https_only).
web_fetch_guard(no_embedded_credentials).
web_fetch_guard(resolved_addresses_must_be_public).
web_fetch_guard(redirects_never_followed_reported_inline).
web_fetch_guard(fetch_pinned_to_validated_address_no_fetch_time_dns).
web_fetch_guard(no_proxy_support_direct_connection).
web_fetch_batch_limit(8).
web_fetch_batch_shape(per_url_labeled_blocks_with_inline_failures).
web_fetch_batch_truncation(marked_at_max_total_chars).
web_fetch_fetcher_seam('fetcher(url, address) -> (status, content_type, payload) | raises WebRedirectError').
web_fetch_malformed_config(degrades_to_warning_and_no_tools).
web_fetch_response_byte_cap(2_000_000).

% Chat hub seam (dots model): duck-typed async surface; the hub owns
% durable threads. Unknown chats and hub failures surface as readable
% tool results (ChatHubError), never crashes.
chat_hub_seam_methods([spawn, send, act, read, status, list_chats]).
chat_act_vocabulary([steer, context, interrupt, pause, resume, stop]).
chat_act_requires_value([steer, context]).
chat_approval_boundary(state_changing_tools_require_approval).
chat_tools_requiring_approval([chat_spawn, chat_send, chat_act]).
chat_read_only_tools([chat_read, chat_status, chat_list]).

% Visibility contract for hub implementations: subagent chats are
% first-class conversations, not terminal panes. No tmux in chat tools.
chat_hub_visibility(requirement,
    'chat ids openable as normal conversations (conversation.open); turns published on daemon pub/sub; parent thread renders compact sub-chat view; tools share the existing tool-approval policy').

% Concrete hub, sub-chat UI, and Zara's primary persistent chat are
% planned milestones marked in agent_chats.pl; promote into
% slice_contract.pl when work starts.
planned_work_pointer(agent_chats_pl).

% Shell tool (Forgejo #448, landed on fix/448-bash-tool): the agent's
% command-execution surface. Verified 2026-12-10: dedicated suite 22
% passed plus 122 adjacent registry/approval tests green at the wired tree.
tool_gate(bash, always_on).
bash_approval_boundary(state_changing_tool_requires_approval).
bash_security_posture(arbitrary_commands_at_process_privileges,
    'the single existing approval boundary is the control; no allowlist behind a general shell; invoke_composed_tool denied').
bash_execution_shape(fixed_argv(['/bin/bash', '-c'], stdin_devnull, start_new_session)).
bash_bounds(timeout_seconds_arg(ge_1_le_600_default_60), output_cap_per_stream_bytes(20000)).
bash_overflow_contract(either_stream_overflow_kills_process_group_and_marks_truncation).
bash_process_group_kill(triggers, [timeout, cancellation, output_overflow]).
bash_cwd_policy(explicit_must_be_existing_directory, default_builder_base_dir).
bash_cancellation(prespawn_cooperative_check_runtimeerror_convention, midrun_transport_cancel_kills_group_reraises_cancellederror).
bash_result_shape(notice_line_optional, exit_code_line, stdout_section, stderr_section, empty_sections_marked).

% Reusable subprocess lesson from #448: per-stream bounded reads must
% trigger the kill from EITHER stream. A plain asyncio.gather of
% stream.read(cap+1) deadlocks when one stream floods forever and the
% other never reaches cap/EOF until process exit (exit waits on the
% overflow kill that waits on the gather). Use an overflow event with
% asyncio.wait(FIRST_COMPLETED) so any overflow kills immediately, then
% recover the sibling stream after the group SIGKILL.
subprocess_bounded_read_lesson(kill_on_first_overflow_not_gather).
