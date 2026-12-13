% Durable knowledge: mid-turn provider-context budget and desktop chat turn
% failure triage.
%
% Provenance: live desktop crash 2026-12-09 ~21:06 EST, conversation
% f470f54e2edc4e03b6a4d1827f222a96 ("delete all my todos"), three consecutive
% assistant-failed turns. Verified against /tmp/opencode/zara-server.log,
% latency.jsonl traces 54762366/e3af22f4/55a05c8e, and the regression tests
% t/test_agent_leg_context_recovery.py + t/test_runtime_host.py.

context_guard('zara/agent/context.py:check_provider_context',
              'runs at every LLM leg entry inside agent_node BEFORE the first log line and before trace.record(llm_request); a raiser here leaves no log and no trace event').
context_counter('zara/agent/context.py:_default_token_counter',
                'counts 64 + JSON-serialization bytes per message, so multi-KB tool payloads consume the 32000 budget far faster than real model tokens').
context_failure_mode(mid_turn_budget_exhaustion,
                     'build_messages packs the turn to max_tokens at turn start; each tool leg appends provider-visible messages; the follow-up leg re-checks and raised ContextBudgetError with no recovery before the 2026-12-09 fix').
context_recovery('zara/agent/context.py:trim_provider_context',
                 'leg-local ladder: drop oldest completed human-led groups (trailing group stays whole), clip oldest tool outputs to a 40-char floor + [truncated] suffix, drop transient/skill system blocks; None means fail loudly; never persisted to history').
context_history_commit_limit('commit_result tolerates 2x max_tokens for completed turns while the leg guard enforces 1x; the trim is view-only so the durable history keeps full tool evidence').
context_budget_resolution('ContextManager.effective_max_tokens is the single budget accessor (turn assembly, compact, commit 2x bound, check_provider_context, trim_provider_context); precedence: explicit [context].max_tokens wins, else AgentManager._model_context_limit reads max_input_tokens from the ALREADY-BUILT llm_client.profile dict (never constructs a model), else static 32000 default; #529 2026-12-11').
turn_start_degradation('_truncate_to_budget breaks instead of raising when only protected groups remain; _clip_tool_overflow clips ToolMessages in the assembled view to the 40-char floor + [truncated] suffix (reduction measured with the active counter per message, multi-pass until fit), never the user input HumanMessage and never persisted history; ContextBudgetError only when clipping still cannot fit, e.g. base prompt above the whole budget; #529 2026-12-11').
context_budget_config_seed('DEFAULT_CONFIG_TOML no longer seeds [context].max_tokens, so fresh installs derive the budget from the running model; existing config files with a written max_tokens = 32000 keep the explicit pinned budget (detectable via the values dict in _new_context_manager); #529 2026-12-11').
turn_failure_logging('zara/runtime/host.py:_run_turn',
                     'publishes AgentFailed(reason=str(error)) and, since 2026-12-09, logger.exception with traceback; before that the catch swallowed the exception silently').
turn_failure_wire_policy('failure reasons stay server-side by security design (t/test_protocol_runtime.py: backend secret must stay server-side); the desktop error text assistant failed is the intended generic terminal, not a data loss').
desktop_chat_triage_path('desktop_messages (zara.db) for turn grouping -> server log for cause (/tmp/opencode/zara-server.log or journalctl --user -u zara-server) -> latency.jsonl trace legs; llm_request absence at leg entry pins the raiser to check_provider_context').
latency_wall_clock_conversion('latency.jsonl monotonic_ns maps to wall clock via /proc/uptime: wall = time.time() - uptime + ns/1e9').
stale_history_after_failed_turn('a cancelled turn does not commit its context-owner history (process_async cancel_turn), so the next turn in the same conversation rebuilding from few messages is expected, not data loss').
duplicate_server_condition('zara-server.service restart-looping with "another zara-server owns the lock" is a duplicate-instance condition; read the owner pid from the log line before blaming the service').
