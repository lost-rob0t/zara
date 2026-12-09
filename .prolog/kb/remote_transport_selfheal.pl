%% Remote transport self-heal knowledge (verified 2026-12-09, diag-56fba289402eb8f1).
%% Provenance: milestone remote_transport_selfheal_2026_12, worktree
%% fix/remote-stream-selfheal, commits 292e4982..41d7ce5a.

%% Symptom signature: Android ZARA/1 clients looped
%% remote.disconnected(code=transport.timeout) -> reconnect -> new session.
%% Gateway log counterpart: "Dropping route with 1 active turn(s)" while
%% [AgentNode] LLM response time exceeded the client budget (6.9-13.1s on
%% api.z.ai). The single 5s default requestTimeoutMillis covered BOTH the
%% ack phase and the open-ended turn event stream.
slow_turn_loop_root_cause(single_receive_budget_covers_event_stream).

%% Budget split contract (ZaraTextClientActor).
%% Ack phase: hello, capability snapshot, turn.accepted wait, voice acks,
%% plugin catalog. Event phase: every receive after turn.accepted inside
%% submitTextInternal's event loop.
budget_contract(request_default_ms, 15000).
budget_contract(turn_event_default_ms, 60000).
budget_contract(update_path, 'updateBudgets(requestMs, turnMs) applies volatile budgets to later receives').

%% ZARA/1 v2 negotiation: extensions ONLY exist under negotiated version 2.
%% Kotlin hello.ok decoders reject unknown body keys (rejectUnknown), so a
%% bolt-on field would have bricked strict old clients; version gating keeps
%% v1 peers byte-identical and old servers leave v2 clients on local budgets.
negotiation_invariant(extension_fields_gated_on_version_2).
negotiation_invariant(server_ceiling, 'MAX_TURN_EVENT_WAIT_MS = 600000 clamps down, never up').
negotiation_invariant(client_rule, 'negotiated = min(local turn budget, hello.ok turn_event_wait_ms)').

%% Budget storage is Prolog on both platforms, predicate names shared.
budget_storage(desktop, 'managed facts remote_request_timeout_ms/1, remote_turn_wait_ms/1 in ~/.config/zarathushtra/config.pl (ManagedFactStore block)').
budget_storage(android, 'workspace source zz-remote-budgets.pl with the same predicates, applied via AndroidAppSession.updateRemoteBudgetSettings').
desktop_client_consumption('daemon client TransportConfig(request_timeout = remote_request_timeout_ms / 1000)').

%% Live typing: MainActivity onTurnStream -> withStreamingReply already
%% rendered deltas; desktop conversation service handles AssistantDelta.
%% The 5s budget starved them before the first token (7-13s TTFB here).
live_typing_root_fix(longer_turn_event_budget, 'streaming UI wiring pre-existed on both platforms').

%% Device deploy seam: wireless ADB serial moves between sessions; the
%% lockscreen blocks UI-driven turn verification (keyguard, user secret).
device_facts(sm_g991u1_wireless_adb, 'adb connect 10.50.50.69:43931; serial changes per wireless session').
device_facts(keyguard_blocks_uiautomator, 'isKeyguardShowing=true prevents input-driven verification without the user').
