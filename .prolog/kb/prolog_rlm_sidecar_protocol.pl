% Verified protocol facts for the Prolog-RLM ZARA-RUNTIME/1 sidecar transport
% on fork/prolog-rlm-agentic-runtime.
% Wire contract verified against Prolog-RLM eba3f90 and enforced by
% t/test_prolog_rlm_sidecar_runner.py (discovery, identity, cancel, bounds).

prolog_rlm_protocol('ZARA-RUNTIME/1').
prolog_rlm_runtime_id('prolog-rlm').
prolog_rlm_endpoint(discover, '/zara-runtime/v1/discover').
prolog_rlm_endpoint(generate, '/zara-runtime/v1/generate').
prolog_rlm_endpoint(cancel, '/zara-runtime/v1/cancel').

prolog_rlm_generate_mode(rlm).
prolog_rlm_discovery_health(ready).
prolog_rlm_discovery_health(busy).

prolog_rlm_sidecar_capability(host_tools, absent).
prolog_rlm_sidecar_capability(buffered_rlm_generation, present).
prolog_rlm_sidecar_role(transport_only).

prolog_rlm_transport_selection(sidecar, sidecar_endpoint(set)).
prolog_rlm_transport_selection(subprocess_swipl, sidecar_endpoint(unset)).

prolog_rlm_endpoint_rule(loopback_http_only).
prolog_rlm_endpoint_rule(exact_path('/zara-runtime/v1')).
prolog_rlm_endpoint_rule(no_credentials).
prolog_rlm_response_bound(max_bytes, 262144).

prolog_rlm_cancel_semantics(notify_then_discard).

prolog_rlm_turn_hook_stage(before_turn, authority(rewrite_text)).
prolog_rlm_turn_hook_stage(on_prompt_complete, authority(rewrite_response)).
prolog_rlm_turn_hook_stage(after_completion, authority(rewrite_response)).
prolog_rlm_turn_hook_stage(on_turn_finish, authority(observer)).
prolog_rlm_turn_hook_scope(routed_reply, [before_turn, on_turn_finish]).
