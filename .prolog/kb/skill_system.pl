% Verified prolog runtime skill system facts (ZARA-SKILL/1).
% Provenance: milestone prolog_skills_2026_12, commits 6938a0b6..f2b5c989+,
% machine-observed via prolog-verify task prolog-skills and the
% scripts/test-prolog-skills.sh gate.

skill_contract_authority(modules/skill_registry).
skill_contract_tests(t/skill_registry).
skill_contract_gate('scripts/test-prolog-skills.sh').
skill_protocol('ZARA-SKILL/1').
skill_registration_idiom('multifile skill_registry:skill/2 + skill_run/3, mirroring prolog-rlm rlm_tool_loader:tool_pack/2 so skill files consult into the sidecar unchanged').
skill_error_vocabulary([unknown_skill, invalid_descriptor, invalid_args, unknown_arg, missing_arg, invalid_type, no_implementation, skill_failed, invalid_result]).
skill_result_cap(262144).
skill_python_registry(zara/prolog_skills).
skill_tool_layer(zara/agent/tools/skill_tools).
skill_tool_names([skill_list, skill_run]).
skill_wiring('ToolRegistry.load_builtin_tools behind [skills] enabled + prolog_enabled (default on), prolog_search_paths fail-closed, broken skill disables the tool pair with a logged warning').
skill_root_precedence([project_.zara_skills, xdg_global, prolog_search_paths_extras, bundled_skills_runtime]).
skill_formats([org_default_tangled, markdown_fences_or_sibling_pl, native_pl]).
skill_authoring_rule('code is the single declaration surface; org TITLE/DESCRIPTION keywords and markdown frontmatter name/description are optional and validated against the registered descriptor at load').
skill_authoring_rule('org src blocks are never required: skill.pl alone is a first-class skill, and a notes-only skill.org beside skill.pl is unvalidated documentation (the artifact wins rule covers it); only org/markdown with no implementation anywhere is not a runtime skill').
skill_tangle_workflow('org src blocks tangle to skill.pl beside the source; an existing skill.pl wins over re-tangling; loader tangles at load when the artifact is absent').
skill_migration_seam('PrologSkillRegistry is the single runner binding (in-process PrologEngine today); the ZARA-RUNTIME/1 sidecar takes it over in a later step without touching skill files or the tool layer').
skill_rlm_bridge('modules/skill_rlm_bridge.pl: vendored prolog-rlm (flake input github:lost-rob0t/prolog-rlm/eea5e15, PROLOG_RLM_HOME from the dev shell) loaded inside the engine; sync_from_skill_registry/0 projects the live catalog into rlm_tool_loader tool_pack + tool_pack_manifest; rlm agents load zara_skills and invoke through rlm_tool:tool_invoke/7 (t/skill_rlm_bridge.pl, t/test_skill_rlm_bridge.py)').
skill_rlm_bridge_gates('battery 13/13 + nix flake check green at 0e7b2c4c; PROLOG_RLM_HOME must be exported to the zara-check-pytest check derivation too (checks are separate from the dev shell)').
skill_rlm_bridge_gotchas('rlm facts must be declared dynamic from the bridge BEFORE the vendored loader loads (runtime assertz into multifile-static foreign predicates is a permission error); initialization(Goal, now) runs at the directive source position so it must sit after the predicate definitions; loader/handler terms must name the real module (a wrong module name passed fresh-process probes via DWIM correction but raised existence_error under plunit/batch); SWI dicts never partially unify - error-shape assertions must use get_dict; rlm wraps handler failures as kind:handler_exception and bad args earlier as kind:schema_validation_failed').
% Issue #416 resolution (verified at fix/416-pyswip-teardown): the exit
% teardown warning came from the eight detached rlm_async workers
% surviving PL_cleanup; SWI's cleanup-time stop cannot kill them, and in
% the vendored loop abort-class exceptions ($aborted/abort) end a worker
% rather than resume it, so the clean exit is the worker loop's own stop
% message, which nothing in the pack delivered.
skill_rlm_async_teardown('skill_rlm_bridge:shutdown_rlm_async/1 stops the eight detached rlm_async workers that rlm_tool:tool_invoke/7 lazily creates (rlm_async:async_runtime/3 = one message queue + workers): sends one stop message per worker (the worker loop poison pill), polls until the detached workers exit (5s deadline), destroys the queue and retracts rlm_async:async_runtime/3; statuses inactive | stopped(Count) | timeout(Remaining), and the runtime is left intact for a retry on timeout while a later rlm_async_submit lazily recreates it').
skill_rlm_engine_shutdown('PrologEngine.shutdown() (zara/prolog_engine.py) registers once at first construction as an atexit hook; pyswip registers its PL_cleanup handler at import time and atexit runs LIFO, so the hook always fires before cleanup and the interpreter no longer warns "Failed to stop Prolog threads"; engines whose process never loaded the bridge module shut down quietly through a current_predicate guard (returns None, no warning)').
skill_rlm_teardown_gate('t/test_skill_rlm_bridge.py: subprocess exit-warning test, mid-task join pinned by elapsed-time assertion (a result-slot helper goal keeps one worker busy ~1s and shutdown must block), stopped-then-inactive idempotence, inactive without a runtime, bridge-less None, and bounded give-up when the runtime lock is busy; scripts/test-prolog-engine.sh asserts a bridge-less fixture engine shuts down quietly (shutdown() is None)').

% Debugging facts learned while building the system (all test-pinned):
skill_gotcha(swi_dict_literals_need_a_tag, '{k:v} is the {}() curly compound; _{k:v} is the dict; the python encoder emits tagged dicts').
skill_gotcha(dict_partial_match_requires_all_keys, ':<2 fails when a pattern key is missing from the dict; use get_dict/3 for optional args').
skill_gotcha(dynamic_fact_access_keeps_alternatives, 'clause/2 and dynamic fact calls leave redo alternatives; functional projections wrap in once/1 so plunit choicepoint warnings stay clean').
skill_gotcha(swi_redefinition_guard_is_path_keyed, 'the same module name loads only from one file path; the registry compiles every format to one deterministic path per skill name so reconsults replace clauses').
skill_gotcha(embedded_toplevel_hangs_on_error, 'debug_on_error defaults true: a prolog error inside pyswip drops to the interactive toplevel and blocks the process on stdin; PrologEngine sets debug_on_error=false').
skill_gotcha(pyswip_marshals_flat_only, 'nested compounds stringify across pyswip; contracts expose flat row projections (catalog_row/arg_row/invoke_row) exactly like frame_head_row/plan_head_row').
skill_gotcha(atomic_compare_writes_for_compiled_files, 'compiled skill modules are written through a .tmp sibling + os.replace only when content differs, so repeated discovers stay reconsult-clean').
