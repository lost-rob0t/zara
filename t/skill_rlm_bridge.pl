% ZARA-SKILL/1 <-> prolog-rlm tool bridge tests.
%
% Pins modules/skill_rlm_bridge.pl: the vendored prolog-rlm dependency is
% loaded inside zara's SWI engine (PROLOG_RLM_HOME), the live ZARA-SKILL/1
% catalog projects into rlm_tool_loader:tool_pack/2 + tool_pack_manifest/2,
% and prolog-rlm agents load and capability-gated-invoke zara skills through
% rlm_tool's own ABI with no skill logic outside prolog.

:- begin_tests(skill_rlm_bridge).

:- use_module('../modules/skill_rlm_bridge').
:- use_module('../modules/skill_registry').

echo_spec(skill([
    description("Echo the supplied text back."),
    side_effect(pure),
    arg(text, string, [required(true), description("Text to echo.")]),
    arg(prefix, string, [required(false), description("Optional prefix.")])
])).

echo_run :-
    retractall(skill_registry:skill_run(echo, _, _)),
    assertz((skill_registry:skill_run(echo, Args, Echoed) :-
        get_dict(text, Args, Text),
        (   get_dict(prefix, Args, Prefix)
        ->  format(string(Echoed), "~s~s", [Prefix, Text])
        ;   Echoed = Text
        ))).

register_echo :-
    skill_registry:retractall(skill_registry:skill(echo, _)),
    echo_spec(Spec),
    skill_registry:assertz(skill_registry:skill(echo, Spec)),
    echo_run,
    skill_rlm_bridge:sync_from_skill_registry.

reset_bridge :-
    skill_registry:clear_skills,
    skill_rlm_bridge:retract_export_state.

% --- activation ----------------------------------------------------------------

test(bridge_is_active_in_the_rlm_environment) :-
    skill_rlm_bridge:zara_rlm_bridge_active.

test(rlm_tool_loader_is_loaded_in_this_engine) :-
    current_predicate(rlm_tool_loader:rlm_load_tools/3),
    current_predicate(rlm_tool:tool_invoke/7).

% --- effect mapping --------------------------------------------------------------

test(effect_mapping_is_pinned) :-
    skill_rlm_bridge:skill_rlm_effect(pure, read),
    skill_rlm_bridge:skill_rlm_effect(read, read),
    skill_rlm_bridge:skill_rlm_effect(write, write),
    skill_rlm_bridge:skill_rlm_effect(process, process).

% --- manifest projection ---------------------------------------------------------

test(sync_projects_the_catalog_into_pack_facts) :-
    reset_bridge,
    register_echo,
    rlm_tool_loader:tool_pack(zara_skills,
                              skill_rlm_bridge:load_zara_skill_pack),
    rlm_tool_loader:tool_pack_manifest(zara_skills, Manifest),
    Manifest.library == skill_rlm_bridge,
    Manifest.category == zara_skill,
    Manifest.tools == [tool_export{name:echo,
                                   capability:tool(echo),
                                   effect:read}].

test(sync_retracts_stale_exports) :-
    reset_bridge,
    register_echo,
    skill_registry:clear_skills,
    skill_rlm_bridge:sync_from_skill_registry,
    rlm_tool_loader:tool_pack_manifest(zara_skills, Manifest),
    Manifest.tools == [].

test(invalid_descriptors_do_not_project) :-
    reset_bridge,
    bad_effect_spec(Spec),
    skill_registry:assertz(skill_registry:skill(bad_effect_test, Spec)),
    skill_registry:assertz(
        skill_registry:skill_run(bad_effect_test, _Args, "ok")),
    skill_rlm_bridge:sync_from_skill_registry,
    rlm_tool_loader:tool_pack_manifest(zara_skills, Manifest),
    \+ (member(Export, Manifest.tools),
        get_dict(name, Export, bad_effect_test)),
    skill_registry:retractall(skill_registry:skill(bad_effect_test, _)),
    skill_registry:retractall(skill_registry:skill_run(bad_effect_test, _, _)).

bad_effect_spec(skill([
    description("Side effect outside the zara domain."),
    side_effect(network_write)
])).

% --- pack loading + invocation through the rlm ABI --------------------------------

test(load_pack_registers_tools_in_an_rlm_registry) :-
    reset_bridge,
    register_echo,
    rlm_tool:tool_registry_create(Registry),
    rlm_tool_loader:rlm_load_tools(Registry, zara_skills, ok(Load)),
    Load.status == loaded,
    rlm_tool:tool_discover(Registry, Schemas),
    member(Schema, Schemas),
    Schema.name == echo,
    Schema.capability == tool(echo),
    Schema.effect == read,
    get_dict(text, Schema.arguments.properties, TextProperty),
    TextProperty.type == string.

test(tool_invoke_round_trips_a_zara_skill) :-
    reset_bridge,
    register_echo,
    rlm_tool:tool_registry_create(Registry),
    rlm_tool_loader:rlm_load_tools(Registry, zara_skills, ok(_)),
    rlm_tool:tool_invoke(Registry,
                         [tool(echo)],
                         echo,
                         _{text:"hi"},
                         [],
                         ok(Execution),
                         _Trace),
    Execution.value.text == "hi".

test(tool_invoke_honors_the_capability_gate) :-
    reset_bridge,
    register_echo,
    rlm_tool:tool_registry_create(Registry),
    rlm_tool_loader:rlm_load_tools(Registry, zara_skills, ok(_)),
    rlm_tool:tool_invoke(Registry,
                         [],        % no capability granted
                         echo,
                         _{text:"hi"},
                         [],
                         error(ErrorDict),
                         _),
    get_dict(kind, ErrorDict, capability_denied).

test(skill_logic_failures_surface_through_the_rlm_invoke) :-
    reset_bridge,
    register_echo,
    retractall(skill_registry:skill_run(echo, _, _)),
    assertz((skill_registry:skill_run(echo, _Args, _) :-
                get_dict(text, _Args, "fail"),
                !,
                fail)),
    rlm_tool:tool_registry_create(Registry),
    rlm_tool_loader:rlm_load_tools(Registry, zara_skills, ok(_)),
    rlm_tool:tool_invoke(Registry,
                         [tool(echo)],
                         echo,
                         _{text:"fail"},
                         [],
                         error(ErrorDict),
                         _),
    get_dict(kind, ErrorDict, handler_exception).

% --- helpers ----------------------------------------------------------------------

:- multifile user:message_hook/3.
user:message_hook(skill_bridge_fixture, _Severity, _).

:- end_tests(skill_rlm_bridge).
