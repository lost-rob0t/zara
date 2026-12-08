% ZARA-SKILL/1 portable contract tests.
%
% Pins the modules/skill_registry.pl projection shared by the in-process
% pyswip engine and the future prolog-rlm sidecar: the multifile skill/2 +
% skill_run/3 registration surface (the rlm_tool_loader:tool_pack/2 idiom),
% closed descriptor validation, flat catalog/argument row projections for
% pyswip marshalling, and skill_invoke/3 with the closed error vocabulary.
% Skill logic never lives in Python; this codec is the whole contract.

:- begin_tests(skill_registry).

:- use_module('../modules/skill_registry').

% --- fixtures -----------------------------------------------------------------

echo_spec(skill([
    description("Echo the supplied text back."),
    side_effect(pure),
    arg(text, string, [required(true), description("Text to echo.")]),
    arg(prefix, string, [required(false), description("Optional prefix.")])
])).

minimal_spec(skill([description("Minimal skill.")])).

bad_type_spec(skill([
    description("Bad arg type."),
    arg(text, list, [])
])).

dup_arg_spec(skill([
    description("Duplicate arg name."),
    arg(text, string, []),
    arg(text, string, [])
])).

empty_desc_spec(skill([description("")])).

long_desc_spec(skill([description(Bad)])) :-
    length(Long, 1025),
    maplist(=(0'a), Long),
    atom_codes(BadAtom, Long),
    atom_string(BadAtom, Bad).

bad_required_spec(skill([
    description("Bad required flag."),
    arg(text, string, [required(maybe)])
])).

no_impl_spec(skill([description("Never implemented.")])).

bad_name_spec(skill([description("Registered under a bad name.")])).

% --- protocol constant --------------------------------------------------------

test(protocol_is_pinned) :-
    skill_registry:skill_protocol('ZARA-SKILL/1').

% --- valid_skill_name ---------------------------------------------------------

test(valid_skill_names) :-
    forall(member(Name, [weather_summary, a, word_count_2, z9]),
           skill_registry:valid_skill_name(Name)).

test(invalid_skill_names) :-
    forall(member(Name, ['Weather_summary', '1bad', 'bad-name', 'bad name', 'a.b', '']),
           \+ skill_registry:valid_skill_name(Name)),
    \+ skill_registry:valid_skill_name(42).

% --- descriptor validation ----------------------------------------------------

test(valid_spec_has_no_problems) :-
    echo_spec(Spec),
    register_fixture(echo_test, Spec),
    assert_echo_run,
    \+ skill_registry:skill_problem(echo_test, _).

test(minimal_spec_defaults_to_pure_without_args) :-
    minimal_spec(Spec),
    register_fixture(minimal_test, Spec),
    skill_registry:assertz(skill_registry:skill_run(minimal_test, _Args, "ok")),
    \+ skill_registry:skill_problem(minimal_test, _),
    skill_registry:skill_descriptor(minimal_test, "Minimal skill.", pure),
    skill_registry:skill_args(minimal_test, []).

test(bad_arg_type_problem) :-
    bad_type_spec(Spec),
    register_fixture(bad_type_test, Spec),
    once(skill_registry:skill_problem(bad_type_test, bad_arg(text, bad_type))).

test(duplicate_arg_problem) :-
    dup_arg_spec(Spec),
    register_fixture(dup_arg_test, Spec),
    once(skill_registry:skill_problem(dup_arg_test, bad_arg(text, duplicate))).

test(empty_description_problem) :-
    empty_desc_spec(Spec),
    register_fixture(empty_desc_test, Spec),
    once(skill_registry:skill_problem(empty_desc_test, bad_description)).

test(oversized_description_problem) :-
    long_desc_spec(Spec),
    register_fixture(long_desc_test, Spec),
    once(skill_registry:skill_problem(long_desc_test, bad_description)).

test(bad_required_flag_problem) :-
    bad_required_spec(Spec),
    register_fixture(bad_required_test, Spec),
    once(skill_registry:skill_problem(bad_required_test, bad_arg(text, bad_options))).

test(missing_implementation_problem) :-
    no_impl_spec(Spec),
    register_fixture(no_impl_test, Spec),
    once(skill_registry:skill_problem(no_impl_test, missing_implementation)).

test(bad_registered_name_is_a_problem) :-
    bad_name_spec(Spec),
    skill_registry:assertz(skill_registry:skill('Bad-Name', Spec)),
    once(skill_registry:skill_problem('Bad-Name', bad_name)),
    cleanup_skill('Bad-Name').

test(valid_skill_filters_invalid) :-
    echo_spec(EchoSpec),
    no_impl_spec(NoImplSpec),
    register_fixture(echo_test, EchoSpec),
    assert_echo_run,
    register_fixture(no_impl_test, NoImplSpec),
    skill_registry:valid_skill(echo_test),
    \+ skill_registry:valid_skill(no_impl_test).

% --- catalog projections ------------------------------------------------------

test(catalog_rows_are_flat_sorted_and_valid_only) :-
    skill_registry:clear_skills,
    echo_spec(EchoSpec),
    no_impl_spec(NoImplSpec),
    minimal_spec(MinimalSpec),
    register_fixture(echo_test, EchoSpec),
    assert_echo_run,
    register_fixture(no_impl_test, NoImplSpec),
    register_fixture(minimal_test, MinimalSpec),
    skill_registry:assertz(skill_registry:skill_run(minimal_test, _Args, "ok")),
    skill_registry:skill_catalog_rows(Rows),
    Rows == [catalog_row(echo_test, "Echo the supplied text back.", pure, 2),
             catalog_row(minimal_test, "Minimal skill.", pure, 0)].

test(arg_rows_preserve_declaration_order) :-
    skill_registry:clear_skills,
    echo_spec(Spec),
    register_fixture(echo_test, Spec),
    assert_echo_run,
    skill_registry:skill_arg_rows(Rows),
    Rows == [arg_row(echo_test, 0, text, string, true, "Text to echo."),
             arg_row(echo_test, 1, prefix, string, false, "Optional prefix.")].

% --- invocation ---------------------------------------------------------------

test(invoke_echoes_supplied_args) :-
    skill_registry:clear_skills,
    echo_spec(Spec),
    register_fixture(echo_test, Spec),
    assert_echo_run,
    skill_registry:skill_invoke(echo_test, _{text:"hi"}, ok(Echoed)),
    Echoed == "hi",
    skill_registry:skill_invoke(echo_test, _{text:"hi", prefix:"~ "}, ok("~ hi")).

test(invoke_unknown_skill) :-
    skill_registry:skill_invoke(nosuch, _{}, error(unknown_skill, _)).

test(invoke_registered_but_invalid_descriptor) :-
    skill_registry:clear_skills,
    no_impl_spec(Spec),
    register_fixture(no_impl_test, Spec),
    skill_registry:skill_invoke(no_impl_test, _{}, error(invalid_descriptor, _)).

test(invoke_rejects_non_dict_args) :-
    skill_registry:clear_skills,
    echo_spec(Spec),
    register_fixture(echo_test, Spec),
    assert_echo_run,
    skill_registry:skill_invoke(echo_test, not_a_dict, error(invalid_args, _)).

test(invoke_rejects_unknown_arg) :-
    skill_registry:clear_skills,
    echo_spec(Spec),
    register_fixture(echo_test, Spec),
    assert_echo_run,
    skill_registry:skill_invoke(echo_test, _{text:"hi", nope:1}, error(unknown_arg, _)).

test(invoke_rejects_missing_required_arg) :-
    skill_registry:clear_skills,
    echo_spec(Spec),
    register_fixture(echo_test, Spec),
    assert_echo_run,
    skill_registry:skill_invoke(echo_test, _{}, error(missing_arg, _)).

test(invoke_rejects_wrong_type) :-
    skill_registry:clear_skills,
    echo_spec(Spec),
    register_fixture(echo_test, Spec),
    assert_echo_run,
    skill_registry:skill_invoke(echo_test, _{text:7}, error(invalid_type, _)).

test(invoke_maps_failing_skill_to_skill_failed) :-
    skill_registry:clear_skills,
    minimal_spec(Spec),
    register_fixture(fail_test, Spec),
    skill_registry:assertz(skill_registry:skill_run(fail_test, _Args, _Out) :- fail),
    skill_registry:skill_invoke(fail_test, _{}, error(skill_failed, _)).

test(invoke_maps_throwing_skill_to_skill_failed_with_message) :-
    skill_registry:clear_skills,
    minimal_spec(Spec),
    register_fixture(throw_test, Spec),
    skill_registry:assertz((skill_registry:skill_run(throw_test, _Args, _Out) :-
        throw(error(demo_ball, context(demo, _))))),
    skill_registry:skill_invoke(throw_test, _{}, error(skill_failed, Message)),
    string(Message),
    \+ string_length(Message, 0).

test(invoke_rejects_non_string_result) :-
    skill_registry:clear_skills,
    minimal_spec(Spec),
    register_fixture(numeric_test, Spec),
    skill_registry:assertz(skill_registry:skill_run(numeric_test, _Args, 42)),
    skill_registry:skill_invoke(numeric_test, _{}, error(invalid_result, _)).

test(error_vocabulary_is_closed) :-
    forall(member(Code, [unknown_skill, invalid_descriptor, invalid_args,
                         unknown_arg, missing_arg, invalid_type,
                         no_implementation, skill_failed, invalid_result]),
           skill_registry:skill_error_code(Code)),
    findall(Code, skill_registry:skill_error_code(Code), Codes),
    length(Codes, 9).

test(clear_skills_resets_state) :-
    echo_spec(Spec),
    register_fixture(echo_test, Spec),
    assert_echo_run,
    skill_registry:clear_skills,
    \+ skill_registry:skill(echo_test, _),
    \+ skill_registry:skill_run(echo_test, _, _).

% --- flat row projections (pyswip marshalling) ---------------------------------

test(catalog_row_enumerates_sorted) :-
    skill_registry:clear_skills,
    echo_spec(EchoSpec),
    no_impl_spec(NoImplSpec),
    minimal_spec(MinimalSpec),
    register_fixture(echo_test, EchoSpec),
    assert_echo_run,
    register_fixture(no_impl_test, NoImplSpec),
    register_fixture(minimal_test, MinimalSpec),
    skill_registry:assertz(skill_registry:skill_run(minimal_test, _Args, "ok")),
    findall(row(Name, Description, SideEffect, Count),
        skill_registry:skill_catalog_row(Name, Description, SideEffect, Count),
        Rows),
    Rows == [row(echo_test, "Echo the supplied text back.", pure, 2),
             row(minimal_test, "Minimal skill.", pure, 0)].

test(arg_row_enumerates_declaration_order) :-
    skill_registry:clear_skills,
    echo_spec(Spec),
    register_fixture(echo_test, Spec),
    assert_echo_run,
    findall(row(Name, Index, ArgName, ArgType, Required, ArgDescription),
        skill_registry:skill_arg_row(Name, Index, ArgName, ArgType,
                                     Required, ArgDescription),
        Rows),
    Rows == [row(echo_test, 0, text, string, true, "Text to echo."),
             row(echo_test, 1, prefix, string, false, "Optional prefix.")].

% --- flat invoke rows ------------------------------------------------------------

test(invoke_row_ok_is_flat) :-
    skill_registry:clear_skills,
    echo_spec(Spec),
    register_fixture(echo_test, Spec),
    assert_echo_run,
    skill_registry:skill_invoke_row(echo_test, _{text:"hi"}, ok, "hi", none, none).

test(invoke_row_error_is_flat) :-
    skill_registry:clear_skills,
    skill_registry:skill_invoke_row(nosuch, _{}, error, none, unknown_skill, _).

test(result_cap_is_pinned) :-
    skill_registry:skill_result_cap(262144).

test(invoke_rejects_oversized_result) :-
    skill_registry:clear_skills,
    minimal_spec(Spec),
    register_fixture(big_test, Spec),
    length(Big, 262145),
    maplist(=(0'x), Big),
    atom_codes(BigAtom, Big),
    assertz(skill_registry:skill_run(big_test, _Args, BigAtom)),
    skill_registry:skill_invoke(big_test, _{}, error(invalid_result, _)),
    skill_registry:skill_invoke_row(big_test, _{}, error, none,
                                    invalid_result, _).

% --- helpers ------------------------------------------------------------------

register_fixture(Name, Spec) :-
    cleanup_skill(Name),
    skill_registry:assertz(skill_registry:skill(Name, Spec)).

cleanup_skill(Name) :-
    skill_registry:retractall(skill_registry:skill(Name, _)),
    skill_registry:retractall(skill_registry:skill_run(Name, _, _)).

assert_echo_run :-
    skill_registry:retractall(skill_registry:skill_run(echo_test, _, _)),
    skill_registry:assertz((skill_registry:skill_run(echo_test, Args, Echoed) :-
        get_dict(text, Args, Text),
        (   get_dict(prefix, Args, MaybePrefix)
        ->  format(string(Echoed), "~s~s", [MaybePrefix, Text])
        ;   Echoed = Text
        ))).

:- end_tests(skill_registry).
