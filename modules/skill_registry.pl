:- module(skill_registry, [
    skill_protocol/1,
    skill/2,
    skill_run/3,
    clear_skills/0,
    valid_skill_name/1,
    skill_error_code/1,
    skill_result_cap/1,
    skill_problem/2,
    skill_problems/2,
    valid_skill/1,
    skill_descriptor/3,
    skill_args/2,
    skill_catalog_rows/1,
    skill_arg_rows/1,
    skill_catalog_row/4,
    skill_arg_row/6,
    skill_invoke/3,
    skill_invoke_row/6
]).
% Portable ZARA-SKILL/1 codec: the registration and execution contract for
% prolog-native zara runtime skills.
%
% Skills register through multifile facts — the same authoring idiom as
% prolog-rlm's rlm_tool_loader:tool_pack/2 — so skill files are plain
% SWI-Prolog consultable by the in-process pyswip engine today and by the
% ZARA-RUNTIME/1 prolog-rlm sidecar unchanged in the later migration step:
%
%   :- module(zara_skill_<name>, []).
%   :- multifile skill_registry:skill/2.
%   :- multifile skill_registry:skill_run/3.
%
%   skill_registry:skill(<name>, skill([
%       description("..."),           % required, 1..1024 chars
%       side_effect(pure),            % pure|read|write|process, default pure
%       arg(<name>, string, [required(true), description("...")])
%   ])).
%   skill_registry:skill_run(<name>, ArgsDict, Text) :- ...
%
% Names are lowercase snake atoms [a-z][a-z0-9_]*. ArgsDict is a SWI dict
% keyed by declared arg names; Text is a string (atoms are accepted and
% coerced). Invocation projects problems into the closed error vocabulary
% instead of throwing, so remote hosts read one binding.
%
% Flat row projections (skill_catalog_rows/1, skill_arg_rows/1) exist because
% nested compounds stringify under pyswip marshalling — the frame_head_row/
% plan_head_row pattern.
%
% Pure: no I/O; the only mutation surface is the dynamic multifile state,
% owned by the loader (consult) and clear_skills/0 (reload).

:- dynamic skill/2.
:- multifile skill/2.
:- dynamic skill_run/3.
:- multifile skill_run/3.

skill_protocol('ZARA-SKILL/1').

% Bounded outputs are a repository invariant (json_limits, the ZARA-RUNTIME/1
% 262144 response bound): results above the cap fail closed as invalid_result
% instead of marshalling an unbounded string into the host.
skill_result_cap(262144).

skill_error_code(unknown_skill).
skill_error_code(invalid_descriptor).
skill_error_code(invalid_args).
skill_error_code(unknown_arg).
skill_error_code(missing_arg).
skill_error_code(invalid_type).
skill_error_code(no_implementation).
skill_error_code(skill_failed).
skill_error_code(invalid_result).

side_effect_domain(pure).
side_effect_domain(read).
side_effect_domain(write).
side_effect_domain(process).

arg_type_domain(string).
arg_type_domain(integer).
arg_type_domain(number).
arg_type_domain(boolean).

valid_skill_name(Name) :-
    atom(Name),
    Name \== '',
    atom_codes(Name, Codes),
    name_codes(Codes).

name_codes([First|Rest]) :-
    lower_code(First),
    tail_name_codes(Rest).

tail_name_codes([]).
tail_name_codes([Code|Rest]) :-
    (   lower_code(Code)
    ;   between(0'0, 0'9, Code)
    ;   Code == 0'_
    ),
    tail_name_codes(Rest).

lower_code(Code) :-
    between(0'a, 0'z, Code).

% --- registration state --------------------------------------------------------

clear_skills :-
    retractall(skill(_, _)),
    retractall(skill_run(_, _, _)).

% --- descriptor validation ------------------------------------------------------

skill_problem(Name, Problem) :-
    skill_problems(Name, Problems),
    member(Problem, Problems).

skill_problems(Name, Problems) :-
    (   \+ valid_skill_name(Name)
    ->  Problems = [bad_name]
    ;   skill(Name, Spec)
    ->  (   Spec = skill(Meta)
        ->  meta_problems(Name, Meta, Problems)
        ;   Problems = [bad_spec]
        )
    ;   Problems = []
    ).

meta_problems(Name, Meta, Problems) :-
    description_problem(Meta, DescriptionProblems),
    side_effect_problem(Meta, SideEffectProblems),
    (   clause(skill_run(Name, _, _), _)
    ->  ImplementationProblems = []
    ;   ImplementationProblems = [missing_implementation]
    ),
    args_problems(Meta, ArgProblems),
    append([DescriptionProblems, SideEffectProblems,
            ImplementationProblems, ArgProblems], Problems).

description_problem(Meta, Problems) :-
    (   meta_member(Meta, description(D)),
        string(D),
        string_length(D, Length),
        Length > 0,
        Length =< 1024
    ->  Problems = []
    ;   Problems = [bad_description]
    ).

side_effect_problem(Meta, Problems) :-
    (   meta_member(Meta, side_effect(SideEffect))
    ->  (   side_effect_domain(SideEffect)
        ->  Problems = []
        ;   Problems = [bad_side_effect(SideEffect)]
        )
    ;   Problems = []
    ).

args_problems(Meta, Problems) :-
    meta_args(Meta, ArgTerms),
    arg_term_problems(ArgTerms, [], Problems).

meta_args([], []).
meta_args([ArgTerm|Rest], [ArgTerm|More]) :-
    ArgTerm = arg(_, _, _),
    !,
    meta_args(Rest, More).
meta_args([_|Rest], More) :-
    meta_args(Rest, More).

arg_term_problems([], _, []).
arg_term_problems([First|Rest], Seen, Problems) :-
    (   First \= arg(_, _, _)
    ->  Problems = [malformed_arg|More],
        NextSeen = Seen
    ;   First = arg(ArgName, ArgType, Options),
        (   arg_problem(ArgName, ArgType, Options, Seen, Problem)
        ->  Problems = [Problem|More],
            NextSeen = [ArgName|Seen]
        ;   Problems = More,
            NextSeen = [ArgName|Seen]
        )
    ),
    arg_term_problems(Rest, NextSeen, More).

arg_problem(ArgName, _, _, _, bad_arg(ArgName, bad_arg_name)) :-
    \+ valid_skill_name(ArgName),
    !.
arg_problem(ArgName, ArgType, _, _, bad_arg(ArgName, bad_type)) :-
    \+ arg_type_domain(ArgType),
    !.
arg_problem(ArgName, _, Options, _, bad_arg(ArgName, bad_options)) :-
    \+ valid_options(Options),
    !.
arg_problem(ArgName, _, _, Seen, bad_arg(ArgName, duplicate)) :-
    member(ArgName, Seen),
    !.

valid_options(Options) :-
    is_list(Options),
    forall(member(Option, Options), valid_option(Option)).

valid_option(required(Required)) :-
    Required == true.
valid_option(required(Required)) :-
    Required == false.
valid_option(description(Text)) :-
    string(Text).

valid_skill(Name) :-
    skill(Name, _),
    \+ skill_problems(Name, [_|_]).

% --- projections ----------------------------------------------------------------

skill_descriptor(Name, Description, SideEffect) :-
    once((valid_skill(Name),
          skill(Name, skill(Meta)),
          meta_first(Meta, description(Description)),
          (   meta_first(Meta, side_effect(SideEffect))
          ->  true
          ;   SideEffect = pure
          ))).

skill_args(Name, Args) :-
    once((valid_skill(Name),
          skill(Name, skill(Meta)),
          meta_args(Meta, ArgTerms),
          args_projection(ArgTerms, Args))).

args_projection([], []).
args_projection([arg(ArgName, ArgType, Options)|Rest],
                [arg(ArgName, ArgType, Required, Description)|More]) :-
    (   meta_first(Options, required(Required))
    ->  true
    ;   Required = false
    ),
    (   meta_first(Options, description(Description))
    ->  true
    ;   Description = ""
    ),
    args_projection(Rest, More).

skill_catalog_rows(Rows) :-
    valid_skill_names(Names),
    findall(Row,
        (   member(Name, Names),
            skill_descriptor(Name, Description, SideEffect),
            skill_args(Name, Args),
            length(Args, ArgCount),
            Row = catalog_row(Name, Description, SideEffect, ArgCount)
        ),
        Rows).

skill_arg_rows(Rows) :-
    valid_skill_names(Names),
    findall(Row,
        (   member(Name, Names),
            skill_args(Name, Args),
            nth0(Index, Args, arg(ArgName, ArgType, Required, Description)),
            Row = arg_row(Name, Index, ArgName, ArgType, Required, Description)
        ),
        Rows).

skill_catalog_row(Name, Description, SideEffect, ArgCount) :-
    valid_skill_names(Names),
    meta_member(Names, Name),
    skill_descriptor(Name, Description, SideEffect),
    skill_args(Name, Args),
    length(Args, ArgCount).

skill_arg_row(Name, Index, ArgName, ArgType, Required, Description) :-
    valid_skill_names(Names),
    meta_member(Names, Name),
    skill_args(Name, Args),
    nth0(Index, Args, arg(ArgName, ArgType, Required, Description)).

valid_skill_names(Names) :-
    (   setof(Name, valid_skill(Name), Names)
    ->  true
    ;   Names = []
    ).

meta_member([Head|_], Head).
meta_member([_|Rest], Head) :-
    meta_member(Rest, Head).

meta_first(Meta, Template) :-
    meta_member(Meta, Template),
    !.

% --- invocation ------------------------------------------------------------------

skill_invoke(Name, Args, Result) :-
    % Functional single-result contract: one terminal result per invocation,
    % never a choicepoint surface for callers.
    once(skill_invoke_step(Name, Args, Result)).

skill_invoke_row(Name, ArgsDict, StatusKind, Text, ErrorCode, ErrorMessage) :-
    skill_invoke(Name, ArgsDict, Result),
    result_row(Result, StatusKind, Text, ErrorCode, ErrorMessage).

result_row(ok(Text), ok, Text, none, none).
result_row(error(Code, Message), error, none, Code, Message).

skill_invoke_step(Name, Args, Result) :-
    (   \+ skill(Name, _)
    ->  Result = error(unknown_skill, "no such skill")
    ;   skill_problems(Name, [First|_])
    ->  describe_problem(First, Message),
        Result = error(invalid_descriptor, Message)
    ;   \+ is_dict(Args)
    ->  Result = error(invalid_args, "args must be a dict")
    ;   validate_args(Name, Args, Problem)
    ->  functor(Problem, Code, _),
        describe_problem(Problem, Message),
        Result = error(Code, Message)
    ;   run_skill(Name, Args, Result)
    ).

validate_args(Name, Args, Problem) :-
    skill_args(Name, Declared),
    (   first_arg_problem(Declared, Args, Problem)
    ->  true
    ;   first_unknown_arg(Declared, Args, Problem)
    ->  true
    ;   \+ skill_run_clause(Name)
    ->  Problem = no_implementation
    ).

skill_run_clause(Name) :-
    clause(skill_run(Name, _, _), _).

first_arg_problem([], _, _) :-
    fail.
first_arg_problem([arg(ArgName, ArgType, Required, _)|Rest], Args, Problem) :-
    (   get_dict(ArgName, Args, Value)
    ->  (   check_type(ArgType, Value)
        ->  first_arg_problem(Rest, Args, Problem)
        ;   Problem = invalid_type(ArgName)
        )
    ;   Required == true
    ->  Problem = missing_arg(ArgName)
    ;   first_arg_problem(Rest, Args, Problem)
    ).

first_unknown_arg(Declared, Args, unknown_arg(Key)) :-
    dict_pairs(Args, _, Pairs),
    member(Key-_, Pairs),
    \+ meta_member(Declared, arg(Key, _, _, _)).

check_type(string, Value) :-
    string(Value).
check_type(integer, Value) :-
    integer(Value).
check_type(number, Value) :-
    number(Value).
check_type(boolean, true).
check_type(boolean, false).

run_skill(Name, Args, Result) :-
    catch(
        once((   skill_run(Name, Args, Raw)
             ->  normalize_result(Raw, RawResult)
             ;   RawResult = error(skill_failed, "skill_run failed")
             )),
        Error,
        (   message_to_string(Error, Message)
        ->  RawResult = error(skill_failed, Message)
        ;   RawResult = error(skill_failed, "skill_run raised an unprintable error")
        )
    ),
    normalize_result_capped(RawResult, Result).

normalize_result(Text, ok(Text)) :-
    string(Text),
    !.
normalize_result(Atom, ok(Text)) :-
    atom(Atom),
    atom_string(Atom, Text),
    !.
normalize_result(_, error(invalid_result, "skill result must be a string")).

% Run normalization first, then enforce the bounded-output contract on the
% terminal form so every caller sees the same cap.
normalize_result_capped(Result0, Result) :-
    skill_result_cap(Cap),
    (   Result0 = ok(Text),
        string_length(Text, Length),
        Length > Cap
    ->  Result = error(invalid_result, "skill result exceeds the result cap")
    ;   Result = Result0
    ).

describe_problem(unknown_arg(Name), Message) :-
    format(string(Message), "unknown argument: ~w", [Name]).
describe_problem(missing_arg(Name), Message) :-
    format(string(Message), "missing required argument: ~w", [Name]).
describe_problem(invalid_type(Name), Message) :-
    format(string(Message), "argument has the wrong type: ~w", [Name]).
describe_problem(no_implementation, "no skill_run/3 clause is registered").
describe_problem(bad_name, "skill name must be a lowercase snake atom").
describe_problem(bad_spec, "descriptor must be skill(Meta)").
describe_problem(bad_description,
    "description must be a string of 1..1024 characters").
describe_problem(bad_side_effect(SideEffect), Message) :-
    format(string(Message),
           "side_effect must be pure|read|write|process, got ~w", [SideEffect]).
describe_problem(bad_arg(Name, Reason), Message) :-
    format(string(Message), "argument ~w is invalid: ~w", [Name, Reason]).
describe_problem(malformed_arg, "arg must be arg(Name, Type, Options)").
describe_problem(Problem, Message) :-
    format(string(Message), "~w", [Problem]).
