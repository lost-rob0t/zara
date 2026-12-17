:- module(command_loop, [
    handle_command/1,
    execute_resolved/3,
    advice_command_loop/3,
    command_handler/2,
    query_touches_effects/1
]).

:- use_module(intent_resolver, [convert_number_atoms/2]).
:- use_module(llm_client, [llm_query_with_history/2]).
:- use_module(hooks_loader, [hook_policy/2]).
:- use_module('../kb/intents').
:- use_module('../kb/tool_effects').
:- use_module('commands').
:- use_module('zara_hooks').

:- use_module(library(terms)).

:- dynamic command_handler/2.
:- multifile command_handler/2.

% Static classifier: true when the goal text reaches a predicate the KB
% flags as effecting (kb/tool_effects.pl:effect_predicate/1). Pure term
% inspection - nothing executes. Parse failures classify as read, since
% a goal Prolog cannot read cannot execute anything either.
query_touches_effects(String) :-
    catch(
        (   ensure_goal_term(String, Term),
            term_touches_effects(Term)
        ),
        _Error,
        fail
    ).

ensure_goal_term(String, Term) :-
    atom_string(String, Text),
    (   sub_atom(Text, _, 1, 0, ".")
    ->  read_term_from_atom(Text, Term, [])
    ;   string_concat(Text, ".", Padded),
        read_term_from_atom(Padded, Term, [])
    ).

term_touches_effects(Term) :-
    sub_term(Sub, Term),
    sub_touches_effect(Sub),
    !.

sub_touches_effect(Goal) :-
    compound(Goal),
    functor(Goal, Name, Arity),
    kb_tool_effects:effect_predicate(Name / Arity).
% call/N is a dynamic dispatch whose target the KB cannot statically see;
% treat every call/N sub-term as reaching effects (fail closed).
sub_touches_effect(Goal) :-
    compound(Goal),
    functor(Goal, call, _),
    !.
% A goal whose functor names an effecting tool (kb_tool_effects:effecting_tool/1,
% i.e. tool_effect/3 with Class \= read) is a tool invocation regardless of
% arity. Bare atom mentions stay data and are not flagged, so read-shaped
% queries that merely mention a tool name (e.g. verb_intent(open, ...))
% classify pure as before.
sub_touches_effect(Goal) :-
    compound(Goal),
    functor(Goal, Name, _),
    kb_tool_effects:effecting_tool(Name),
    !.
sub_touches_effect(Goal) :-
    atom(Goal),
    kb_tool_effects:effect_predicate(Goal / 0).

handle_command(String) :-
    zara_hooks:acknowledge,
    format('DEBUG: Input string: "~w"~n', [String]),
    resolution_result(String, Resolution),
    handle_resolution(Resolution).

handle_resolution(resolved(Intent, Args)) :-
    format('DEBUG: Resolved - Intent: ~w, Args: ~w~n', [Intent, Args]),
    execute_resolved(Intent, Args, Result),
    Result = command_result(success, Intent, Args, none).
handle_resolution(Result) :-
    Result = command_result(failure, command_resolution, _, _),
    zara_hooks:reply_result(Result),
    fail.

resolution_result(String, Result) :-
    catch(
        ( once(resolve_command(String, Intent, Args))
        -> Result = resolved(Intent, Args)
        ;  Result = command_result(failure, command_resolution,
                                   [String], failed)
        ),
        Error,
        Result = command_result(failure, command_resolution,
                                [String], exception(Error))
    ).

resolve_command(String, Intent, Args) :-
    intent_resolver:resolve(String, Intent, ArgsRaw),
    !,
    convert_number_atoms(ArgsRaw, Args).
resolve_command(String, Intent, Args) :-
    format('DEBUG: Initial resolution failed, falling back to LLM rewrite~n'),
    rewrite_with_llm(String, Intent, Args).

execute_resolved(Intent, Args, Result) :-
    execution_result(Intent, Args, Result),
    zara_hooks:reply_result(Result).

execution_result(Intent, Args, Result) :-
    ( advice_command_loop(Intent, Args, AdviceResult)
    -> Result = AdviceResult
    ; core_execution_result(Intent, Args, Result)
    ).

advice_command_loop(Intent, Args, Result) :-
    hook_policy(true, true),
    catch(
        ( command_handler(Intent, Args)
        -> Result = command_result(success, Intent, Args, none)
        ; fail
        ),
        Error,
        Result = command_result(failure, Intent, Args, exception(Error))
    ).

core_execution_result(Intent, Args, Result) :-
    catch(
        ( commands:execute(Intent, Args)
        -> Result = command_result(success, Intent, Args, none)
        ;  Result = command_result(failure, Intent, Args, failed)
        ),
        Error,
        Result = command_result(failure, Intent, Args, exception(Error))
    ).

rewrite_with_llm(UserInput, Intent, Args) :-
    format(string(Prompt),
"Rewrite the following user request into a single canonical command with:\n- intent: one of [greet, play, pause, stop, resume, next, skip, call, text, open, lock, unlock, search, navigate, ask, dictation_start, dictation_stop]\n- args: array of atoms/strings (1 or 2 as needed)\n- Only return compact JSON: {\"intent\":\"...\",\"args\":[...]}\nUser: ~w", [UserInput]),
    llm_client:llm_query_with_history(Prompt, Resp),
    extract_json_intent(Resp, Intent, Args).

extract_json_intent(Resp, Intent, Args) :-
    catch(
        ( atom_json_dict(Resp, Dict, []),
          Intent = Dict.intent,
          Args = Dict.args
        ),
        _,
        (Intent = ask, Args = [Resp])
    ).
