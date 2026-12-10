%% ============================================================
%% intent_resolver_trace.pl -- DIAGNOSTIC ONLY
%%
%% Re-derivation wrappers over modules/intent_resolver.pl and
%% kb/intents.pl for scripts/resolver-traces.py (issue #364 research).
%% This module is NOT consulted by main.pl and ships in no wheel:
%% production resolution semantics are untouched. Every predicate
%% here calls the REAL production predicates via explicit module
%% qualification, so traces observe the exact deployed clause chain
%% (first-solution semantics preserved with once/1 where resolve/4
%% itself commits).
%% ============================================================

:- module(intent_resolver_trace, [
    trace_state_control/3,
    trace_todo_search/2,
    trace_coding_phrase/1,
    trace_missing_slots/3,
    trace_verb_head/3,
    trace_verb_intent/3,
    trace_gate/4,
    trace_ambiguous_todo_verb/1,
    trace_ambiguous_todo_skill/1,
    trace_todo_object_word/1,
    trace_is_filler/1,
    trace_resolve/5
]).

:- use_module('../modules/intent_resolver').
:- use_module('../modules/normalizer', [strip_fillers/2]).
:- use_module('../kb/intents').

% resolve/4 branch order (mirrors modules/intent_resolver.pl resolve/4):
% state_control -> timer -> alarm -> hello -> todo_search ->
% coding_sessions_phrase -> canonicalize/missing_slots/try_exact.

trace_state_control(State, Core, Intent) :-
    intent_resolver:state_control(State, Core, Intent).

trace_todo_search(Core, SearchArgs) :-
    intent_resolver:todo_search(Core, SearchArgs).

trace_coding_phrase(Core) :-
    intent_resolver:coding_sessions_phrase(Core).

% First missing_slots solution, exactly as resolve_canonical's cut commits it.
trace_missing_slots(Core, PendingIntent, Slots) :-
    once(intent_resolver:missing_slots(Core, PendingIntent, Slots)).

% First verb head, exactly as select_verb_head's cut commits it.
trace_verb_head(Core, Verb, Rest) :-
    once(intent_resolver:select_verb_head(Core, Verb, Rest)).

% First verb_intent solution, formatted for flat pyswip marshalling.
trace_verb_intent(Word, IntentString, ArityString) :-
    once(kb_intents:verb_intent(Word, Intent0, Arity)),
    format(atom(IntentString), '~q', [Intent0]),
    format(atom(ArityString), '~q', [Arity]).

% Gate decision over the SAME inputs try_exact feeds it. Verdicts:
%   pass_empty_rest        - gated pair, cut taken, empty remainder
%   pass_object_word       - gated pair, cut taken, remainder has todo object word
%   blocked_no_object_word - gated pair, cut taken, remainder unmatched (fall-through)
%   pass_catch_all_verb_not_ambiguous    - catch-all clause (issue #364 leak shape)
%   pass_catch_all_skill_not_ambiguous   - catch-all clause
%   pass_catch_all_ungated_pair          - catch-all clause
trace_gate(python(Skill), Word, Rest, pass_empty_rest) :-
    intent_resolver:ambiguous_todo_verb(Word),
    intent_resolver:ambiguous_todo_skill(Skill),
    Rest == [],
    !.
trace_gate(python(Skill), Word, Rest, pass_object_word) :-
    intent_resolver:ambiguous_todo_verb(Word),
    intent_resolver:ambiguous_todo_skill(Skill),
    member(Tok, Rest),
    kb_intents:todo_object_word(Tok),
    !.
trace_gate(python(Skill), Word, _, blocked_no_object_word) :-
    intent_resolver:ambiguous_todo_verb(Word),
    intent_resolver:ambiguous_todo_skill(Skill),
    !.
trace_gate(_, Word, _, pass_catch_all_verb_not_ambiguous) :-
    \+ intent_resolver:ambiguous_todo_verb(Word),
    !.
trace_gate(python(Skill), _, _, pass_catch_all_skill_not_ambiguous) :-
    \+ intent_resolver:ambiguous_todo_skill(Skill),
    !.
trace_gate(_, _, _, pass_catch_all_ungated_pair).

trace_ambiguous_todo_verb(Word) :-
    intent_resolver:ambiguous_todo_verb(Word).

trace_ambiguous_todo_skill(Skill) :-
    intent_resolver:ambiguous_todo_skill(Skill).

trace_todo_object_word(Tok) :-
    kb_intents:todo_object_word(Tok).

trace_is_filler(Tok) :-
    normalizer:is_filler(Tok).

% Full production resolution, catching failures so the driver can
% distinguish a clean fall-through from an exception.
trace_resolve(Raw, State, ok, IntentString, ArgsString) :-
    catch(intent_resolver:resolve(Raw, State, Intent0, Args0),
          Error, (format(atom(Reason), '~q', [Error]),
                  fail)),
    !,
    format(atom(IntentString), '~q', [Intent0]),
    format(atom(ArgsString), '~q', [Args0]).
trace_resolve(Raw, State, exception(Reason), '', '') :-
    catch(intent_resolver:resolve(Raw, State, _, _),
          Error, format(atom(Reason), '~q', [Error])),
    !.
trace_resolve(_, _, fail, '', '') :-
    !.
