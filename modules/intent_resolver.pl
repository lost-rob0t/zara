:- module(intent_resolver, [
    resolve/3,
    resolve/4,
    canonicalize_tokens/2,
    convert_number_atoms/2
]).
% todo_capture deprecated; Python skills handle todo capture.
:- use_module('../modules/normalizer', [strip_fillers/2]).
:- use_module(library(lists)).
:- use_module(normalizer).
:- use_module('../kb/intents').

%% ============================================================
%% PUBLIC API
%% ============================================================

resolve(Raw, Intent, Args) :-
    resolve(Raw, passive, Intent, Args).

resolve(Raw, State, Intent, Args) :-
    normalizer:normalize_string(Raw, Toks0),
    strip_fillers(Toks0, Core0),
    ( state_control(State, Core0, Intent)
    -> Args = []
    ; aux_question_tokens(Toks0, Core0, Args)
    -> Intent = ask
    ; timer_head_split(Core0, TimerTokens)
    -> parse_timer_command(TimerTokens, Args),
       Intent = timer
    ; memberchk(alarm, Core0)
    -> Intent = alarm,
       Args = []
    ; Core0 = [hello|Rest]
    -> Intent = python(say_hello),
       Args = Rest
    ; kb_intents:todo_intents_enabled,
      todo_search(Core0, SearchArgs)
    -> Intent = python(search_todos),
       Args = SearchArgs
    ; kb_intents:coding_intents_enabled,
      coding_sessions_phrase(Core0)
    -> Intent = python(list_code_sessions),
       Args = []
    ; canonicalize_tokens(Toks0, Toks),
      resolve_canonical(Toks, Intent, Args)
    ),
    !.

state_control(conversation, [stop], end_conversation).
state_control(conversation, [end], end_conversation).
state_control(dictation, [Word|_], dictation_stop) :-
    memberchk(Word, [stop, end, disable, deactivate]).
state_control(passive, [stop|_], stop).
state_control(passive, [end], end_conversation).

%% ============================================================
%% AUXILIARY QUESTIONS (issue #495)
%%
%% A core opening with an auxiliary interrogative ("did you open
%% youtube?", "have you listed my todos?") is a capability-recall
%% question. The verb-head scan would otherwise skip the auxiliary
%% and resolve the utterance exactly like the imperative, re-executing
%% the past action. It resolves to ask instead, which every consumer
%% routes to the conversational agent. The probe watches the raw
%% normalized tokens, not just the core: "could"/"would" are normalizer
%% fillers and would otherwise vanish before classification, and the
%% auxiliary may trail filler openers ("hey did you open youtube?").
%% do/does only count before a subject pronoun, so "do a search for
%% cats" stays an imperative search. The branch sits before the
%% timer branch so "did you set a timer for 5 minutes?" can never
%% re-set one. What-led questions need no clause here: the KB maps
%% "what" to ask(rest), so the verb head is already ask.
%% ============================================================

aux_question_tokens(Toks, Core, Core) :-
    aux_question_split(Toks, Aux, Rest),
    kb_intents:aux_question_word(Aux),
    aux_question_opener_ok(Aux, Rest),
    Rest = [_|_],
    Core = [_|_].

% The auxiliary may trail greeting/filler openers ("hey did you ...",
% "please did you ..."). could/would are fillers themselves, so the
% walk stops on an auxiliary word while skipping plain fillers.
aux_question_split([Aux|Rest], Aux, Rest).
aux_question_split([Tok|Toks], Aux, Rest) :-
    normalizer:is_filler(Tok),
    \+ kb_intents:aux_question_word(Tok),
    aux_question_split(Toks, Aux, Rest).

% do/does are imperatives ("do a search for cats") unless they
% address a subject ("do you have my todos?", "does it still work?")
aux_question_opener_ok(do, [Subject|_]) :-
    !,
    kb_intents:aux_question_subject(Subject).
aux_question_opener_ok(does, [Subject|_]) :-
    !,
    kb_intents:aux_question_subject(Subject).
aux_question_opener_ok(_, _).

todo_search([Word|Rest], Rest) :-
    memberchk(Word, [search, find]),
    member(TodoWord, Rest),
    memberchk(TodoWord, [todo, todos, task, tasks]),
    !.

coding_sessions_phrase(Tokens) :-
    append(_, [code, sessions], Tokens),
    !.
coding_sessions_phrase(Tokens) :-
    append(_, [coding, sessions], Tokens).

resolve_canonical(Toks, Intent, Args) :-
    missing_slots(Toks, PendingIntent, Slots),
    !,
    Intent = pending(PendingIntent),
    Args = Slots.
resolve_canonical(Toks, Intent, Args) :-
    try_exact(Toks, Intent, Args).

missing_slots([Word], open, [app]) :-
    memberchk(Word, [open, launch, start, run]).
missing_slots([Word], text, [contact, message]) :-
    memberchk(Word, [text, message, sms]).
missing_slots([Word, _], text, [message]) :-
    memberchk(Word, [text, message, sms]).
missing_slots([Word], python(schedule_todo), [task]) :-
    kb_intents:todo_intents_enabled,
    memberchk(Word, [schedule, sched, plan, set]).

% The timer token must be anchored: leading the core, or after one lead
% token (schedule verbs set/start, a vocative address, or a light
% imperative). Prose timers ("my pasta timer went off after 5 minutes")
% never resolve.
timer_head_split([timer|Rest], Rest).
timer_head_split([Lead, timer|Rest], Rest) :-
    timer_lead_token(Lead).
timer_head_split([Address, Lead, timer|Rest], Rest) :-
    kb_intents:address_word(Address),
    timer_lead_token(Lead).

timer_lead_token(set).
timer_lead_token(start).
timer_lead_token(Light) :-
    light_imperative_verb(Light).
timer_lead_token(Address) :-
    kb_intents:address_word(Address).

% The duration pair must be reachable from the timer token through an
% optional "<label-marker> <name>" prefix only ("set timer named pasta
% for 1 hour"). Prose offsets ("the timer of 5 minutes ago") never
% parse; the name may trail the duration ("timer 5 minutes called tea").
parse_timer_command(TimerTokens, [Seconds, Name]) :-
    duration_split(TimerTokens, PrefixTokens, SuffixTokens, AmountToken, UnitToken),
    timer_name_prefix(PrefixTokens, NamePrefix),
    number_token(AmountToken, Amount),
    Amount >= 0,
    normalize_unit(UnitToken, Unit),
    unit_seconds(Unit, Amount, Seconds),
    exclude(timer_name_label, SuffixTokens, SuffixName),
    append(NamePrefix, SuffixName, NameTokens),
    timer_name(NameTokens, Name),
    !.

duration_split([AmountToken, UnitToken|Suffix], [], Suffix, AmountToken, UnitToken).
duration_split([Marker, NameToken|Rest], [Marker, NameToken|PrefixName], Suffix, A, U) :-
    timer_label_marker(Marker),
    duration_split(Rest, PrefixName, Suffix, A, U).

timer_label_marker(named).
timer_label_marker(called).

timer_name_prefix([], []).
timer_name_prefix([Marker|NameTokens], NameTokens) :-
    timer_label_marker(Marker).

number_token(Number, Number) :-
    number(Number), !.
number_token(Token, Number) :-
    atom(Token),
    catch(atom_number(Token, Number), _, fail).

unit_seconds(seconds, Amount, Amount).
unit_seconds(minutes, Amount, Seconds) :-
    Seconds is Amount * 60.
unit_seconds(hours, Amount, Seconds) :-
    Seconds is Amount * 3600.

timer_name_label(called).
timer_name_label(named).
timer_name_label(for).

timer_name([], '').
timer_name(Tokens, Name) :-
    atomic_list_concat(Tokens, ' ', Name).

canonicalize_tokens(Toks0, Toks) :-
    strip_fillers(Toks0, Core0),
    ( select_verb_head(Core0, Verb, Rest)
    -> ( member(Verb, [why, what, how, when, where, who]) ->
        Toks = [Verb|Rest]
    ; Toks = [Verb|Rest]
    )
    ; Toks = Core0
    ).

%% ============================================================
%% VERB MATCHING
%% ============================================================

try_exact([Word|Rest], Intent, Args) :-
    ( kb_intents:verb_intent(Word, Intent, Arity) ->
        ( todo_skill_gate(Intent, Word, Rest) ->
            ( Arity = rest, member(Word, [why, what, how, when, where, who]) ->
                Args = [Word|Rest]
            ; terminal_intent(Intent), Rest \== [] ->
                fail
            ; extract_args(Arity, Rest, Intent, Args)
            )
        ; fail
        )
    ; fail ).

% Session-terminal verbs claim only bare utterances: "the end is near"
% must reach the conversational agent, never end the session.
terminal_intent(end_conversation).
terminal_intent(stop).

%% ============================================================
%% TODO SKILL GATING
%%
%% Generic verbs whose KB mapping lands on a todo skill must not claim
%% turns that are not about todos (issue #363). The gate succeeds only
%% for allowed combinations; gated combinations with an unmatched
%% remainder fail the whole deterministic resolution so the turn falls
%% through to the conversational agent. Capture-style verbs (schedule,
%% plan, note, remind, task, add) keep payload semantics and stay
%% ungated.
%% ============================================================

ambiguous_todo_verb(show).
ambiguous_todo_verb(list).
ambiguous_todo_verb(set).
ambiguous_todo_verb(edit).
ambiguous_todo_verb(update).
ambiguous_todo_verb(export).

ambiguous_todo_skill(list_todos).
ambiguous_todo_skill(schedule_todo).
ambiguous_todo_skill(edit_todo).
ambiguous_todo_skill(export_todos).

todo_skill_gate(python(Skill), Word, Rest) :-
    ambiguous_todo_verb(Word),
    ambiguous_todo_skill(Skill),
    !,
    ( Rest == []
    ; member(Tok, Rest),
      kb_intents:todo_object_word(Tok)
    ).
todo_skill_gate(_, _, _).

%% ============================================================
%% VERB SELECTION
%%
%% The verb head must lead the core: the first token, or the first
%% token after a leading light imperative verb ("do a search for
%% cats", "take a screenshot"). Prose with a verb-like token anywhere
%% else must never resolve — mid-utterance captures misrouted quoted
%% prose into executable intents (2026-12-16/17 live session); failing
%% here routes the turn to the conversational agent (rage/364
%% ask-vs-guess).
%% ============================================================

select_verb_head([Verb|Rest], Verb, Rest) :-
    kb_intents:verb_intent(Verb, _, _),
    !.
select_verb_head([Light, Verb|Rest], Verb, Rest) :-
    light_imperative_verb(Light),
    kb_intents:verb_intent(Verb, _, _),
    !.
select_verb_head([Address, Verb|Rest], Verb, Rest) :-
    kb_intents:address_word(Address),
    kb_intents:verb_intent(Verb, _, _),
    !.

% Light imperative verbs that precede an object-noun intent verb.
light_imperative_verb(do).
light_imperative_verb(take).
light_imperative_verb(make).

%%============================================================
%%integer Extraction
%%============================================================
convert_number_atoms([], []).

convert_number_atoms([Tok|Rest], [Num|ParsedRest]) :-
    atom(Tok),
    catch(atom_number(Tok, Num), _, fail),
    convert_number_atoms(Rest, ParsedRest).

convert_number_atoms([Tok|Rest], [Tok|ParsedRest]) :-
    convert_number_atoms(Rest, ParsedRest).

%=============================================================
% Units
%=============================================================
/* normalize_unit(+Raw, -Unit)
   Converts different spellings of units to a canonical form.
*/

normalize_unit(minutes, minutes).
normalize_unit(minute, minutes).
normalize_unit(min, minutes).

normalize_unit(seconds, seconds).
normalize_unit(second, seconds).
normalize_unit(sec, seconds).
normalize_unit(s, seconds).

normalize_unit(hours, hours).
normalize_unit(hour, hours).
normalize_unit(hr, hours).
normalize_unit(hrs, hours).
normalize_unit(h, hours).

%% ============================================================
%% ARGUMENT EXTRACTION
%% ============================================================

extract_args(0, _, _, []).
extract_args(1, Rest, Intent, [Arg]) :-
    arg1(Intent, Rest, Arg), !.
extract_args(2, Rest, Intent, [A,B]) :-
    arg2(Intent, Rest, A, B), !.
extract_args(rest, Rest, _Intent, Args) :-
    Args = Rest.
extract_args(_, Rest, _Intent, Rest).

arg1(play, Rest, Media) :-
    drop_preps([of,for,to,me,some], Rest, R1),
    head_atom(R1, Media).
arg1(call, Rest, Contact) :-
    drop_preps([to], Rest, R),
    head_atom(R, Contact).
arg1(open, Rest, App) :-
    head_atom(Rest, App).
arg1(resume, _, _) :-
    fail.
arg1(_, Rest, X) :-
    head_atom(Rest, X).

arg2(text, [Contact|MsgParts], Contact, Message) :-
    atomic_list_concat(MsgParts, ' ', Message), !.
arg2(_, Rest, A, B) :-
    Rest = [A|Tail],
    head_atom(Tail, B).

%% ============================================================
%% UTILITY PREDICATES
%% ============================================================

head_atom([], '').
head_atom([H|_], H).

drop_preps([], Rest, Rest).
drop_preps([Prep|Preps], [H|T], Rest) :-
    (H = Prep -> drop_preps(Preps, T, Rest) ; Rest = [H|T]).
drop_preps(Preps, [], []) :-
    Preps = [_|_].