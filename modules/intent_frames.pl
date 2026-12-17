:- module(intent_frames, [resolve_frames/4, frame_head_row/9, frame_slot_row/8, cancel_phrase/1]).
% Pure IntentFrame resolution (issue #156, contract docs/intentframe-contract.md).
%
% resolve_frames(+Text, +State, +Context, -Frames)
%   Text    atom or string utterance
%   State   passive | conversation | dictation (unchanged gate semantics)
%   Context [] or partial_frame(Frame0, Missing) with an open clarification
%           session frame
%   Frames  list of frame/3 terms (contract section 2, portable subset:
%           plain compounds + lists only)
%
% Pure: no assert/retract, no dynamic goals from user strings, no I/O.

:- use_module('../modules/normalizer', [normalize_string/2, strip_fillers/2, is_filler/1]).
:- use_module('../kb/intents').

%% ============================================================
%% Entry point
%% ============================================================

resolve_frames(Text, State, Context, Frames) :-
    text_atom(Text, TextAtom),
    normalize_string(TextAtom, RawTokens),
    ( Context = partial_frame(Frame0, _) ->
        resolve_follow_up(RawTokens, Frame0, Frames)
    ; resolve_fresh(RawTokens, State, Frames)
    ),
    !.

text_atom(Text, Text) :-
    atom(Text),
    !.
text_atom(Text, Atom) :-
    string(Text),
    string_codes(Text, Codes),
    atom_codes(Atom, Codes).

%% ============================================================
%% Fresh resolution
%% ============================================================

resolve_fresh(RawTokens, _State, [Frame]) :-
    cancellation_tokens(RawTokens, _),
    !,
    cancel_frame(Frame).
resolve_fresh(RawTokens, State, [Frame]) :-
    state_control_frame(State, RawTokens, Frame),
    !.
resolve_fresh(RawTokens, _State, Frames) :-
    correction_tokens(RawTokens, Tail),
    !,
    strip_fillers(Tail, Core),
    frame_for_core(Core, correction, Frames).
resolve_fresh(RawTokens, _State, [Frame]) :-
    aux_question_tokens(RawTokens, QueryTokens),
    !,
    frame_from_args(ask, QueryTokens, follow_up, Frame).
resolve_fresh(RawTokens, _State, Frames) :-
    strip_fillers(RawTokens, Core),
    frame_for_core(Core, follow_up, Frames).

%% ============================================================
%% Auxiliary questions (issue #495)
%%
%% A core opening with an auxiliary interrogative ("did you open
%% youtube?", "have you listed my todos?") is a capability-recall
%% question. The verb-head scan would otherwise skip the auxiliary
%% and project the imperative frame (a complete app.open frame
%% re-executes the past action on the dispatch path), so it projects
%% a conversation.ask recall frame instead, before the generic
%% frame_for_core fall-through. The probe watches the raw tokens:
%% "could"/"would" are normalizer fillers and would otherwise vanish
%% before classification, and the auxiliary may trail filler openers
%% ("hey did you open youtube"). do/does only count before a subject
%% pronoun, so "do a search for cats" stays an imperative search.
%% What-led questions need no clause
%% here: the KB maps "what" to ask(rest), so the verb head is
%% already ask.
%% ============================================================

aux_question_tokens(RawTokens, QueryTokens) :-
    aux_question_split(RawTokens, Aux, Rest),
    kb_intents:aux_question_word(Aux),
    aux_question_opener_ok(Aux, Rest),
    strip_fillers(Rest, QueryTokens),
    QueryTokens = [_|_].

% The auxiliary may trail greeting/filler openers ("hey did you ...",
% "hey could you ..."). could/would are fillers themselves, so the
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

%% ============================================================
%% Cancellation (contract section 4; host closes the open frame)
%% ============================================================

cancel_phrase("never mind").
cancel_phrase("nevermind").
cancel_phrase("forget it").
cancel_phrase("cancel").
cancel_phrase("cancel that").

cancellation_tokens(Tokens, cancel) :-
    append([never, mind], _, Tokens).
cancellation_tokens(Tokens, cancel) :-
    append([nevermind], _, Tokens).
cancellation_tokens(Tokens, cancel) :-
    append([forget, it], _, Tokens).
cancellation_tokens(Tokens, cancel) :-
    append([cancel], _, Tokens).
cancellation_tokens(Tokens, cancel) :-
    append([cancel, that], _, Tokens).

cancel_frame(frame(intent(ns(conversation), name(cancel)), [], complete)).

%% ============================================================
%% State gates (legacy state_control semantics, projected)
%% ============================================================

state_control_frame(passive, [stop],
    frame(intent(ns(conversation), name(end)), [], complete)).
state_control_frame(passive, [end],
    frame(intent(ns(conversation), name(end)), [], complete)).
state_control_frame(conversation, [Word],
    frame(intent(ns(conversation), name(end)), [], complete)) :-
    memberchk(Word, [stop, end]).
state_control_frame(dictation, [Word|_], Frame) :-
    memberchk(Word, [stop, end, disable, deactivate]),
    Frame = frame(intent(ns(dictation), name(stop)), [], complete).

%% ============================================================
%% Correction markers (detected pre-filler-strip; "actually" is a filler)
%% ============================================================

correction_tokens([actually|Tail], Tail) :- Tail = [_|_].
correction_tokens([no|Tail], Tail) :- Tail = [_|_].
correction_tokens([make, that|Tail], Tail) :- Tail = [_|_].
correction_tokens([make, it|Tail], Tail) :- Tail = [_|_].
correction_tokens([change, that, to|Tail], Tail) :- Tail = [_|_].
correction_tokens([change, it, to|Tail], Tail) :- Tail = [_|_].

%% ============================================================
%% Verb head selection (KB single verb authority; verb_intent heads
%% outrank python_skill_intent heads so "set a timer" never becomes a
%% schedule_todo hijack)
%% ============================================================

frame_head(Tokens, head(Word, Intent, Arity), Rest) :-
    scan_verb_head(Tokens, Word, Intent, Arity, Rest),
    !.
frame_head(Tokens, head(Word, python(Skill), rest), Rest) :-
    scan_skill_head(Tokens, Word, Skill, Rest),
    !.

% The head must lead the tokens: first token, or the first token after
% a leading light imperative verb ("do a search for cats", "take a
% screenshot"). Mid-utterance verb-like tokens must never capture
% prose; failing here leaves the turn frameless so the runtime
% delegates to the conversational agent (rage/364 ask-vs-guess).
scan_verb_head([Word|Rest], Word, Intent, Arity, Rest) :-
    kb_intents:verb_intent(Word, Intent, Arity),
    !.
scan_verb_head([Light, Word|Rest], Word, Intent, Arity, Rest) :-
    light_imperative_verb(Light),
    kb_intents:verb_intent(Word, Intent, Arity),
    !.
scan_verb_head([Address, Word|Rest], Word, Intent, Arity, Rest) :-
    kb_intents:address_word(Address),
    kb_intents:verb_intent(Word, Intent, Arity),
    !.

scan_skill_head([Word|Rest], Word, Skill, Rest) :-
    kb_intents:python_skill_intent(Word, Skill, _),
    !.
scan_skill_head([Light, Word|Rest], Word, Skill, Rest) :-
    light_imperative_verb(Light),
    kb_intents:python_skill_intent(Word, Skill, _),
    !.
scan_skill_head([Address, Word|Rest], Word, Skill, Rest) :-
    kb_intents:address_word(Address),
    kb_intents:python_skill_intent(Word, Skill, _),
    !.

frame_head_([Word|Rest]) :-
    lead_head_intent(Word, Intent),
    \+ ( terminal_intent(Intent), Rest \== [] ).
frame_head_([Light, Word|Rest]) :-
    light_imperative_verb(Light),
    lead_head_intent(Word, Intent),
    \+ ( terminal_intent(Intent), Rest \== [] ).
frame_head_([Address, Word|Rest]) :-
    kb_intents:address_word(Address),
    lead_head_intent(Word, Intent),
    \+ ( terminal_intent(Intent), Rest \== [] ).

lead_head_intent(Word, Intent) :-
    ( kb_intents:verb_intent(Word, Intent, _)
    ; kb_intents:python_skill_intent(Word, _, Intent)
    ).

% Session-terminal intents claim only bare utterances: "the end is
% near" must stay frameless so the turn converses instead of ending.
terminal_intent(end_conversation).
terminal_intent(stop).

% Light imperative verbs that precede an object-noun intent verb.
light_imperative_verb(do).
light_imperative_verb(take).
light_imperative_verb(make).

%% ============================================================
%% Core -> frame
%% ============================================================

frame_for_core([], _Correction, []).
frame_for_core(Core, Correction, Frames) :-
    timer_head_split(Core, TimerRest),
    !,
    ( frame_from_args(timer, TimerRest, Correction, Frame)
    ->  Frames = [Frame]
    ;   Frames = []
    ).
frame_for_core(Core, Correction, Frames) :-
    frame_head_(Core),
    !,
    ( frame_head(Core, head(Head, Intent, _Arity), Rest),
      project_frame(Head, Intent, Rest, Correction, Frame)
    ->  Frames = [Frame]
    ;   Frames = []
    ).
frame_for_core([_|_], _Correction, []).

% The timer token must be anchored: leading the core, or after one lead
% token (schedule verbs set/start, a vocative address, or a light
% imperative). Prose timers ("my pasta timer went off after 5 minutes")
% never project a frame.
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
project_frame(_Head, Intent, Rest, Correction, Frame) :-
    frame_from_args(Intent, Rest, Correction, Frame).

%% ============================================================
%% Frame construction per intent family
%% ============================================================

% python(Skill) intents unwrap to their skill name.
frame_from_args(python(Skill), Rest, Correction, Frame) :-
    frame_from_args(Skill, Rest, Correction, Frame).

% No-arg intents.
frame_from_args(lock, [], _Correction,
    frame(intent(ns(device), name(lock)), [], complete)).
frame_from_args(unlock, [], _Correction,
    frame(intent(ns(device), name(unlock)), [], complete)).
frame_from_args(screenshot, [], _Correction,
    frame(intent(ns(device), name('screen.capture')), [], complete)).
frame_from_args(pause, [], _Correction,
    frame(intent(ns(media), name(pause)), [], complete)).
frame_from_args(resume, [], _Correction,
    frame(intent(ns(media), name(resume)), [], complete)).
frame_from_args(next, [], _Correction,
    frame(intent(ns(media), name(next)), [], complete)).
frame_from_args(skip, [], _Correction,
    frame(intent(ns(media), name(skip)), [], complete)).
frame_from_args(dictation_start, [], _Correction,
    frame(intent(ns(dictation), name(start)), [], complete)).
frame_from_args(greet, [], _Correction,
    frame(intent(ns(conversation), name(greet)), [], complete)).

% rest-arg intents with a single required slot.
frame_from_args(search, Rest, _Correction, Frame) :-
    ( member(TodoWord, Rest),
        kb_todo_word(TodoWord) ->
        omit_first(Rest, TodoWord, QueryTokens),
        bounded_atom(QueryTokens, QueryAtom),
        Frame = frame(intent(ns(skill), name(search_todos)),
            [slot(name(query), value(text(QueryAtom)), origin(utterance))],
            complete)
    ; rest_slot_frame(search, web, query, text, Rest, Frame)
    ).
frame_from_args(ask, Rest, _Correction, Frame) :-
    rest_slot_frame(ask, conversation, query, text, Rest, Frame).
frame_from_args(alarm, Rest, _Correction, Frame) :-
    rest_slot_frame(alarm, device, time, text, Rest, Frame).
frame_from_args(navigate, Rest, _Correction, Frame) :-
    rest_slot_frame(navigate, web, destination, text, Rest, Frame).
frame_from_args(schedule_todo, Rest, _Correction, Frame) :-
    rest_slot_frame(schedule_todo, skill, task, text, Rest, Frame).
frame_from_args(play, Rest, _Correction, Frame) :-
    rest_slot_frame(play, media, target, ref(media_alias), Rest, Frame).

% open: rest tokens are the target alias.
frame_from_args(open, Rest, _Correction, Frame) :-
    rest_slot_frame(open, app, target, ref(app_alias), Rest, Frame).

kb_todo_word(todo).
kb_todo_word(todos).
kb_todo_word(task).
kb_todo_word(tasks).

omit_first([], _Word, []).
omit_first([Word|Rest], Word, Rest) :- !.
omit_first([Other|Rest], Word, [Other|RestOmitted]) :-
    Other \= Word,
    omit_first(Rest, Word, RestOmitted).

% timer: bare (empty rest) -> typed missing-duration frame.
frame_from_args(timer, [], _Correction,
    frame(intent(ns(device), name('timer.set')), [], missing([duration]))).

% timer with args: duration + optional label.
frame_from_args(timer, Rest, _Correction, Frame) :-
    Rest = [_|_],
    timer_duration_tokens(Rest, Amount, Unit),
    !,
    ( Amount >= 0 ->
        normalize_unit(Unit, UnitNorm),
        unit_seconds(UnitNorm, Amount, Seconds),
        DurationSlot = slot(name(duration),
                            value(duration(Seconds)),
                            origin(utterance)),
        ( timer_label_slot(Rest, LabelSlot) ->
            ( LabelSlot = none ->
                Frame = frame(intent(ns(device), name('timer.set')),
                              [DurationSlot], complete)
            ; Frame = frame(intent(ns(device), name('timer.set')),
                            [DurationSlot, LabelSlot], complete)
            )
        ; Frame = frame(intent(ns(device), name('timer.set')),
                        [DurationSlot], complete)
        )
    ; Frame = frame(intent(ns(device), name('timer.set')), [],
                    invalid(value(duration), negative))
    ).

% text/send: contact ref + message text.
frame_from_args(text, Rest, _Correction, Frame) :-
    send_slots(Rest, Slots, Missing),
    ( Missing = [] ->
        Frame = frame(intent(ns(message), name(send)), Slots, complete)
    ; Frame = frame(intent(ns(message), name(send)), Slots, missing(Missing))
    ).

% Generic rest-skill projection. python_skill_intent/3 is dynamic and
% multifile: workspace sources (including the Android Prolog workspace)
% may register brand-new skill verbs without changing this module. A
% rest-skill word with no dedicated projection projects a typed
% {skill, Skill} frame whose single text slot is named query. Bare
% invocations stay open with missing([query]) so the runtime can ask.
frame_from_args(Skill, Rest, _Correction, Frame) :-
    kb_intents:python_skill_intent(_Word, Skill, rest),
    ( Rest = [] ->
        Frame = frame(intent(ns(skill), name(Skill)), [], missing([query]))
    ; bounded_atom(Rest, ValueAtom),
      Frame = frame(intent(ns(skill), name(Skill)),
                    [slot(name(query), value(text(ValueAtom)), origin(utterance))],
                    complete)
    ).

%% ============================================================
%% Timer duration/label helpers
%% ============================================================

timer_duration_tokens([AmountToken, UnitToken|_], Amount, Unit) :-
    number_token(AmountToken, Amount),
    normalize_unit(UnitToken, Unit).

timer_label_slot(Rest, none) :-
    timer_duration_tokens(Rest, _, _),
    \+ label_rest(Rest, [_|_]).
timer_label_slot(Rest, slot(name(label), value(text(Atom)), origin(utterance))) :-
    label_rest(Rest, LabelTokens),
    LabelTokens = [_|_],
    bounded_atom(LabelTokens, Atom).

label_rest(Rest, LabelTokens) :-
    append(_, [called|LabelTokens], Rest),
    LabelTokens = [_|_],
    !.
label_rest(Rest, LabelTokens) :-
    append(_, [named|LabelTokens], Rest),
    LabelTokens = [_|_],
    !.
label_rest([_Amount, _Unit|LabelTokens0], LabelTokens) :-
    drop_label_markers(LabelTokens0, LabelTokens).

drop_label_markers([for|T], T) :- !.
drop_label_markers(T, T).

%% ============================================================
%% Send (text) slots
%% ============================================================

send_slots([], [], [contact, message]).
send_slots([ContactToken|Rest], Slots, Missing) :-
    ( Rest = [] ->
        Slots = [slot(name(contact),
                      value(ref(kind(contact), id(ContactToken))),
                      origin(utterance))],
        Missing = [message]
    ; bounded_atom(Rest, MessageAtom),
      Slots = [slot(name(contact),
                    value(ref(kind(contact), id(ContactToken))),
                    origin(utterance)),
               slot(name(message),
                    value(text(MessageAtom)),
                    origin(utterance))],
      Missing = []
    ).

%% ============================================================
%% Single rest-arg slot family
%% ============================================================

bounded_atom(Tokens, Atom) :-
    atomic_list_concat(Tokens, ' ', Atom),
    atom_length(Atom, Length),
    Length =< 512.

ascii_downcase_atom(Atom, Lower) :-
    atom_codes(Atom, Codes),
    ascii_downcase_codes(Codes, LowerCodes),
    atom_codes(Lower, LowerCodes).

ascii_downcase_codes([], []).
ascii_downcase_codes([Code|Codes], [LowerCode|LowerCodes]) :-
    ( Code >= 65, Code =< 90 -> LowerCode is Code + 32 ; LowerCode = Code ),
    ascii_downcase_codes(Codes, LowerCodes).

rest_slot_frame(IntentName, NS, SlotName, text, Rest, Frame) :-
    ( Rest = [] ->
        Frame = frame(intent(ns(NS), name(IntentName)), [], missing([SlotName]))
    ; bounded_atom(Rest, ValueAtom),
      Frame = frame(intent(ns(NS), name(IntentName)),
          [slot(name(SlotName), value(text(ValueAtom)), origin(utterance))],
          complete)
    ).
rest_slot_frame(IntentName, NS, SlotName, ref(Kind), Rest, Frame) :-
    ( Rest = [] ->
        Frame = frame(intent(ns(NS), name(IntentName)), [], missing([SlotName]))
    ; bounded_atom(Rest, IdAtom),
      Frame = frame(intent(ns(NS), name(IntentName)),
          [slot(name(SlotName), value(ref(kind(Kind), id(IdAtom))), origin(utterance))],
          complete)
    ).

%% ============================================================
%% Follow-up resolution (context mode)
%% ============================================================

resolve_follow_up(RawTokens, _Frame0, [Frame]) :-
    cancellation_tokens(RawTokens, _),
    !,
    cancel_frame(Frame).
resolve_follow_up(RawTokens, Frame0, [Frame]) :-
    correction_tokens(RawTokens, Tail0),
    !,
    strip_fillers(Tail0, Core),
    follow_up_value(Frame0, Core, correction, Frame).
resolve_follow_up(RawTokens, Frame0, [Frame]) :-
    strip_fillers(RawTokens, Core),
    follow_up_value(Frame0, Core, follow_up, Frame).

follow_up_value(frame(Intent0, Slots0, ambiguous(Alternatives)), Core,
        _DefaultOrigin, Frame) :-
    Alternatives = [_|_],
    !,
    atomic_list_concat(Core, ' ', AnswerAtom),
    ascii_downcase_atom(AnswerAtom, Answer),
    ( member(Alt, Alternatives),
      ascii_downcase_atom(Alt, Answer),
      Intent0 = intent(ns(_NS), name(IntentName)),
      first_unfilled_required(IntentName, Slots0, SlotName),
      slot_value_type(SlotName, SlotType),
      parse_slot_value(SlotType, Core, ok(Value)),
      merge_slot_values(Slots0, SlotName, Value, follow_up, Slots),
      missing_required(IntentName, Slots, Missing),
      ( Missing = [] -> Status = complete ; Status = missing(Missing) ),
      Frame = frame(Intent0, Slots, Status)
    ; Frame = frame(Intent0, Slots0, ambiguous(Alternatives))
    ),
    !.
follow_up_value(frame(Intent0, Slots0, ambiguous(Alternatives)), _Core,
        _DefaultOrigin, frame(Intent0, Slots0, ambiguous(Alternatives))) :-
    Alternatives = [_|_],
    !.
follow_up_value(frame(Intent0, Slots0, _Status0), Core, DefaultOrigin, Frame) :-
    Intent0 = intent(ns(_NS), name(IntentName)),
    first_unfilled_required(IntentName, Slots0, SlotName),
    !,
    slot_value_type(SlotName, SlotType),
    ( parse_slot_value(SlotType, Core, ok(Value)) ->
        ( slot_member(Slots0, SlotName) ->
            Origin = correction
        ; DefaultOrigin == correction ->
            Origin = correction
        ; Origin = follow_up
        ),
        merge_slot_values(Slots0, SlotName, Value, Origin, Slots),
        missing_required(IntentName, Slots, Missing),
        ( Missing = [] -> Status = complete ; Status = missing(Missing) ),
        Frame = frame(Intent0, Slots, Status)
    ; slot_value_type(SlotName, SlotType),
      parse_slot_value(SlotType, Core, bad(Reason)),
      Frame = frame(Intent0, Slots0, invalid(value(SlotName), Reason))
    ).
follow_up_value(frame(Intent0, Slots0, complete), Core, correction, Frame) :-
    Intent0 = intent(ns(_NS), name(IntentName)),
    frame_slot_spec(IntentName, SlotName, SlotType, _),
    slot_member(Slots0, SlotName),
    parse_slot_value(SlotType, Core, ok(Value)),
    replace_slot(Slots0, SlotName, Value, correction, Slots),
    \+ (   frame_slot_spec(IntentName, Required, _, required),
           \+ slot_member(Slots, Required)
       ),
    Frame = frame(Intent0, Slots, complete),
    !.
follow_up_value(Frame0, _Core, _DefaultOrigin, Frame0).

first_unfilled_required(IntentName, Slots, SlotName) :-
    frame_slot_spec(IntentName, SlotName, _, required),
    \+ slot_member(Slots, SlotName),
    !.

frame_slot_spec('timer.set', duration, duration, required).
frame_slot_spec('timer.set', label, text, optional).
frame_slot_spec(open, target, ref(app_alias), required).
frame_slot_spec(send, contact, ref(contact), required).
frame_slot_spec(send, message, text, required).
frame_slot_spec(search, query, text, required).
frame_slot_spec(schedule_todo, task, text, required).
frame_slot_spec(alarm, time, text, required).
frame_slot_spec(navigate, destination, text, required).
frame_slot_spec(play, target, ref(media_alias), required).
frame_slot_spec(ask, query, text, required).

% Workspace skills (declared_python_skill_intent facts, projected by the
% generic skill clause below) resolve like other rest-arg intents: their
% single required text slot is named query. Skills with a dedicated
% projection keep their own slot shape.
frame_slot_spec(Skill, query, text, required) :-
    kb_intents:python_skill_intent(_Word, Skill, rest),
    \+ dedicated_slot_skill(Skill).

dedicated_slot_skill(schedule_todo).

slot_value_type(duration, duration).
slot_value_type(label, text).
slot_value_type(target, ref(app_alias)).
slot_value_type(contact, ref(contact)).
slot_value_type(message, text).
slot_value_type(query, text).
slot_value_type(task, text).
slot_value_type(time, text).
slot_value_type(destination, text).

parse_slot_value(duration, Tokens, Result) :-
    ( timer_duration_tokens(Tokens, Amount, Unit) ->
        ( Amount >= 0 ->
            normalize_unit(Unit, UnitNorm),
            unit_seconds(UnitNorm, Amount, Seconds),
            Result = ok(duration(Seconds))
        ; Result = bad(negative)
        )
    ; Result = bad(unparseable)
    ).
parse_slot_value(text, Tokens, Result) :-
    ( Tokens = [] ->
        Result = bad(empty)
    ; atomic_list_concat(Tokens, ' ', Atom),
      atom_length(Atom, Length),
      Length =< 512,
      Result = ok(text(Atom))
    ).
parse_slot_value(ref(Kind), Tokens, Result) :-
    ( Tokens = [] ->
        Result = bad(empty)
    ; length(Tokens, N), N =< 2,
      atomic_list_concat(Tokens, ' ', IdAtom),
      Result = ok(ref(kind(Kind), id(IdAtom)))
    ).

merge_slot_values(Slots0, SlotName, Value, Origin, Slots) :-
    ( slot_member(Slots0, SlotName) ->
        replace_slot(Slots0, SlotName, Value, Origin, Slots)
    ; append(Slots0, [slot(name(SlotName), value(Value), origin(Origin))], Slots)
    ).

slot_member([slot(name(SlotName), _, _)|_], SlotName).
slot_member([slot(name(Other), _, _)|Rest], SlotName) :-
    Other \= SlotName,
    slot_member(Rest, SlotName).

replace_slot([_|Rest], SlotName, Value, Origin,
        [slot(name(SlotName), value(Value), origin(Origin))|Rest]).

missing_required(IntentName, Slots, Missing) :-
    findall(Name,
        ( frame_slot_spec(IntentName, Name, _, required),
          \+ slot_member(Slots, Name)
        ),
        Missing).

%% ============================================================
%% Flat projection for marshalling (pyswip stringifies nested compounds;
%% only atoms, integers and lists of atoms survive the boundary reliably)
%% ============================================================

frame_head_row(Frames, Idx, NS, Name, StatusKind, Missing, Alternatives, InvalidSlot, InvalidReason) :-
    nth0(Idx, Frames, frame(intent(ns(NS), name(Name)), _Slots, Status)),
    status_fields(Status, StatusKind, Missing, Alternatives, InvalidSlot, InvalidReason).

status_fields(complete, complete, [], [], none, none).
status_fields(missing(M), missing, M, [], none, none).
status_fields(ambiguous(A), ambiguous, [], A, none, none).
status_fields(invalid(value(S), R), invalid, [], [], S, R).
status_fields(cancelled, cancelled, [], [], none, none).
status_fields(superseded(_), superseded, [], [], none, none).

frame_slot_row(Frames, Idx, SlotIdx, SlotName, Origin, ValueKind, A1, A2) :-
    nth0(Idx, Frames, frame(_Intent, Slots, _Status)),
    nth0(SlotIdx, Slots, slot(name(SlotName), value(Value), origin(Origin))),
    ( Value = text(A1) -> ValueKind = text, A2 = none
    ; Value = duration(A1) -> ValueKind = duration, A2 = none
    ; Value = number(A1) -> ValueKind = number, A2 = none
    ; Value = boolean(A1) -> ValueKind = boolean, A2 = none
    ; Value = ref(kind(A1), id(A2)) -> ValueKind = ref
    ; Value = datetime(Y, Mo, D, H, Mi, S) ->
        ValueKind = datetime, A1 = [Y, Mo, D, H, Mi, S], A2 = none
    ).

%% ============================================================
%% Shared token/number/unit helpers (portable subset; legacy copies in
%% intent_resolver stay until the legacy path retires in #157/#160)
%% ============================================================

number_token(Number, Number) :-
    number(Number), !.
number_token(Token, Number) :-
    atom(Token),
    catch(atom_number(Token, Number), _, fail).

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

unit_seconds(seconds, Amount, Amount).
unit_seconds(minutes, Amount, Seconds) :-
    Seconds is Amount * 60.
unit_seconds(hours, Amount, Seconds) :-
    Seconds is Amount * 3600.
