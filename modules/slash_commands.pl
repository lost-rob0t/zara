:- module(slash_commands, [
    slash_command/3,
    slash_command_summary/4,
    resolve_slash_decision/4
]).

% NOTE: this module deliberately does NOT use_module kb/config and never
% statically references kb_config:slash_command/3 — the user-fact goal is
% built as a runtime term below. A compiled reference would register an
% undefined-procedure reference whose first call makes the autoloader import
% this module's own view predicate into kb_config, producing an infinite
% self-dispatch loop.

%% slash_command(Name, Description, Action)
%
%  The canonical user-facing command registry (#648). Commands are declared
%  in the user's Prolog config as
%
%      slash_command(review, "Review recent work",
%                    insert("Please review the changes in %s.", manual)).
%      slash_command(reload, "Reload config", invoke("config_loader:reload_user_config")).
%
%  Action is one of:
%      insert(Template)         - argument-substituted text composed into
%                                 the composer (manual send by default)
%      insert(Template, Send)   - same, with Send = manual | auto
%      invoke(GoalTemplate)     - a Prolog goal executed through the
%                                 runtime's authenticated Prolog seam; the
%                                 registry itself adds no bypass, goals are
%                                 classified by command_loop's effect gate
%      builtin(Name)            - a harness-registered built-in command
%
%  Built-ins register through this SAME predicate (one canonical pipeline);
%  a user fact with the same name takes precedence.

builtin_slash_command(goal, "Set or clear the active goal for this conversation", builtin(goal)).

slash_command(Name, Description, Action) :-
    user_slash_command_fact(Name, Description, Action).
slash_command(Name, Description, Action) :-
    builtin_slash_command(Name, Description, Action),
    \+ user_slash_command_fact(Name, _, _).

user_slash_command_fact(Name, Description, Action) :-
    current_predicate(kb_config:slash_command/3),
    \+ predicate_property(kb_config:slash_command(_, _, _),
                          imported_from(slash_commands)),
    Goal = kb_config:slash_command(Name, Description, Action),
    catch(call(Goal), error(existence_error(_, _), _), fail).

%% slash_command_summary(Name, Description, Kind, TakesArgs) is nondet.
%
%  Flat, JSON-safe projection of the registry for command menus (#652).
slash_command_summary(Name, Description, Kind, TakesArgs) :-
    slash_command(Name, Description, Action),
    action_kind(Action, Kind),
    action_template(Action, Template),
    slot_count(Template, Slots),
    (   Action = builtin(_)
    ->  TakesArgs = true
    ;   Slots > 0
    ->  TakesArgs = true
    ;   TakesArgs = false
    ).

action_kind(insert(_), insert).
action_kind(insert(_, _), insert).
action_kind(invoke(_), invoke).
action_kind(builtin(_), builtin).

action_template(insert(Template), Template).
action_template(insert(Template, _), Template).
action_template(invoke(Template), Template).
action_template(builtin(_), '').

%% resolve_slash_decision(+Text, -Kind, -A, -B) is semidet.
%
%  The single resolution entry point every surface reads. Kind selects the
%  payload shape (all values are atoms/strings so the decision survives the
%  ZARA/1 Prolog-query seam unchanged):
%      insert  - A = expanded text,        B = manual | auto
%      invoke  - A = goal text,            B = ''
%      builtin - A = builtin name,         B = argument text
%      unknown - A = command name,         B = comma-joined known names
%      error   - A = reason atom,          B = ''

resolve_slash_decision(Text, insert, Expanded, Send) :-
    parse_slash_input(Text, Name, Rest),
    slash_command(Name, _, Action),
    (   Action = insert(Template)
    ->  SendAtom = manual
    ;   Action = insert(Template, SendAtom)
    ),
    expand_args(Rest, Args),
    substitute_slots(Template, Args, Expanded),
    atom_string(Send, SendAtom).

resolve_slash_decision(Text, invoke, Goal, '') :-
    parse_slash_input(Text, Name, Rest),
    slash_command(Name, _, invoke(Template)),
    (   sub_string(Template, _, _, _, '%s')
    ->  expand_args(Rest, Args),
        Args \= [],
        atomic_list_concat(Args, ' ', JoinedAtom),
        atom_string(Joined, JoinedAtom),
        quote_string(Joined, Quoted),
        substitute_slots(Template, [Quoted], Goal)
    ;   Goal = Template
    ).

resolve_slash_decision(Text, builtin, Builtin, Rest) :-
    parse_slash_input(Text, Builtin, Rest),
    Rest \= '',
    slash_command(Builtin, _, builtin(Builtin)).

resolve_slash_decision(Text, error, missing_arguments, '') :-
    parse_slash_input(Text, Name, Rest),
    slash_command(Name, _, Action),
    action_template(Action, Template),
    slot_count(Template, Needed),
    Needed > 0,
    provided_args(Rest, Given),
    Given < Needed.

resolve_slash_decision(Text, error, missing_goal_text, '') :-
    parse_slash_input(Text, goal, Rest),
    Rest == '',
    slash_command(goal, _, builtin(goal)).

resolve_slash_decision(Text, unknown, Name, Suggestions) :-
    parse_slash_input(Text, Name, _Rest),
    \+ slash_command(Name, _, _),
    findall(Other, slash_command(Other, _, _), Names),
    atomic_list_concat(Names, ', ', Suggestions).

resolve_slash_decision(Text, error, not_a_command, '') :-
    slash_input_text(Text, String),
    \+ sub_atom(String, 0, 1, _, '/').

% ----------------------------------------------------------------------
% Parsing and substitution

slash_input_text(Text, String) :-
    atom_string(Text, String).

parse_slash_input(Text, Name, Rest) :-
    slash_input_text(Text, String),
    string(String),
    sub_atom(String, 0, 1, _, '/'),
    sub_atom(String, 1, _, 0, Body),
    split_string(Body, ' ', ' \t', Parts),
    Parts = [NameString | RestParts],
    NameString \= '',
    atom_string(Name, NameString),
    (   RestParts == []
    ->  Rest = ''
    ;   atomic_list_concat(RestParts, ' ', RestAtom),
        atom_string(Rest, RestAtom)
    ).

expand_args('', []).
expand_args(Rest, Args) :-
    Rest \= '',
    split_string(Rest, ' ', ' \t', Args).

provided_args(Rest, 0) :-
    expand_args(Rest, []).
provided_args(Rest, Count) :-
    expand_args(Rest, Args),
    length(Args, Count).

%% substitute_slots(+Template, +Args, -Result) is semidet.
%
%  Fill each %s slot with the next argument, in order. Leftover arguments
%  are appended space-joined so /review diff~3 extra keeps the extra words.
%  An unfilled slot fails the expansion (a typed error is reported then).

substitute_slots(Template, Args, Result) :-
    sub_string(Template, Before, 2, _, '%s'),
    !,
    Args = [First | Remaining],
    string_length(Template, Length),
    TailStart is Before + 2,
    TailLen is Length - TailStart,
    sub_string(Template, 0, Before, _, Head),
    sub_string(Template, TailStart, TailLen, _, Tail),
    substitute_slots(Tail, Remaining, TailResult),
    string_concat(Head, First, HeadFirst),
    string_concat(HeadFirst, TailResult, Result).
substitute_slots(Template, [], Template).
substitute_slots(Template, Args, Result) :-
    Args \= [],
    atomic_list_concat([Template | Args], ' ', ResultAtom),
    atom_string(Result, ResultAtom).

%% quote_string(+Text, -Quoted) is det.
%
%  One quoted Prolog string literal with backslashes and double quotes
%  escaped, so a substituted goal stays a single valid term no matter
%  what words the user typed.
quote_string(Text, Quoted) :-
    atom_string(TextAtom, Text),
    atom_chars(TextAtom, Chars),
    escape_string_chars(Chars, Escaped),
    atom_chars(EscapedAtom, Escaped),
    format(atom(Quoted), '"~a"', [EscapedAtom]).

escape_string_chars([], []).
escape_string_chars(['\\' | Rest], ['\\', '\\' | Escaped]) :-
    !,
    escape_string_chars(Rest, Escaped).
escape_string_chars(['"' | Rest], ['\\', '"' | Escaped]) :-
    !,
    escape_string_chars(Rest, Escaped).
escape_string_chars([Char | Rest], [Char | Escaped]) :-
    escape_string_chars(Rest, Escaped).

%% slot_count(+Template, -Count) is det.
slot_count(Template, Count) :-
    slot_count_(Template, 0, Count).

slot_count_(String, Acc, Count) :-
    sub_string(String, Before, 2, After, '%s'),
    !,
    Acc1 is Acc + 1,
    RestStart is Before + 2,
    sub_string(String, RestStart, After, _, Rest),
    slot_count_(Rest, Acc1, Count).
slot_count_(_, Count, Count).
