:- module(goal_store, [
    load_goal_store/0,
    goal_store_path/1,
    set_conversation_goal/2,
    clear_conversation_goal/1,
    active_goal/2
]).

:- use_module(library(filesex)).

:- dynamic conversation_goal/2.
:- dynamic goal_store_loaded/0.

%% goal_store_path(-Path) is det.
%
%  Resolves the durable goal file beside the user config:
%  ${XDG_CONFIG_HOME:-~/.config}/zarathushtra/goals.pl. The file holds one
%  conversation_goal/2 term per active conversation so goals survive
%  restarts of both the daemon and the desktop runtime.
goal_store_path(Path) :-
    ( getenv('XDG_CONFIG_HOME', Xdg), Xdg \= ''
    -> directory_file_path(Xdg, 'zarathushtra', Dir)
    ; expand_file_name('~/.config/zarathushtra', [Dir])
    ),
    directory_file_path(Dir, 'goals.pl', Path).

ensure_goal_store_dir :-
    goal_store_path(Path),
    file_directory_name(Path, Dir),
    ( exists_directory(Dir)
    -> true
    ; make_directory_path(Dir)
    ).

%% load_goal_store is det.
%
%  Reads the durable goal file once per process. A missing file is a fresh
%  store, not an error.
load_goal_store :-
    goal_store_loaded,
    !.
load_goal_store :-
    ensure_goal_store_dir,
    goal_store_path(Path),
    ( exists_file(Path)
    -> read_goal_terms(Path)
    ; true
    ),
    asserta(goal_store_loaded).

read_goal_terms(Path) :-
    setup_call_cleanup(
        open(Path, read, Stream),
        read_goal_stream(Stream),
        close(Stream)
    ).

read_goal_stream(Stream) :-
    read_term(Stream, Term, [syntax_errors(error)]),
    ( Term == end_of_file
    -> true
    ; valid_goal_term(Term)
    -> assertz(Term),
       read_goal_stream(Stream)
    ; read_goal_stream(Stream)
    ).

valid_goal_term(conversation_goal(Id, Text)) :-
    atom(Id),
    atom(Text),
    atom_length(Id, IdLength),
    IdLength > 0,
    IdLength =< 128,
    atom_length(Text, TextLength),
    TextLength > 0,
    TextLength =< 2000.

%% set_conversation_goal(+ConversationId, +GoalText) is semidet.
%
%  Pins the active goal for one conversation and persists the store. The
%  write-through is atomic: when the durable persist fails, the just-
%  asserted fact is retracted again AND the prior goal (if any) is
%  reinstated, so memory and file never diverge and the goal is simply
%  not set.
set_conversation_goal(ConversationId, GoalText) :-
    load_goal_store,
    text_to_bounded(ConversationId, 128, Id),
    text_to_bounded(GoalText, 2000, Text),
    % Capture unconditionally: reinstating an identical fact is harmless,
    % and a \== guard would break the same-value overwrite (prior fact
    % lost from memory while the untouched file still holds it).
    (   conversation_goal(Id, Prior)
    ->  PriorTerm = conversation_goal(Id, Prior)
    ;   PriorTerm = none
    ),
    ( retractall(conversation_goal(Id, _)) -> true ; true ),
    assertz(conversation_goal(Id, Text)),
    (   catch(persist_goal_store, _, fail)
    ->  true
    ;   retractall(conversation_goal(Id, _)),
        (   PriorTerm == none
        ->  true
        ;   assertz(PriorTerm)
        ),
        fail
    ).

%% clear_conversation_goal(+ConversationId) is semidet.
%
%  Resets the active goal for one conversation and persists the store.
clear_conversation_goal(ConversationId) :-
    load_goal_store,
    text_to_bounded(ConversationId, 128, Id),
    ( retractall(conversation_goal(Id, _)) -> true ; true ),
    persist_goal_store.

%% active_goal(+ConversationId, -GoalText) is semidet.
%
%  The active goal for one conversation, if any.
active_goal(ConversationId, GoalText) :-
    load_goal_store,
    text_to_bounded(ConversationId, 128, Id),
    conversation_goal(Id, GoalText),
    GoalText \= ''.

text_to_bounded(Text, Limit, Bounded) :-
    ( atom(Text)
    -> Bounded = Text
    ; text_to_string(Text, String),
      atom_string(Bounded, String)
    ),
    atom_length(Bounded, Length),
    Length > 0,
    Length =< Limit.

%% persist_goal_store is det.
%
%  Rewrites the durable goal file from the current facts through a
%  temp-file + rename so a crash mid-write can never truncate the store.
%  Any write or rename failure removes the partial .tmp before the error
%  propagates, leaving the previous store file intact and loadable.
%  The file only ever holds bounded goal terms, so a full rewrite stays
%  small and set/clear stay crash-consistent for one-user runtime state.
persist_goal_store :-
    ensure_goal_store_dir,
    goal_store_path(Path),
    atom_concat(Path, '.tmp', TmpPath),
    catch(
        (   write_goal_store_tmp(TmpPath),
            rename_file(TmpPath, Path)
        ),
        Error,
        (   catch(delete_file(TmpPath), _, true),
            throw(Error)
        )
    ).

write_goal_store_tmp(TmpPath) :-
    setup_call_cleanup(
        open(TmpPath, write, Stream),
        forall(conversation_goal(Id, Text),
               ( format(Stream, 'conversation_goal(~q, ~q).~n', [Id, Text]) )),
        close(Stream)
    ).
