:- begin_tests(slash_commands).

:- use_module('../modules/slash_commands').
:- use_module('../modules/goal_store').
:- use_module('../modules/config_loader').
:- use_module('../kb/config').

write_config(Path, Text) :-
    setup_call_cleanup(open(Path, write, Stream), write(Stream, Text), close(Stream)).

setup_commands :-
    config_loader:user_config_path(Path),
    atomics_to_string([
        'slash_command(review, "Review recent work",',
        '              insert("Please review the changes in %s and report findings.", manual)).',
        'slash_command(standup, "Compose standup notes",',
        '              insert("- done:\\n- next:\\n", auto)).',
        'slash_command(reload, "Reload the runtime config",',
        '              invoke("config_loader:reload_user_config")).',
        'slash_command(todo, "Queue a todo item",',
        '              invoke("todo_sink:queue(%s)")).'
    ], '\n', Config),
    write_config(Path, Config),
    config_loader:reload_user_config.

restore_config :-
    config_loader:user_config_path(Path),
    ( exists_file(Path) -> delete_file(Path) ; true ),
    config_loader:reload_user_config.

test(builtin_goal_registers_through_the_same_registry, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:slash_command(goal, Description, builtin(goal))),
    atom_length(Description, Length),
    Length > 0.

test(user_command_wins_over_builtin, [setup(setup_commands), cleanup(restore_config)]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'slash_command(goal, "Custom goal wrapper", insert("Now pursue: %s")).'),
    config_loader:reload_user_config,
    once(slash_commands:slash_command(goal, "Custom goal wrapper", insert("Now pursue: %s"))),
    \+ slash_commands:slash_command(goal, "Set or clear the active goal for this conversation", _).

test(insert_expansion_substitutes_arguments, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/review diff~3', insert, Expanded, manual)),
    text_to_string(Expanded, ExpandedString),
    sub_string(ExpandedString, _, _, _, "diff~3"),
    \+ sub_string(ExpandedString, _, _, _, "%s").

test(insert_extra_arguments_are_appended, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/review diff~3 focus tests', insert, Expanded, manual)),
    text_to_string(Expanded, ExpandedString),
    sub_string(ExpandedString, _, _, _, "diff~3"),
    sub_string(ExpandedString, _, _, _, "focus tests").

test(insert_auto_flag_survives, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/standup', insert, _Expanded, auto)).

test(insert_missing_arguments_is_a_typed_error, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/review', error, missing_arguments, '')).

test(invoke_returns_exact_goal, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/reload', invoke, Goal, '')),
    text_to_string(Goal, GoalString),
    GoalString == "config_loader:reload_user_config".

test(invoke_arguments_become_one_quoted_string, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/todo write the regression test', invoke, Goal, '')),
    text_to_string(Goal, GoalString),
    GoalString == "todo_sink:queue(\"write the regression test\")".

test(invoke_quote_escaping_stays_one_term, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/todo say "hi" now', invoke, Goal, '')),
    text_to_string(Goal, GoalString),
    read_term_from_atom(GoalString, todo_sink:queue(Text), []),
    Text == "say \"hi\" now".

test(invoke_without_arguments_is_a_typed_error, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/todo', error, missing_arguments, '')).

test(unknown_command_lists_alternatives, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/frobnicate', unknown, frobnicate, Suggestions)),
    text_to_string(Suggestions, SuggestionsString),
    sub_string(SuggestionsString, _, _, _, "review"),
    sub_string(SuggestionsString, _, _, _, "goal").

test(builtin_goal_without_text_is_a_typed_error, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/goal', error, missing_goal_text, '')).

test(builtin_goal_carries_its_argument_text, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('/goal write the report', builtin, goal, Rest)),
    text_to_string(Rest, RestString),
    RestString == "write the report".

test(non_slash_input_is_not_a_command, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:resolve_slash_decision('hello world', error, not_a_command, '')).

test(summary_kind_and_takes_args, [setup(setup_commands), cleanup(restore_config)]) :-
    once(slash_commands:slash_command_summary(review, _, insert, true)),
    once(slash_commands:slash_command_summary(standup, _, insert, false)),
    once(slash_commands:slash_command_summary(reload, _, invoke, false)),
    once(slash_commands:slash_command_summary(goal, _, builtin, true)).

test(config_loader_rejects_invalid_action,
     [cleanup(restore_config),
      error(domain_error(zarathushtra_user_config_fact, _), _)]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'slash_command(bad, "Bad", insert(42)).'),
    config_loader:reload_user_config.

test(config_loader_rejects_unbounded_name,
     [cleanup(restore_config),
      error(domain_error(zarathushtra_user_config_fact, _), _)]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'slash_command(name_way_too_long_for_a_command_key, "Bad", insert("x")).'),
    config_loader:reload_user_config.

% -- goal store ----------------------------------------------------------

test(goal_set_read_clear_roundtrip) :-
    goal_store:set_conversation_goal('conv-rt', 'ship the batch'),
    once(goal_store:active_goal('conv-rt', Text)),
    Text == 'ship the batch',
    goal_store:clear_conversation_goal('conv-rt'),
    \+ goal_store:active_goal('conv-rt', _).

test(goal_is_scoped_per_conversation) :-
    goal_store:set_conversation_goal('conv-a', 'goal a'),
    goal_store:set_conversation_goal('conv-b', 'goal b'),
    once(goal_store:active_goal('conv-a', A)),
    A == 'goal a',
    once(goal_store:active_goal('conv-b', B)),
    B == 'goal b',
    goal_store:clear_conversation_goal('conv-a'),
    goal_store:clear_conversation_goal('conv-b').

test(set_replaces_previous_goal) :-
    goal_store:set_conversation_goal('conv-re', 'first'),
    goal_store:set_conversation_goal('conv-re', 'second'),
    forall(goal_store:conversation_goal('conv-re', Text), Text == 'second'),
    goal_store:clear_conversation_goal('conv-re').

test(bounded_goal_text_is_rejected) :-
    length(LongChars, 3000),
    maplist(=(a), LongChars),
    atom_chars(LongGoal, LongChars),
    \+ goal_store:set_conversation_goal('conv-big', LongGoal).

test(persist_leaves_no_tmp_file_behind) :-
    goal_store:set_conversation_goal('conv-tmp', 'temp goal'),
    goal_store_path(Path),
    atom_concat(Path, '.tmp', TmpPath),
    \+ exists_file(TmpPath),
    exists_file(Path),
    goal_store:clear_conversation_goal('conv-tmp').

test(persist_failure_cleans_tmp_and_keeps_old_store) :-
    goal_store:set_conversation_goal('conv-keep', 'kept goal'),
    goal_store_path(Path),
    atom_concat(Path, '.tmp', TmpPath),
    % Force the rename to fail deterministically: occupy the store target
    % with a directory so rename_file/2 throws after the tmp was written.
    delete_file(Path),
    make_directory(Path),
    \+ goal_store:set_conversation_goal('conv-new', 'new goal'),
    \+ exists_file(TmpPath),
    % The pre-existing truth is untouched: nothing from the failed set is
    % visible and the previous goal still answers.
    \+ goal_store:active_goal('conv-new', _),
    once(goal_store:active_goal('conv-keep', Text)),
    Text == 'kept goal',
    % Restore a writable store for the rest of the suite.
    delete_directory(Path),
    goal_store:set_conversation_goal('conv-keep', 'kept goal'),
    goal_store:clear_conversation_goal('conv-keep').

test(persist_failure_set_over_existing_restores_prior) :-
    goal_store:set_conversation_goal('conv-over', 'goal a'),
    goal_store_path(Path),
    atom_concat(Path, '.tmp', TmpPath),
    % Force the write to fail deterministically while the durable file
    % stays untouched: occupy the tmp path with a directory so open/3
    % throws before anything is renamed.
    make_directory(TmpPath),
    \+ goal_store:set_conversation_goal('conv-over', 'goal b'),
    % The production cleanup may already have removed the tmp path; tolerate
    % either state, then require it gone.
    catch(delete_directory(TmpPath), _, true),
    \+ exists_file(TmpPath),
    % Memory must still answer the OLD goal: the failed set reinstates the
    % prior fact instead of leaving memory and file diverged.
    \+ goal_store:active_goal('conv-over', 'goal b'),
    once(goal_store:active_goal('conv-over', Prior)),
    Prior == 'goal a',
    % The durable file was never touched: exactly goal A, no B.
    file_holds_exactly(Path, 'conv-over', 'goal a'),
    goal_store:clear_conversation_goal('conv-over').

file_holds_exactly(Path, Id, Text) :-
    setup_call_cleanup(
        open(Path, read, Stream),
        ( read_term(Stream, Term, []),
          Term == conversation_goal(Id, Text),
          read_term(Stream, end_of_file, [])
        ),
        close(Stream)
    ).

test(persist_failure_same_value_overwrite_restores_goal) :-
    goal_store:set_conversation_goal('conv-same', 'goal a'),
    goal_store_path(Path),
    atom_concat(Path, '.tmp', TmpPath),
    % Force the write to fail deterministically while the durable file
    % stays untouched: occupy the tmp path with a directory so open/3
    % throws inside the persist.
    make_directory(TmpPath),
    % The overwrite of an identical goal must still fail when the persist
    % fails (proving the failure branch actually ran).
    \+ goal_store:set_conversation_goal('conv-same', 'goal a'),
    % Production cleanup may already have removed the tmp path; tolerate
    % either state, then require it gone.
    catch(delete_directory(TmpPath), _, true),
    \+ exists_file(TmpPath),
    % The SAME-VALUE overwrite leaves the goal pinned: memory answers the
    % goal and the durable file holds exactly it.
    once(goal_store:active_goal('conv-same', Text)),
    Text == 'goal a',
    file_holds_exactly(Path, 'conv-same', 'goal a'),
    goal_store:clear_conversation_goal('conv-same').

:- end_tests(slash_commands).
