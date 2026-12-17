% Main entry point with config loading
% ====================================

:- use_module('modules/command_loop').
:- use_module('modules/commands').
:- use_module('modules/todo_schedule').
:- use_module('modules/todo_expert').
:- use_module('modules/project_kb').
:- use_module('modules/health_reasoning').
:- use_module('kb/config').          % shared semantic configuration
:- use_module('kb/models').          % multi-provider model catalog
:- use_module('kb/device_providers'). % Linux device provider configuration (desktop only)
:- use_module('kb/android_control').  % typed Android ADB plans + vision policy
:- use_module('kb/intents').
:- use_module('modules/skill_registry').
:- use_module('modules/skill_rlm_bridge').
:- use_module('modules/file_skill_resolver').
:- use_module('modules/config_loader').
:- use_module('modules/slash_commands').
:- use_module('modules/goal_store').
:- use_module('modules/provider_registry'). % generic provider registry resolution (issue #621)
:- use_module('modules/hooks_loader').
:- use_module('modules/desktop_ade').
:- discontiguous handle_input/1.

:- initialization(config_loader:load_user_config).
:- initialization(hooks_loader:load_user_hooks).
:- initialization(goal_store:load_goal_store).

main :-
    writeln('Thus spoke Zarathustra...'),
    show_config_status,
    repl.

% Show user if custom config is loaded
show_config_status :-
    config_loader:user_config_path(Path),
    ( exists_file(Path)
    -> format('✓ User config loaded: ~w~n~n', [Path])
    ; format('⚠ Using defaults (no user config at ~w)~n~n', [Path])
    ).

repl :-
    write('> '), flush_output,
    read_line_to_string(user_input, Input),
    (   Input == "quit" ; Input == end_of_file
    ->  writeln('The prophet has spoken.')
    ;   catch(handle_input(Input),
              E, (print_message(error, E))),
        repl
    ).

handle_input(Input) :-
    catch(
        (command_loop:handle_command(Input), !),
        Error,
        format('Error: ~w~n', [Error])
    ).

% Special commands for config management
handle_input("reload_config") :-
    config_loader:reload_user_config,
    hooks_loader:reload_user_hooks,
    writeln('Configuration reloaded.'), !.

handle_input("show_config") :-
    show_config, !.

handle_input("help") :-
    show_help, !.

% Helper predicates
show_help :-
    writeln(''),
    writeln('Special commands:'),
    writeln('  help           - Show this help message'),
    writeln('  reload_config  - Reload user configuration'),
    writeln('  show_config    - Display current configuration'),
    writeln('  quit           - Exit'),
    writeln('').


show_config :-
    writeln('Current configuration:'),
    writeln(''),
    findall(Name-Cmd, kb_device_providers:app_mapping(Name, Cmd), Apps),
    ( Apps = []
    -> writeln('  No app mappings defined.')
    ; writeln('  App Mappings:'),
      forall(member(N-C, Apps),
             format('    ~w -> ~w~n', [N, C]))
    ),
    writeln(''),
    findall(App, kb_device_providers:direct_app(App), DirectApps),
    ( DirectApps = []
    -> writeln('  No direct apps defined.')
    ; writeln('  Direct Apps:'),
      forall(member(A, DirectApps),
             format('    ~w~n', [A]))
    ),
    writeln(''),
    ( todo_destination(Path)
    -> format('  TODO destination: ~w~n', [Path])
    ; writeln('  TODO destination: (not set)')
    ),
    ( todo_context_mode(Mode)
    -> format('  TODO context mode: ~w~n', [Mode])
    ; writeln('  TODO context mode: (not set)')
    ),
    writeln(''), !.

:- initialization(main, main).
