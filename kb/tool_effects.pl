:- module(kb_tool_effects, [
    tool_effect/3,
    effect_predicate/1,
    tool_class/2,
    effecting_tool/1,
    tool_effect_kind/2
]).

% Tool effect classification, owned by the KB. Python bridges through
% PrologEngine; it never owns the classification. The executor side
% (ToolRegistry, prolog-rlm finalize) consults these facts to decide
% which tools need the canonical approval lifecycle.
%
% tool_effect(Tool, Class, Kinds)
%   Class: read   - pure observation; never mutates state or the world
%          write  - mutates durable local state (todos, org files, KB facts)
%          effect - reaches outside the KB: processes, network, devices
%   Kinds: subset of [process, durable_state, network]

:- dynamic(tool_effect/3).
:- multifile(tool_effect/3).

% --- Prolog-RLM sidecar tools -------------------------------------------------

tool_effect(read_file, read, []).
tool_effect(diff_file, read, []).
tool_effect(list_dir, read, []).
tool_effect(code_tasks, effect, [process, durable_state]).
tool_effect(code_task_cancel, effect, [process]).

% --- Todo surface ---------------------------------------------------------------

tool_effect(list_todos, read, []).
tool_effect(search_todos, read, []).
tool_effect(todo_brief, read, []).
tool_effect(add_todo, write, [durable_state]).
tool_effect(complete_todo, write, [durable_state]).
tool_effect(reopen_todo, write, [durable_state]).
tool_effect(schedule_todo, write, [durable_state]).
tool_effect(edit_todo, effect, [durable_state]).
tool_effect(export_todos, effect, [durable_state]).
tool_effect(open_org_todos, effect, [process]).
tool_effect(delete_todo, effect, [durable_state]).

% --- Canonical command surface (commands:execute/2) ----------------------------

tool_effect(greet, read, []).
tool_effect(play, effect, [process]).
tool_effect(pause, effect, [process]).
tool_effect(stop, effect, [process]).
tool_effect(resume, effect, [process]).
tool_effect(next, effect, [process]).
tool_effect(skip, effect, [process]).
tool_effect(text, effect, [network]).
tool_effect(open, effect, [process]).
tool_effect(search, effect, [process, network]).
tool_effect(dictation_start, effect, [process]).
tool_effect(dictation_stop, effect, [process]).
tool_effect(ask, effect, [network]).
tool_effect(timer, effect, [durable_state, process]).
tool_effect(alarm, effect, [process]).

% --- Effect predicates the query classifier treats as reaching effects ---------

effect_predicate(handle_command/1).
effect_predicate(execute/2).
effect_predicate(command_handler/2).
effect_predicate(execute_intent/2).
effect_predicate(process_create/3).
effect_predicate(launch_process/2).
effect_predicate(shell/1).
effect_predicate(shell/2).
effect_predicate(start_dictation/0).
effect_predicate(stop_dictation/0).

% --- Helpers --------------------------------------------------------------------

tool_class(Tool, Class) :-
    tool_effect(Tool, Class, _).

effecting_tool(Tool) :-
    tool_effect(Tool, Class, _),
    Class \= read.

tool_effect_kind(Tool, Kind) :-
    tool_effect(Tool, _, Kinds),
    member(Kind, Kinds).
