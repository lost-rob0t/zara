:- module(skill_rlm_bridge, [
    zara_rlm_bridge_active/0,
    sync_from_skill_registry/0,
    load_zara_skill_pack/2,
    skill_tool_schema/2,
    skill_rlm_effect/2,
    shutdown_rlm_async/1,
    retract_export_state/0
]).
% Bridge from the ZARA-SKILL/1 catalog to prolog-rlm's capability-gated tool
% ABI. This is the real interop step of the migration: the vendored prolog-rlm
% tree (flake input, exported as PROLOG_RLM_HOME) is loaded inside zara's SWI
% engine, and the live skill catalog projects into
% rlm_tool_loader:tool_pack/2 + tool_pack_manifest/2 so any prolog-rlm agent
% registry can load the zara_skills pack and invoke skills through
% rlm_tool:tool_invoke/7. Skill logic stays in the skill files; this module
% only projects descriptors and forwards invocations.
%
% Effect mapping onto rlm_authority effect classes: pure|read -> read (least
% privilege; read takes the direct fresh path), write -> write,
% process -> process. zara's result cap and argument validation run inside
% skill_registry:skill_invoke/3 exactly as the python tool path invokes them.
%
% Dormant contract: without PROLOG_RLM_HOME (or when the vendored tree is
% absent) the bridge loads cleanly and reports inactive; the skill system and
% main.pl are unaffected. In the flake environment the bridge is active.

:- dynamic bridge_dormant/0.
:- dynamic exported_skill/2.   % exported_skill(Name, RlmEffect)

zara_rlm_bridge_active :-
    \+ bridge_dormant.

setup_bridge :-
    retractall(bridge_dormant),
    (   rlm_loader_path(LoaderPath)
    ->  file_directory_name(LoaderPath, RlmDir),
        atomic_list_concat([RlmDir, '/rlm_tool.pl'], ToolPath),
        % File-load rlm_tool first: loading only the loader can leave rlm_tool
        % as an empty module stub when the loader's use_module(rlm_tool, [])
        % resolves against a partially-registered cycle.
        catch(use_module(ToolPath), _, true),
        catch(use_module(LoaderPath), _, true),
        (   current_predicate(rlm_tool:tool_registry_create/1),
            current_predicate(rlm_tool_loader:rlm_load_tools/3)
        ->  true
        ;   assertz(bridge_dormant)
        )
    ;   assertz(bridge_dormant)
    ).

rlm_loader_path(LoaderPath) :-
    getenv('PROLOG_RLM_HOME', Home),
    exists_directory(Home),
    atomic_list_concat([Home, '/rlm_tool_loader.pl'], LoaderPath),
    exists_file(LoaderPath).

% Declared dynamic before the vendored loader loads: runtime assertz into a
% multifile-but-static foreign predicate is a permission error, and the
% manifest facts change with the live catalog. In dormant environments this
% leaves an empty two-predicate rlm_tool_loader module — harmless.
:- dynamic(rlm_tool_loader:tool_pack/2).
:- dynamic(rlm_tool_loader:tool_pack_manifest/2).

:- setup_bridge,
   (   zara_rlm_bridge_active
   ->  assertz(rlm_tool_loader:tool_pack(
                   zara_skills,
                   skill_rlm_bridge:load_zara_skill_pack))
   ;   true ).

% --- effect mapping ----------------------------------------------------------------

skill_rlm_effect(pure, read).
skill_rlm_effect(read, read).
skill_rlm_effect(write, write).
skill_rlm_effect(process, process).

% --- catalog projection --------------------------------------------------------------

sync_from_skill_registry :-
    zara_rlm_bridge_active,
    !,
    retract_export_state,
    forall(skill_registry:skill_catalog_row(Name, _, SideEffect, _),
           project_export(Name, SideEffect)),
    sync_pack_facts.

sync_from_skill_registry.

project_export(Name, SideEffect) :-
    (   skill_rlm_effect(SideEffect, Effect)
    ->  assertz(exported_skill(Name, Effect))
    ;   format(string(Message),
               "skill ~w declares side_effect ~w which has no rlm effect class",
               [Name, SideEffect]),
        throw(skill_bridge_unsupported_effect(Message))
    ).

retract_export_state :-
    retractall(exported_skill(_, _)),
    catch(retractall(rlm_tool_loader:tool_pack_manifest(zara_skills, _)),
          _, true).

sync_pack_facts :-
    findall(tool_export{name:Name,
                        capability:tool(Name),
                        effect:Effect},
            exported_skill(Name, Effect),
            Exports),
    Manifest = tool_pack_manifest{library:skill_rlm_bridge,
                                  category:zara_skill,
                                  tools:Exports},
    assertz(rlm_tool_loader:tool_pack_manifest(zara_skills, Manifest)).

% --- trusted pack loader ---------------------------------------------------------------

load_zara_skill_pack(Registry, ok(loaded_count(Count))) :-
    findall(Name, exported_skill(Name, _), Names),
    length(Names, Count),
    forall(member(Name, Names),
           (   skill_tool_schema(Name, Schema),
               Handler = skill_rlm_bridge:skill_tool_handler(Name),
               rlm_tool:tool_register(Registry, Schema, Handler, ok(_))
           )).

skill_tool_schema(Name, Schema) :-
    skill_registry:skill_descriptor(Name, Description, _),
    exported_skill(Name, Effect),
    skill_registry:skill_args(Name, Args),
    arguments_schema(Args, ArgumentsSchema),
    Schema = tool_schema{name:Name,
                         description:Description,
                         capability:tool(Name),
                         effect:Effect,
                         arguments:ArgumentsSchema,
                         result:_{type:object,
                                  required:[text],
                                  additional_properties:false,
                                  properties:_{text:_{type:string}}}}.

arguments_schema(Args, _{type:object,
                         required:Required,
                         additional_properties:false,
                         properties:Properties}) :-
    findall(ArgName,
            (member(arg(ArgName, _, Required0, _), Args), Required0 == true),
            Required),
    findall(ArgName-_{type:ArgType},
            member(arg(ArgName, ArgType, _, _), Args),
            Pairs),
    dict_create(Properties, properties, Pairs).

% --- invocation handler -----------------------------------------------------------------

skill_tool_handler(SkillName, Args, _{text:Text}) :-
    skill_registry:skill_invoke(SkillName, Args, ok(Text)),
    !.
skill_tool_handler(SkillName, _Args, _) :-
    skill_registry:skill_invoke(SkillName, _Args, error(Code, Message)),
    !,
    format(string(Reason), "~w: ~w", [Code, Message]),
    throw(skill_bridge_error(SkillName, Reason)).
skill_tool_handler(SkillName, _, _) :-
    throw(skill_bridge_error(SkillName, "skill disappeared from the registry")).

% --- engine shutdown ---------------------------------------------------------------------
%
% rlm_tool:tool_invoke/7 submits through rlm_async, whose lazily created
% runtime is one message queue plus eight detached worker threads. SWI's
% cleanup-time stop cannot kill those detached workers, so interpreter
% exit ends in "WARNING: Failed to stop Prolog threads. Not reclaiming
% memory." (issue #416). In the vendored worker loop, abort-class
% exceptions ($aborted/abort) end a worker rather than resume it, and
% the loop's other clean exit is a stop message that nothing in the
% pack ever delivers, so this predicate delivers it: send one stop per
% worker, wait for the detached workers to exit, destroy the queue and
% retract the runtime fact. Status is inactive (no runtime),
% stopped(WorkerCount) (all workers exited) or timeout(Remaining) (the
% deadline passed with workers still alive; the runtime is left intact
% so a later shutdown can retry). A later rlm_async_submit lazily
% recreates the runtime, so shutdown is safe while the engine stays up.

shutdown_rlm_async(Status) :-
    (   current_predicate(rlm_async:async_runtime/3),
        rlm_async:async_runtime(Queue, Workers, _)
    ->  length(Workers, Count),
        signal_workers(Count, Queue),
        await_workers(Workers, 250, Remaining),
        (   Remaining == []
        ->  catch(message_queue_destroy(Queue), _, true),
            retractall(rlm_async:async_runtime(_, _, _)),
            Status = stopped(Count)
        ;   Status = timeout(Remaining)
        )
    ;   Status = inactive
    ).

signal_workers(0, _) :- !.
signal_workers(Count, Queue) :-
    catch(thread_send_message(Queue, stop, []), _, true),
    Next is Count - 1,
    signal_workers(Next, Queue).

await_workers(Workers, Attempts, Remaining) :-
    workers_alive(Workers, Alive),
    await_alive(Alive, Attempts, Remaining).

await_alive([], _, []) :- !.
await_alive(Alive, 0, Alive) :- !.
await_alive(Alive, Attempts, Remaining) :-
    sleep(0.02),
    workers_alive(Alive, Still),
    Next is Attempts - 1,
    await_alive(Still, Next, Remaining).

workers_alive([], []).
workers_alive([Worker|Workers], [Worker|Alive]) :-
    worker_alive(Worker),
    !,
    workers_alive(Workers, Alive).
workers_alive([_|Workers], Alive) :-
    workers_alive(Workers, Alive).

worker_alive(Worker) :-
    catch(thread_property(Worker, status(_)), _, fail).
