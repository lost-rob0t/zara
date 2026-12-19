% ======================================================================
% FILE: kb/project_kb.pl
% ======================================================================
% Avesta project-ledger fact store (RAGE #1549).
%
% Declarations only: every event predicate carries a project-scope atom
% first. All logic lives in modules/project_kb.pl. Project fact files
% are consulted INTO this module (load_files/2 with module option) so
% bare agent-written facts land on these predicates.
%
% The store is event-sourced: state changes are new events, never edits.
% task_state/3 and fact status are derived by modules/project_kb.pl.

:- module(kb_project_kb, [
    idea/4,                 % idea(Scope, Id, Text, At)
    task_created/5,         % task_created(Scope, Id, Kind, Text, At)
    bug_weight/3,           % bug_weight(Scope, Id, Weight)
    promoted_from/4,        % promoted_from(Scope, TaskId, IdeaId, At)
    promote_next/3,         % promote_next(Scope, Id, At)
    claim/7,                % claim(Scope, TaskId, Worktree, AgentId, Commit, Occurrence, At)
    claim_released/4,       % claim_released(Scope, TaskId, Worktree, ClaimOccurrence)
    completion/5,           % completion(Scope, TaskId, Commit, Evidence, At)
    task_canceled/3,        % task_canceled(Scope, Id, At)
    issue/5,                % issue(Scope, Id, TaskId, Text, At)
    branch/4,               % branch(Scope, Id, IssueIds, At)
    kb_fact/9,              % kb_fact(Scope, Id, Topic, Subject, Pred, Args, Author, Confidence, At)
    conflict/5,             % conflict(Scope, Subject, FactA, FactB, At)
    fact_retracted/3,       % fact_retracted(Scope, Id, At)
    clear_scope/1           % clear_scope(+Scope) — test hygiene only
]).

:- dynamic idea/4.
:- dynamic task_created/5.
:- dynamic bug_weight/3.
:- dynamic promoted_from/4.
:- dynamic promote_next/3.
:- dynamic claim/7.
:- dynamic claim_released/4.
:- dynamic completion/5.
:- dynamic task_canceled/3.
:- dynamic issue/5.
:- dynamic branch/4.
:- dynamic kb_fact/9.
:- dynamic conflict/5.
:- dynamic fact_retracted/3.

clear_scope(Scope) :-
    retractall(idea(Scope, _, _, _)),
    retractall(task_created(Scope, _, _, _, _)),
    retractall(bug_weight(Scope, _, _)),
    retractall(promoted_from(Scope, _, _, _)),
    retractall(promote_next(Scope, _, _)),
    retractall(claim(Scope, _, _, _, _, _, _)),
    retractall(claim_released(Scope, _, _, _)),
    retractall(completion(Scope, _, _, _, _)),
    retractall(task_canceled(Scope, _, _)),
    retractall(issue(Scope, _, _, _, _)),
    retractall(branch(Scope, _, _, _)),
    retractall(kb_fact(Scope, _, _, _, _, _, _, _, _)),
    retractall(conflict(Scope, _, _, _, _)),
    retractall(fact_retracted(Scope, _, _)).
