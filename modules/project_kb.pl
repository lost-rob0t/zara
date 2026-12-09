% ======================================================================
% FILE: modules/project_kb.pl
% ======================================================================
% Avesta project-ledger logic (RAGE #1549).
%
% Verbs return flat rows: Status = ok | error, Payload = rendered file
% lines (ok) or a reason atom (error). Errors are data, never throws.
% All ledger state is derived from the event facts in kb/project_kb.pl;
% nothing is mutated in place.

:- module(project_kb,
    [ record_idea/5,
      promote_idea/5,
      record_task/6,
      report_bug/6,
      promote_next/4,
      start_task/7,
      release_claim/5,
      complete_task/6,
      cancel_task/4,
      record_issue/6,
      open_branch/5,
      note_fact/10,
      retract_fact/4,
      task_state/3,
      task_row/7,
      queue_ids/3,
      fact_row/10,
      conflict_row/5,
      issue_row/5,
      branch_row/4,
      idea_row/4,
      project_kb_load/2
    ]).

:- use_module('../kb/project_kb').

% ----------------------------------------------------------------------
% Validation
% ----------------------------------------------------------------------

to_atom(Value, Atom) :-
    (   atom(Value)
    ->  Atom = Value
    ;   string(Value)
    ->  atom_string(Atom, Value)
    ).

to_string(Value, Str) :-
    (   string(Value)
    ->  Str = Value
    ;   atom(Value)
    ->  atom_string(Str, Value)
    ).

soft_atom(Value, Atom) :-
    to_atom(Value, Atom),
    !.
soft_atom(_, none).

must_scope(Scope) :- sized_atom(Scope, 128).

must_id(Id) :-
    to_atom(Id, Atom),
    atom_length(Atom, Length),
    Length > 0,
    Length =< 64,
    atom_codes(Atom, [First|Rest]),
    char_type(First, lower),
    maplist(id_char, Rest).

id_char(Code) :-
    char_type(Code, lower).
id_char(Code) :-
    char_type(Code, digit).
id_char(Code) :-
    Code == 0'_.

must_text(Text) :-
    to_string(Text, Str),
    string_length(Str, Length),
    Length > 0,
    Length =< 512.

must_worktree(Worktree) :- sized_atom(Worktree, 256).
must_agent(Agent) :- sized_atom(Agent, 128).
must_commit(Commit) :- sized_atom(Commit, 64).
must_author(Author) :- sized_atom(Author, 128).
must_topic(Topic) :- sized_atom(Topic, 128).
must_subject(Subject) :- sized_atom(Subject, 128).
must_pred(Pred) :- sized_atom(Pred, 128).

sized_atom(Value, Max) :-
    to_atom(Value, Atom),
    atom_length(Atom, Length),
    Length > 0,
    Length =< Max.

must_kind(Kind) :-
    member(Kind, [bug, feature]).

must_weight(Weight) :-
    integer(Weight),
    between(1, 10, Weight).

must_conf(Confidence) :-
    number(Confidence),
    Confidence >= 0,
    Confidence =< 1.

must_args(Args) :-
    is_list(Args),
    length(Args, Count),
    Count =< 16,
    maplist(sized_atom_(128), Args).

sized_atom_(Max, Value) :- sized_atom(Value, Max).

must_issue_ids(IssueIds) :-
    is_list(IssueIds),
    length(IssueIds, Count),
    Count > 0,
    Count =< 64,
    maplist(must_id, IssueIds).

% ----------------------------------------------------------------------
% Time
% ----------------------------------------------------------------------

now_iso(Atom) :-
    get_time(Time),
    stamp_date_time(Time, date(Y, Mo, D, H, Mi, S, _, _, _), 0),
    Sec is truncate(S),
    pad2(Mo, MoP), pad2(D, DP), pad2(H, HP), pad2(Mi, MiP), pad2(Sec, SP),
    format(string(Atom), '~w-~w-~wT~w:~w:~wZ', [Y, MoP, DP, HP, MiP, SP]).

pad2(N, Padded) :-
    (   N < 10
    ->  format(string(Padded), '0~w', [N])
    ;   format(string(Padded), '~w', [N])
    ).

% ----------------------------------------------------------------------
% Rendering — Prolog owns the canonical term syntax
% ----------------------------------------------------------------------

render_line(Term, Line) :-
    format(string(Line), '~q.', [Term]).

% ----------------------------------------------------------------------
% Derived state
% ----------------------------------------------------------------------

% A release cancels exactly the claim occurrence it names (review
% r4847644989): claim/7 carries a per-(scope, task, worktree) occurrence
% counter and claim_released/4 records that occurrence, so a release of
% an earlier claim never deactivates a later reclaim of the same
% worktree.
active_claim(Scope, Id, Worktree, AgentId, Commit) :-
    kb_project_kb:claim(Scope, Id, Worktree, AgentId, Commit, Occurrence, _),
    \+ kb_project_kb:claim_released(Scope, Id, Worktree, Occurrence).

% The one unreleased claim of a (scope, task, worktree) triple; start_task
% guarantees uniqueness, the cut keeps release deterministic.
active_claim_occurrence(Scope, Id, Worktree, Occurrence) :-
    kb_project_kb:claim(Scope, Id, Worktree, _, _, Occurrence, _),
    \+ kb_project_kb:claim_released(Scope, Id, Worktree, Occurrence),
    !.

next_claim_occurrence(Scope, Id, Worktree, Occurrence) :-
    aggregate_all(
        count,
        kb_project_kb:claim(Scope, Id, Worktree, _, _, _, _),
        Prior
    ),
    Occurrence is Prior + 1.

% A claim on a terminal task is history: completing or canceling frees
% the worktree slot.
open_claim(Scope, Id, Worktree) :-
    active_claim(Scope, Id, Worktree, _, _),
    \+ task_terminal(Scope, Id).

task_state(Scope, Id, State) :-
    task_created(Scope, Id, _, _, _),
    task_state_(Scope, Id, State).

task_state_(Scope, Id, canceled) :-
    task_canceled(Scope, Id, _),
    !.
task_state_(Scope, Id, done) :-
    completion(Scope, Id, _, _, _),
    !.
task_state_(Scope, Id, strt) :-
    active_claim(Scope, Id, _, _, _),
    !.
task_state_(Scope, Id, next) :-
    promote_next(Scope, Id, _),
    !.
task_state_(_, _, todo).

task_terminal(Scope, Id) :-
    completion(Scope, Id, _, _, _).
task_terminal(Scope, Id) :-
    task_canceled(Scope, Id, _).

task_row(Scope, Id, Kind, State, Text, Born, Weight) :-
    task_created(Scope, Id, Kind, Text, Born),
    task_state_(Scope, Id, State),
    (   bug_weight(Scope, Id, W)
    ->  Weight = W
    ;   Weight = none
    ).

idea_row(Scope, Id, Text, At) :-
    idea(Scope, Id, Text, At).

issue_row(Scope, Id, TaskId, Text, At) :-
    issue(Scope, Id, TaskId, Text, At).

branch_row(Scope, Id, IssueIds, At) :-
    branch(Scope, Id, IssueIds, At).

conflict_row(Scope, Subject, FactA, FactB, At) :-
    conflict(Scope, Subject, FactA, FactB, At).

fact_row(Scope, Id, Topic, Subject, Pred, Args, Origin, Author, At, Status) :-
    kb_fact(Scope, Id, Topic, Subject, Pred, Args, Author, _, At),
    Origin = Author,
    (   fact_retracted(Scope, Id, _)
    ->  Status = retracted
    ;   Status = active
    ).

% Queue ordering: own active claims (strt) first, then next (bugs by
% descending weight, then features oldest first), then todo (same rule).
% Foreign-worktree claims never appear.

queue_ids(Scope, Worktree, Ids) :-
    findall(cand(Priority, Key, Id),
            queue_candidate(Scope, Worktree, Priority, Key, Id),
            Candidates),
    sort(Candidates, Ordered),
    maplist(arg(3), Ordered, Ids).

queue_candidate(Scope, Worktree, 0, key(0, '', Id), Id) :-
    task_created(Scope, Id, _, _, _),
    active_claim(Scope, Id, Worktree, _, _),
    \+ completion(Scope, Id, _, _, _),
    \+ task_canceled(Scope, Id, _).
queue_candidate(Scope, _, 1, key(NegWeight, Born, Id), Id) :-
    task_created(Scope, Id, bug, _, Born),
    bug_weight(Scope, Id, Weight),
    NegWeight is -Weight,
    promote_next(Scope, Id, _),
    task_is_open(Scope, Id).
queue_candidate(Scope, _, 2, key(0, Born, Id), Id) :-
    task_created(Scope, Id, feature, _, Born),
    promote_next(Scope, Id, _),
    task_is_open(Scope, Id).
queue_candidate(Scope, _, 3, key(NegWeight, Born, Id), Id) :-
    task_created(Scope, Id, bug, _, Born),
    bug_weight(Scope, Id, Weight),
    NegWeight is -Weight,
    \+ promote_next(Scope, Id, _),
    task_is_open(Scope, Id).
queue_candidate(Scope, _, 4, key(0, Born, Id), Id) :-
    task_created(Scope, Id, feature, _, Born),
    \+ promote_next(Scope, Id, _),
    task_is_open(Scope, Id).

task_is_open(Scope, Id) :-
    \+ completion(Scope, Id, _, _, _),
    \+ task_canceled(Scope, Id, _),
    \+ active_claim(Scope, Id, _, _, _).

% ----------------------------------------------------------------------
% Loading
% ----------------------------------------------------------------------

project_kb_load(Dir, Report) :-
    (   exists_directory(Dir)
    ->  project_files(Dir, Files),
        maplist(load_one, Files, Report)
    ;   Report = []
    ).

project_files(Dir, Files) :-
    kb_dir(Dir, KBDir),
    kb_files(KBDir, KBBase),
    maplist(join_path(KBDir), KBBase, KBFiles),
    ledger_path(Dir, Ledger),
    (   exists_file(Ledger)
    ->  append(KBFiles, [Ledger], Files)
    ;   Files = KBFiles
    ).

kb_dir(Dir, KBDir) :-
    atomic_list_concat([Dir, 'kb'], '/', KBDir).

ledger_path(Dir, Ledger) :-
    atomic_list_concat([Dir, 'ledger.pl'], '/', Ledger).

kb_files(KBDir, BaseNames) :-
    (   exists_directory(KBDir)
    ->  directory_files(KBDir, Entries),
        include(is_project_pl, Entries, Unsorted),
        sort(Unsorted, BaseNames)
    ;   BaseNames = []
    ).

is_project_pl(Name) :-
    atom_concat(_, '.pl', Name),
    \+ atom_concat('.', _, Name).

join_path(Dir, Name, Path) :-
    atomic_list_concat([Dir, Name], '/', Path).

% Project fact files carry bare ground facts only — the limited syntax.
% read_term/3 with syntax_errors(fail) makes a corrupt file fail its own
% load (degrade that file, keep the rest). Identical facts are skipped on
% reload so re-consulting the same project never duplicates events.
load_one(File, load{'File': Base, 'Status': Status}) :-
    file_base_name(File, Base),
    (   catch(load_facts_file(File), _, fail)
    ->  Status = ok
    ;   Status = error
    ).

load_facts_file(File) :-
    setup_call_cleanup(
        open(File, read, Stream),
        read_facts(Stream),
        close(Stream)).

read_facts(Stream) :-
    read_term(Stream, Term, [syntax_errors(fail)]),
    read_facts_loop(Stream, Term).

read_facts_loop(_, end_of_file) :- !.
read_facts_loop(Stream, Term) :-
    load_facts_term(Term),
    read_term(Stream, Next, [syntax_errors(fail)]),
    read_facts_loop(Stream, Next).

% Loaded terms are data, never goals (review r4847554690): only the
% declared fact functor/arities are accepted, duplicates are detected
% with clause/2, and a file carrying any other term (builtins such as
% halt/0, shell/1, assertz/1) degrades that whole file to error without
% executing anything.
allowed_fact_signature(idea, 4).
allowed_fact_signature(task_created, 5).
allowed_fact_signature(bug_weight, 3).
allowed_fact_signature(promoted_from, 4).
allowed_fact_signature(promote_next, 3).
allowed_fact_signature(claim, 7).
allowed_fact_signature(claim_released, 4).
allowed_fact_signature(completion, 5).
allowed_fact_signature(task_canceled, 3).
allowed_fact_signature(issue, 5).
allowed_fact_signature(branch, 4).
allowed_fact_signature(kb_fact, 9).
allowed_fact_signature(conflict, 5).
allowed_fact_signature(fact_retracted, 3).

allowed_fact_term(Term) :-
    functor(Term, Name, Arity),
    allowed_fact_signature(Name, Arity).

% Ledgers written by master carried claim/6 and a claim_released/4 whose
% last argument is an ISO timestamp (review 21716 finding 2). The claim/7
% allowlist would degrade such a file to error and silently drop all
% persisted history on upgrade, so legacy terms migrate on load: a legacy
% claim becomes occurrence 0 and a legacy release cancels occurrence 0.
% New claims start at occurrence 1 (next_claim_occurrence/4 counts prior
% claims), so the migrated sentinel never collides with a live occurrence.
legacy_fact_term(claim(Scope, Id, Worktree, Agent, Commit, Stamp),
                 claim(Scope, Id, Worktree, Agent, Commit, 0, Stamp)).
legacy_fact_term(claim_released(Scope, Id, Worktree, Stamp),
                 claim_released(Scope, Id, Worktree, 0)) :-
    \+ integer(Stamp).
legacy_fact_term(Term, Term).

load_facts_term(Term) :-
    ground(Term),
    Term \= (_:_),
    Term \= (_:-_),
    legacy_fact_term(Term, Fact),
    allowed_fact_term(Fact),
    (   clause(kb_project_kb:Fact, true)
    ->  true
    ;   assertz(kb_project_kb:Fact)
    ).

% ----------------------------------------------------------------------
% Verbs — ideas
% ----------------------------------------------------------------------

record_idea(Scope, Id, Text, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ must_text(Text) -> Reason = must_text
    ;   kb_project_kb:idea(ScopeA, IdA, _, _) -> Reason = idea_exists
    ).
record_idea(Scope, Id, Text, ok, [Line]) :-
    must_scope(Scope),
    must_id(Id),
    must_text(Text),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    \+ kb_project_kb:idea(ScopeA, IdA, _, _),
    to_string(Text, TextStr),
    now_iso(Now),
    assertz(kb_project_kb:idea(ScopeA, IdA, TextStr, Now)),
    render_line(idea(ScopeA, IdA, TextStr, Now), Line).

promote_idea(Scope, IdeaId, TaskId, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(IdeaId, IdeaA),
    soft_atom(TaskId, TaskA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(IdeaId) -> Reason = must_id
    ;   \+ must_id(TaskId) -> Reason = must_id
    ;   \+ kb_project_kb:idea(ScopeA, IdeaA, _, _) -> Reason = unknown_idea
    ;   kb_project_kb:task_created(ScopeA, TaskA, _, _, _) -> Reason = task_exists
    ).
promote_idea(Scope, IdeaId, TaskId, ok, [TaskLine, FromLine]) :-
    must_scope(Scope),
    must_id(IdeaId),
    must_id(TaskId),
    soft_atom(Scope, ScopeA),
    soft_atom(IdeaId, IdeaA),
    soft_atom(TaskId, TaskA),
    kb_project_kb:idea(ScopeA, IdeaA, TextStr, _),
    \+ kb_project_kb:task_created(ScopeA, TaskA, _, _, _),
    now_iso(Now),
    assertz(kb_project_kb:task_created(ScopeA, TaskA, feature, TextStr, Now)),
    assertz(kb_project_kb:promoted_from(ScopeA, TaskA, IdeaA, Now)),
    render_line(task_created(ScopeA, TaskA, feature, TextStr, Now), TaskLine),
    render_line(promoted_from(ScopeA, TaskA, IdeaA, Now), FromLine).

% ----------------------------------------------------------------------
% Verbs — tasks
% ----------------------------------------------------------------------

record_task(Scope, Id, Kind, Text, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ must_kind(Kind) -> Reason = must_kind
    ;   \+ must_text(Text) -> Reason = must_text
    ;   kb_project_kb:task_created(ScopeA, IdA, _, _, _) -> Reason = task_exists
    ).
record_task(Scope, Id, Kind, Text, ok, [Line]) :-
    must_scope(Scope),
    must_id(Id),
    must_kind(Kind),
    must_text(Text),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    \+ kb_project_kb:task_created(ScopeA, IdA, _, _, _),
    to_string(Text, TextStr),
    now_iso(Now),
    assertz(kb_project_kb:task_created(ScopeA, IdA, Kind, TextStr, Now)),
    render_line(task_created(ScopeA, IdA, Kind, TextStr, Now), Line).

report_bug(Scope, Id, Text, Weight, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ must_text(Text) -> Reason = must_text
    ;   \+ must_weight(Weight) -> Reason = must_weight
    ;   kb_project_kb:task_created(ScopeA, IdA, _, _, _) -> Reason = task_exists
    ).
report_bug(Scope, Id, Text, Weight, ok, [TaskLine, WeightLine]) :-
    must_scope(Scope),
    must_id(Id),
    must_text(Text),
    must_weight(Weight),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    \+ kb_project_kb:task_created(ScopeA, IdA, _, _, _),
    to_string(Text, TextStr),
    now_iso(Now),
    assertz(kb_project_kb:task_created(ScopeA, IdA, bug, TextStr, Now)),
    assertz(kb_project_kb:bug_weight(ScopeA, IdA, Weight)),
    render_line(task_created(ScopeA, IdA, bug, TextStr, Now), TaskLine),
    render_line(bug_weight(ScopeA, IdA, Weight), WeightLine).

promote_next(Scope, Id, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ kb_project_kb:task_created(ScopeA, IdA, _, _, _) -> Reason = unknown_task
    ;   task_terminal(ScopeA, IdA) -> Reason = terminal_state
    ;   kb_project_kb:promote_next(ScopeA, IdA, _) -> Reason = must_be_todo
    ).
promote_next(Scope, Id, ok, [Line]) :-
    must_scope(Scope),
    must_id(Id),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    kb_project_kb:task_created(ScopeA, IdA, _, _, _),
    \+ task_terminal(ScopeA, IdA),
    \+ kb_project_kb:promote_next(ScopeA, IdA, _),
    now_iso(Now),
    assertz(kb_project_kb:promote_next(ScopeA, IdA, Now)),
    render_line(promote_next(ScopeA, IdA, Now), Line).

cancel_task(Scope, Id, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ kb_project_kb:task_created(ScopeA, IdA, _, _, _) -> Reason = unknown_task
    ;   task_terminal(ScopeA, IdA) -> Reason = terminal_state
    ).
cancel_task(Scope, Id, ok, [Line]) :-
    must_scope(Scope),
    must_id(Id),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    kb_project_kb:task_created(ScopeA, IdA, _, _, _),
    \+ task_terminal(ScopeA, IdA),
    now_iso(Now),
    assertz(kb_project_kb:task_canceled(ScopeA, IdA, Now)),
    render_line(task_canceled(ScopeA, IdA, Now), Line).

% ----------------------------------------------------------------------
% Verbs — claims
% ----------------------------------------------------------------------

start_task(Scope, Id, Worktree, AgentId, Commit, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    soft_atom(Worktree, WorktreeA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ must_worktree(Worktree) -> Reason = must_worktree
    ;   \+ must_agent(AgentId) -> Reason = must_agent
    ;   \+ must_commit(Commit) -> Reason = must_commit
    ;   \+ kb_project_kb:task_created(ScopeA, IdA, _, _, _) -> Reason = unknown_task
    ;   task_terminal(ScopeA, IdA) -> Reason = terminal_state
    ;   \+ kb_project_kb:promote_next(ScopeA, IdA, _) -> Reason = must_be_next
    ;   active_claim(ScopeA, IdA, _, _, _) -> Reason = already_claimed
    ;   open_claim(ScopeA, _, WorktreeA) -> Reason = worktree_busy
    ).
start_task(Scope, Id, Worktree, AgentId, Commit, ok, [Line]) :-
    must_scope(Scope),
    must_id(Id),
    must_worktree(Worktree),
    must_agent(AgentId),
    must_commit(Commit),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    soft_atom(Worktree, WorktreeA),
    soft_atom(AgentId, AgentA),
    soft_atom(Commit, CommitA),
    kb_project_kb:task_created(ScopeA, IdA, _, _, _),
    \+ task_terminal(ScopeA, IdA),
    kb_project_kb:promote_next(ScopeA, IdA, _),
    \+ active_claim(ScopeA, IdA, _, _, _),
    \+ open_claim(ScopeA, _, WorktreeA),
    next_claim_occurrence(ScopeA, IdA, WorktreeA, Occurrence),
    now_iso(Now),
    assertz(kb_project_kb:claim(ScopeA, IdA, WorktreeA, AgentA, CommitA, Occurrence, Now)),
    render_line(claim(ScopeA, IdA, WorktreeA, AgentA, CommitA, Occurrence, Now), Line).

release_claim(Scope, Id, Worktree, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    soft_atom(Worktree, WorktreeA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ must_worktree(Worktree) -> Reason = must_worktree
    ;   \+ kb_project_kb:task_created(ScopeA, IdA, _, _, _) -> Reason = unknown_task
    ;   \+ active_claim(ScopeA, IdA, WorktreeA, _, _) -> Reason = not_claim_owner
    ).
release_claim(Scope, Id, Worktree, ok, [Line]) :-
    must_scope(Scope),
    must_id(Id),
    must_worktree(Worktree),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    soft_atom(Worktree, WorktreeA),
    active_claim(ScopeA, IdA, WorktreeA, _, _),
    active_claim_occurrence(ScopeA, IdA, WorktreeA, Occurrence),
    assertz(kb_project_kb:claim_released(ScopeA, IdA, WorktreeA, Occurrence)),
    render_line(claim_released(ScopeA, IdA, WorktreeA, Occurrence), Line).

% ----------------------------------------------------------------------
% Verbs — completion
% ----------------------------------------------------------------------

complete_task(Scope, Id, Commit, Evidence, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ must_commit(Commit) -> Reason = must_commit
    ;   \+ must_text(Evidence) -> Reason = must_text
    ;   \+ kb_project_kb:task_created(ScopeA, IdA, _, _, _) -> Reason = unknown_task
    ;   task_terminal(ScopeA, IdA) -> Reason = terminal_state
    ).
complete_task(Scope, Id, Commit, Evidence, ok, [Line]) :-
    must_scope(Scope),
    must_id(Id),
    must_commit(Commit),
    must_text(Evidence),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    soft_atom(Commit, CommitA),
    to_string(Evidence, EvidenceStr),
    kb_project_kb:task_created(ScopeA, IdA, _, _, _),
    \+ task_terminal(ScopeA, IdA),
    now_iso(Now),
    assertz(kb_project_kb:completion(ScopeA, IdA, CommitA, EvidenceStr, Now)),
    render_line(completion(ScopeA, IdA, CommitA, EvidenceStr, Now), Line).

% ----------------------------------------------------------------------
% Verbs — issues and branches
% ----------------------------------------------------------------------

record_issue(Scope, Id, TaskId, Text, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    soft_atom(TaskId, TaskA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ must_id(TaskId) -> Reason = must_id
    ;   \+ must_text(Text) -> Reason = must_text
    ;   kb_project_kb:issue(ScopeA, IdA, _, _, _) -> Reason = issue_exists
    ;   \+ kb_project_kb:task_created(ScopeA, TaskA, _, _, _) -> Reason = unknown_task
    ).
record_issue(Scope, Id, TaskId, Text, ok, [Line]) :-
    must_scope(Scope),
    must_id(Id),
    must_id(TaskId),
    must_text(Text),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    soft_atom(TaskId, TaskA),
    \+ kb_project_kb:issue(ScopeA, IdA, _, _, _),
    kb_project_kb:task_created(ScopeA, TaskA, _, _, _),
    to_string(Text, TextStr),
    now_iso(Now),
    assertz(kb_project_kb:issue(ScopeA, IdA, TaskA, TextStr, Now)),
    render_line(issue(ScopeA, IdA, TaskA, TextStr, Now), Line).

open_branch(Scope, Id, IssueIds, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ must_issue_ids(IssueIds) -> Reason = must_issue_ids
    ;   kb_project_kb:branch(ScopeA, IdA, _, _) -> Reason = branch_exists
    ;   \+ issues_known(ScopeA, IssueIds) -> Reason = unknown_issue
    ).
open_branch(Scope, Id, IssueIds, ok, [Line]) :-
    must_scope(Scope),
    must_id(Id),
    must_issue_ids(IssueIds),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    \+ kb_project_kb:branch(ScopeA, IdA, _, _),
    issues_known(ScopeA, IssueIds),
    maplist(to_atom, IssueIds, IssueAtoms),
    now_iso(Now),
    assertz(kb_project_kb:branch(ScopeA, IdA, IssueAtoms, Now)),
    render_line(branch(ScopeA, IdA, IssueAtoms, Now), Line).

issues_known(Scope, IssueIds) :-
    maplist(known_issue(Scope), IssueIds).

known_issue(Scope, IssueId) :-
    soft_atom(IssueId, IssueA),
    kb_project_kb:issue(Scope, IssueA, _, _, _).

% ----------------------------------------------------------------------
% Verbs — canon facts
% ----------------------------------------------------------------------

note_fact(Scope, Id, Topic, Subject, Pred, Args, Author, Confidence,
          error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    soft_atom(Subject, SubjectA),
    soft_atom(Pred, PredA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ must_topic(Topic) -> Reason = must_topic
    ;   \+ must_subject(Subject) -> Reason = must_subject
    ;   \+ must_pred(Pred) -> Reason = must_pred
    ;   \+ must_args(Args) -> Reason = must_args
    ;   \+ must_author(Author) -> Reason = must_author
    ;   \+ must_conf(Confidence) -> Reason = must_conf
    ;   maplist(to_string, Args, ArgStrings),
        kb_project_kb:kb_fact(ScopeA, IdA, _, _, _, _, _, _, _),
        \+ identical_fact(ScopeA, SubjectA, PredA, ArgStrings, _),
        kb_project_kb:kb_fact(ScopeA, IdA, _, _, _, _, _, _, _) -> Reason = fact_exists
    ).
note_fact(Scope, Id, Topic, Subject, Pred, Args, Author, Confidence,
          ok, Payload) :-
    must_scope(Scope),
    must_id(Id),
    must_topic(Topic),
    must_subject(Subject),
    must_pred(Pred),
    must_args(Args),
    must_author(Author),
    must_conf(Confidence),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    soft_atom(Topic, TopicA),
    soft_atom(Subject, SubjectA),
    soft_atom(Pred, PredA),
    soft_atom(Author, AuthorA),
    maplist(to_string, Args, ArgStrings),
    (   identical_fact(ScopeA, SubjectA, PredA, ArgStrings, _ExistingId)
    ->  Payload = []
    ;   now_iso(Now),
        assertz(kb_project_kb:kb_fact(ScopeA, IdA, TopicA, SubjectA, PredA,
                                      ArgStrings, AuthorA, Confidence, Now)),
        render_line(kb_fact(ScopeA, IdA, TopicA, SubjectA, PredA,
                            ArgStrings, AuthorA, Confidence, Now),
                    FactLine),
        (   conflicting_fact(ScopeA, SubjectA, PredA, ArgStrings, OtherId)
        ->  assertz(kb_project_kb:conflict(ScopeA, SubjectA, OtherId, IdA, Now)),
            render_line(conflict(ScopeA, SubjectA, OtherId, IdA, Now),
                        ConflictLine),
            Payload = [FactLine, ConflictLine]
        ;   Payload = [FactLine]
        )
    ).

identical_fact(Scope, Subject, Pred, Args, Id) :-
    kb_project_kb:kb_fact(Scope, Id, _, Subject, Pred, Args, _, _, _),
    \+ kb_project_kb:fact_retracted(Scope, Id, _).

conflicting_fact(Scope, Subject, Pred, Args, Id) :-
    kb_project_kb:kb_fact(Scope, Id, _, Subject, Pred, OtherArgs, _, _, _),
    Args \= OtherArgs,
    \+ kb_project_kb:fact_retracted(Scope, Id, _).

retract_fact(Scope, Id, error, Reason) :-
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    (   \+ must_scope(Scope) -> Reason = must_scope
    ;   \+ must_id(Id) -> Reason = must_id
    ;   \+ kb_project_kb:kb_fact(ScopeA, IdA, _, _, _, _, _, _, _) -> Reason = unknown_fact
    ;   kb_project_kb:fact_retracted(ScopeA, IdA, _) -> Reason = already_retracted
    ).
retract_fact(Scope, Id, ok, [Line]) :-
    must_scope(Scope),
    must_id(Id),
    soft_atom(Scope, ScopeA),
    soft_atom(Id, IdA),
    kb_project_kb:kb_fact(ScopeA, IdA, _, _, _, _, _, _, _),
    \+ kb_project_kb:fact_retracted(ScopeA, IdA, _),
    now_iso(Now),
    assertz(kb_project_kb:fact_retracted(ScopeA, IdA, Now)),
    render_line(fact_retracted(ScopeA, IdA, Now), Line).
