:- multifile skill_registry:skill/2.
:- multifile skill_registry:skill_run/3.

skill_registry:skill(kiban, skill([
    description("Bug-first kiban triage: next work pick, board status, board init."),
    side_effect(pure),
    arg(repo, string, [required(false), description("Repository root holding .zara/kiban (default '.').")])
])).

skill_registry:skill(kiban_next, skill([
    description("Pick the next kiban work item, bugs first."),
    side_effect(pure),
    arg(repo, string, [required(false), description("Repository root holding .zara/kiban (default '.').")])
])).

skill_registry:skill(kiban_status, skill([
    description("Kiban board summary: per-column counts and the bug-first next pick."),
    side_effect(pure),
    arg(repo, string, [required(false), description("Repository root holding .zara/kiban (default '.').")])
])).

skill_registry:skill(kiban_init, skill([
    description("Initialize the internal kiban board file (idempotent)."),
    side_effect(write),
    arg(repo, string, [required(false), description("Repository root holding .zara/kiban (default '.').")]),
    arg(force, boolean, [required(false), description("Rewrite even if the board exists (default false).")])
])).

skill_registry:skill_run(kiban, Args, Report) :-
    kiban_arg(Args, repo, '.', Repo),
    kiban_guarded(kiban_next_report(Repo, Report), Report).

skill_registry:skill_run(kiban_next, Args, Report) :-
    kiban_arg(Args, repo, '.', Repo),
    kiban_guarded(kiban_next_report(Repo, Report), Report).

skill_registry:skill_run(kiban_status, Args, Report) :-
    kiban_arg(Args, repo, '.', Repo),
    kiban_guarded(kiban_status_report(Repo, Report), Report).

skill_registry:skill_run(kiban_init, Args, Report) :-
    kiban_arg(Args, repo, '.', Repo),
    kiban_arg(Args, force, false, Force),
    kiban_guarded(kiban_init_report(Repo, Force, Report), Report).

% Optional-argument helper: python-encoded args are tagged dicts and SWI
% dicts never partially match, so optional keys go through get_dict/3
% (see skill_gotcha facts in the repository KB).
kiban_arg(Args, Name, Default, Value) :-
    (   get_dict(Name, Args, V) -> Value = V ; Value = Default ).

% Run the handler, folding any thrown kiban error into an actionable
% report string instead of surfacing a skill_failed exception.
kiban_guarded(Goal, Report) :-
    (   catch(Goal, error(_, Message), Report = Message)
    ->  true
    ;   Report = "kiban: could not compute the report" ).

kiban_paths(Repo, IssuesPath, BoardPath) :-
    absolute_file_name(Repo, Dir, [file_type(directory)]),
    format(atom(IssuesPath), '~w/.zara/kiban/issues.pl', [Dir]),
    format(atom(BoardPath), '~w/.zara/kiban/board.pl', [Dir]).

kiban_load(Repo, BoardPath) :-
    kiban_paths(Repo, IssuesPath, BoardPath),
    (   exists_file(IssuesPath)
    ->  load_files(IssuesPath, [module(user), if(not_loaded)])
    ;   format(string(Message),
               "issue mirror missing at ~w — run python3 .zara/plugins/kiban/import_issues.py",
               [IssuesPath]),
        throw(error(kiban_missing_mirror, Message))
    ),
    (   exists_file(BoardPath)
    ->  load_files(BoardPath, [module(user), if(not_loaded)])
    ;   format(string(Message),
               "kiban board missing at ~w — run kiban_init",
               [BoardPath]),
        throw(error(kiban_missing_board, Message))
    ).

kiban_next_report(Repo, Report) :-
    kiban_load(Repo, _BoardPath),
    user:kiban_select_next(Issue),
    (   Issue == none
    ->  Report = "kiban backlog empty"
    ;   kiban_pick_report(Issue, Report) ).

kiban_pick_report(Issue, Report) :-
    (   catch(user:forgejo_issue(Issue, _, Title, _), _, fail) -> true
    ;   Title = '(unmirrored)' ),
    (   user:kiban_current_card(Issue, Column, Rank, Reason) -> true
    ;   Column = uncarded, Rank = 0, Reason = '' ),
    (   user:kiban_is_bug(Issue) -> Bug = ', bug' ; Bug = '' ),
    format(string(Report), "next: #~w — ~a [~a, rank ~w~a]~nreason: ~a",
           [Issue, Title, Column, Rank, Bug, Reason]).

kiban_status_report(Repo, Report) :-
    kiban_load(Repo, _BoardPath),
    user:kiban_column_order(Columns),
    kiban_status_counts(Columns, Lines0),
    user:kiban_select_next(Issue),
    (   Issue == none
    ->  Next = "kiban backlog empty"
    ;   kiban_pick_report(Issue, Next) ),
    append(Lines0, [Next], Lines),
    atomic_list_concat(Lines, '\n', ReportAtom),
    atom_string(Report, ReportAtom).

kiban_status_counts([], []).
kiban_status_counts([Column|Rest], [Line|Lines]) :-
    user:kiban_order(Column, Cards),
    length(Cards, Count),
    format(atom(Line), '~a: ~d', [Column, Count]),
    kiban_status_counts(Rest, Lines).

kiban_init_report(Repo, Force, Report) :-
    absolute_file_name(Repo, Dir, [file_type(directory)]),
    format(atom(StateDir), '~w/.zara/kiban', [Dir]),
    format(atom(BoardPath), '~w/board.pl', [StateDir]),
    (   exists_file(BoardPath), Force \== true
    ->  format(string(Report), "kiban board exists: ~w", [BoardPath])
    ;   make_directory_path(StateDir),
        kiban_write_skeleton(BoardPath),
        format(string(Report), "kiban board initialized: ~w", [BoardPath]) ).

kiban_write_skeleton(BoardPath) :-
    file_directory_name(BoardPath, Dir),
    format(atom(Tmp), '~w/board.pl.tmp', [Dir]),
    setup_call_cleanup(
        open(Tmp, write, Stream, [encoding(utf8)]),
        (   format(Stream, '% GENERATED skeleton — replace/extend with authored kiban facts.~n', []),
            format(Stream, ':- dynamic(kiban_card/4).~n', []),
            format(Stream, ':- dynamic(kiban_move/5).~n', []),
            kiban_skeleton_terms(Terms),
            forall(member(Term, Terms), format(Stream, '~q.~n', [Term])) ),
        close(Stream)),
    rename_file(Tmp, BoardPath).

% Self-contained skeleton (deliberately not the authored board's copy): the
% skill must initialize a checkout that has no board yet.
kiban_skeleton_terms([
    kiban_board(kiban_bsq, 'Bug Squash Run', 'https://git.starintel.actor/nsaspy/zara/projects/1'),
    kiban_column(kiban_bsq, triage, 'Triage'),
    kiban_column(kiban_bsq, update, 'update issues'),
    kiban_column(kiban_bsq, p0, 'P0 backlog'),
    kiban_column(kiban_bsq, p1, 'P1 backlog'),
    kiban_column(kiban_bsq, p2, 'P2 backlog'),
    kiban_column(kiban_bsq, working, 'Working on now'),
    kiban_column(kiban_bsq, validate, 'validate'),
    kiban_column(kiban_bsq, finished, 'Finished'),
    kiban_column_order([triage, update, p0, p1, p2, working, validate, finished])
]).
