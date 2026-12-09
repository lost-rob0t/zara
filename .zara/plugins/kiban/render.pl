#!/usr/bin/env swipl
% kiban board renderer — deterministic markdown view of the internal board.
%
% Consults the kiban plugin state (<repo>/.zara/kiban/issues.pl and
% board.pl) and prints the committed board view to stdout:
%
%     swipl .zara/plugins/kiban/render.pl > .zara/kiban/BOARD.md
%
% Byte-deterministic: no wall-clock input anywhere, the only stamp is the
% issues_synced/4 provenance fact from the generated mirror.

:- initialization(main, main).

% Derive the repository root from this script's own location:
% <root>/.zara/plugins/kiban/render.pl -> <root>.
:- prolog_load_context(source, Src),
   file_directory_name(Src, PluginDir),
   file_directory_name(PluginDir, PluginsDir),
   file_directory_name(PluginsDir, ZaraDir),
   file_directory_name(ZaraDir, Root),
   assertz(kiban_repo_root(Root)).

main :-
    kiban_repo_root(Root),
    format(atom(IssuesPath), '~w/.zara/kiban/issues.pl', [Root]),
    format(atom(BoardPath), '~w/.zara/kiban/board.pl', [Root]),
    maplist(kiban_consult, [IssuesPath, BoardPath]),
    render_board.

kiban_consult(Path) :-
    exists_file(Path),
    !,
    catch(consult(Path), Error,
          (   print_message(error, Error),
              format(current_error, 'kiban_render: cannot consult ~w~n', [Path]),
              halt(2) )).
kiban_consult(Path) :-
    format(current_error,
           'kiban_render: kiban state missing at ~w — run .zara/plugins/kiban/init.pl and import_issues.py~n',
           [Path]),
    halt(2).

render_board :-
    set_stream(current_output, encoding(utf8)),
    render_header,
    render_next,
    kiban_column_order(Columns),
    forall(member(Column, Columns), render_column(Column)),
    render_summary.

render_header :-
    issues_synced(Source, Repo, Stamp, Total),
    findall(I, forgejo_issue(I, open, _, _), OpenIssues),
    length(OpenIssues, OpenCount),
    ClosedCount is Total - OpenCount,
    kiban_board(_, _, RemoteUrl),
    format('# kiban — Bug Squash Run (internal)~n~n'),
    format('canonical: `.zara/kiban/board.pl` · mirror: `.zara/kiban/issues.pl` · view: `.zara/kiban/BOARD.md`~n'),
    format('remote: ~a is a stale mirror (Forgejo 17 has no project API) — this board is authoritative.~n', [RemoteUrl]),
    format('synced: ~a ~a ~a — ~d issues (~d open, ~d closed)~n~n',
           [Source, Repo, Stamp, Total, OpenCount, ClosedCount]).

render_next :-
    kiban_select_next(Issue),
    Issue \== none,
    !,
    kiban_pick(Issue, Column, Rank, Title, BugMark, Reason),
    format('Next (bug-first): #~d — ~a [~a, rank ~d~a]~n', [Issue, Title, Column, Rank, BugMark]),
    format('> ~a~n~n', [Reason]).
render_next :-
    format('Next (bug-first): (backlog empty)~n~n').

kiban_pick(Issue, Column, Rank, Title, BugMark, Reason) :-
    kiban_current_card(Issue, Column, Rank, Reason0),
    kiban_title(Issue, Title0),
    (   kiban_is_bug(Issue) -> BugMark = ', bug' ; BugMark = '' ),
    kiban_md_escape(Title0, Title),
    kiban_md_escape(Reason0, Reason).

kiban_title(Issue, Title) :-
    (   catch(forgejo_issue(Issue, _, Title0, _), _, fail) -> true
    ;   Title0 = '(unmirrored)' ),
    kiban_md_escape(Title0, Title).

render_column(Column) :-
    kiban_column(_, Column, Label),
    format('## ~a (`~a`)~n~n', [Label, Column]),
    format('| # | issue | title | bug | reason |~n'),
    format('|---|-------|-------|-----|--------|~n'),
    kiban_order(Column, Issues),
    forall(member(Issue, Issues), render_card_row(Column, Issue)),
    nl.

render_card_row(Column, Issue) :-
    kiban_current_card(Issue, Column, Rank, Reason0),
    kiban_title(Issue, Title),
    (   kiban_is_bug(Issue) -> BugMark = 'bug' ; BugMark = '-' ),
    kiban_md_escape(Reason0, Reason),
    format('| ~d | #~d | ~a | ~a | ~a |~n', [Rank, Issue, Title, BugMark, Reason]).

render_summary :-
    format('## summary~n~n'),
    format('| column | cards |~n'),
    format('|--------|-------|~n'),
    kiban_column_order(Columns),
    forall(member(Column, Columns),
           (   kiban_order(Column, Cards),
               length(Cards, Count),
               format('| ~a | ~d |~n', [Column, Count]) )),
    nl,
    format('selection: resume `working` head, else first open bug (p0<p1<p2<triage), else tier heads.~n').

% Markdown cell safety: pipes would break the table; newlines would break
% the row. Escape pipes and flatten newlines deterministically.
kiban_md_escape(Text, Escaped) :-
    atom_string(Text, String0),
    split_string(String0, "\n", "", LineParts),
    atomic_list_concat(LineParts, " ", String1),
    (   sub_string(String1, _, _, _, "|")
    ->  split_string(String1, "|", "", PipeParts),
        atomic_list_concat(PipeParts, "\\|", String2)
    ;   String1 = String2 ),
    atom_string(Escaped, String2).
