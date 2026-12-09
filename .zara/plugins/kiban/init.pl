#!/usr/bin/env swipl
% kiban board bootstrap — idempotent.
%
% Consults <repo>/.zara/kiban/board.pl when present, else seeds it from the
% canonical 8-column skeleton (same terms as the board's kiban_init_into/2),
% then prints exactly one status line:
%
%     swipl .zara/plugins/kiban/init.pl
%     kiban board present: <path> | kiban board initialized: <path>

:- initialization(main, main).

% Derive the repository root from this script's own location:
% <root>/.zara/plugins/kiban/init.pl -> <root>.
:- prolog_load_context(source, Src),
   file_directory_name(Src, PluginDir),
   file_directory_name(PluginDir, PluginsDir),
   file_directory_name(PluginsDir, ZaraDir),
   file_directory_name(ZaraDir, Root),
   assertz(kiban_init_repo_root(Root)).

main :-
    kiban_init_repo_root(Root),
    format(atom(StateDir), '~w/.zara/kiban', [Root]),
    format(atom(BoardPath), '~w/board.pl', [StateDir]),
    (   exists_file(BoardPath)
    ->  consult(BoardPath),
        format('kiban board present: ~w~n', [BoardPath])
    ;   make_directory_path(StateDir),
        kiban_write_skeleton(BoardPath),
        format('kiban board initialized: ~w~n', [BoardPath]) ).

kiban_write_skeleton(BoardPath) :-
    file_directory_name(BoardPath, Dir),
    format(atom(Tmp), '~w/board.pl.tmp', [Dir]),
    kiban_init_skeleton_terms(Terms),
    setup_call_cleanup(
        open(Tmp, write, Stream, [encoding(utf8)]),
        (   format(Stream, '% GENERATED skeleton — replace/extend with authored kiban facts.~n', []),
            format(Stream, ':- dynamic(kiban_card/4).~n', []),
            format(Stream, ':- dynamic(kiban_move/5).~n', []),
            forall(member(Term, Terms), format(Stream, '~q.~n', [Term])) ),
        close(Stream)),
    rename_file(Tmp, BoardPath).

kiban_init_skeleton_terms([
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
