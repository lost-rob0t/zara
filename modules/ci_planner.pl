:- module(ci_planner, [
    ci_plan/2,
    ci_plan_from_file/2,
    path_domain/2
]).
% Pure CI gate planning over the kb_ci_policy facts (run 497 contract).
%
% ci_plan(+ChangedPaths, -Rows)
%   ChangedPaths  list of path atoms (one git path per change, deletions
%                 included; classification is shape-based)
%   Rows          [row(fast_gates,B), row(prolog_gates,B),
%                 row(python_suite,B), row(security_scripts,B)] in that
%                 fixed order; the ci.yml plan job projects these rows
%                 verbatim into job outputs.
%
% ci_plan_from_file(+File, -Rows) reads one path per line and plans it.
%
% Fail-closed: an empty change set, or any path that matches no policy
% fact (unknown), requires every gate. All predicates are pure: no
% assert/retract, no I/O beyond reading the paths file, deterministic
% clause order with cuts at the classification points.

:- use_module('../kb/ci_policy').
:- use_module(library(readutil)).

all_gates([fast_gates, prolog_gates, python_suite, security_scripts]).

ci_plan([], Rows) :-
    !,
    all_gates(Gates),
    gate_rows(Gates, Rows).
ci_plan(Paths, Rows) :-
    maplist(path_domain, Paths, Domains),
    required_gates(Domains, Gates),
    gate_rows(Gates, Rows).

required_gates(Domains, Gates) :-
    member(unknown, Domains),
    !,
    all_gates(Gates).
required_gates(Domains, Gates) :-
    (   setof(Gate, Domain^(member(Domain, Domains), ci_gate(Domain, Gate)), Found)
    ->  Gates = Found
    ;   Gates = []
    ).

gate_rows(Required, [row(fast_gates,B1), row(prolog_gates,B2),
                     row(python_suite,B3), row(security_scripts,B4)]) :-
    row_value(fast_gates, Required, B1),
    row_value(prolog_gates, Required, B2),
    row_value(python_suite, Required, B3),
    row_value(security_scripts, Required, B4).

row_value(Gate, Required, true) :-
    member(Gate, Required),
    !.
row_value(_, _, false).

% path_domain(+Path, -Domain): exact file, then prefix, then extension,
% else unknown. Clause order is the precedence; the cut keeps it total.
path_domain(Path, Domain) :-
    ci_domain_file(Path, Domain),
    !.
path_domain(Path, Domain) :-
    ci_domain_prefix(Prefix, Domain),
    atom_concat(Prefix, _, Path),
    !.
path_domain(Path, Domain) :-
    ci_domain_ext(Ext, Domain),
    atom_concat(_, Ext, Path),
    !.
path_domain(_, unknown).

ci_plan_from_file(File, Rows) :-
    setup_call_cleanup(
        open(File, read, Stream),
        read_paths(Stream, Paths),
        close(Stream)
    ),
    ci_plan(Paths, Rows).

read_paths(Stream, Paths) :-
    read_line_to_string(Stream, Line),
    (   Line == end_of_file
    ->  Paths = []
    ;   Line == ""
    ->  read_paths(Stream, Paths)
    ;   atom_string(Path, Line),
        Paths = [Path | Rest],
        read_paths(Stream, Rest)
    ).
