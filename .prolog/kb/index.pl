%% Durable project KB loader: consult this file to load the whole KB.
%% Runtime run journals live under .prolog/runs/ and are never indexed.

:- consult('slice_contract.pl').          % MACHINE-SPIRIT/2 work ledger
:- consult('intent_routing.pl').         % deterministic intent routing
:- consult('verification_practice.pl').  % battery drift + verify tooling
