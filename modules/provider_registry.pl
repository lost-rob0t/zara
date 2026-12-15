:- module(provider_registry,
     [
         resolved_provider/2,
         resolved_provider_model/2,
         resolved_provider_endpoint/2,
         resolved_provider_models_allowlist/2
     ]).

%% Generic provider registry resolution (issue #621 slice 1).
%
% kb_config owns the facts; this module owns the lookup convention.
% Resolution is first clause wins over kb_config:provider/2 (and friends),
% with a legacy projection shim for the llm family while
% llm_provider/1/llm_model/1/llm_endpoint/1 remain authoritative in the
% packaged defaults and in existing operator configs. The shim is pure
% query-time projection: it asserts nothing, so it is idempotent under
% reconsult and load-order safe by construction.
%
% Family is a plain atom (llm, image, tts, stt, search, embeddings, ...);
% the fact surface wraps it as family(Family). Unknown families fail
% cleanly.

%% resolved_provider(+Family, ?Id) is semidet.
%
%  Active provider id for Family: exactly the first generic clause wins.
%  A generic provider(family(Family), id(Id)) fact always beats the
%  legacy projection; a query bound to a non-active id fails.
resolved_provider(Family, Id) :-
    kb_config:provider(family(Family), id(Candidate)), !,
    Id = Candidate.
resolved_provider(llm, Id) :-
    kb_config:llm_provider(Candidate), !,
    Id = Candidate.

%% resolved_provider_model(+Family, ?Model) is semidet.
resolved_provider_model(Family, Model) :-
    kb_config:provider_model(family(Family), Candidate), !,
    Model = Candidate.
resolved_provider_model(llm, Model) :-
    kb_config:llm_model(Candidate), !,
    Model = Candidate.

%% resolved_provider_endpoint(+Family, ?Endpoint) is semidet.
resolved_provider_endpoint(Family, Endpoint) :-
    kb_config:provider_endpoint(family(Family), Candidate), !,
    Endpoint = Candidate.
resolved_provider_endpoint(llm, Endpoint) :-
    kb_config:llm_endpoint(Candidate), !,
    Endpoint = Candidate.

%% resolved_provider_models_allowlist(+Family, ?Models) is semidet.
resolved_provider_models_allowlist(Family, Models) :-
    kb_config:provider_models_allowlist(family(Family), Models), !.
