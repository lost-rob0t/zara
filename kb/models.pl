% ======================================================================
% FILE: kb/models.pl
% ======================================================================
% Multi-provider model catalog (issue #432, epic #396 slice 1).
%
% Single Prolog-owned authority for provider model knowledge, loaded
% alongside kb/config.pl by main.pl. Python and UI layers register
% fetched models at runtime through the validated mutation API; nothing
% here participates in default model resolution yet (the five hardcoded
% sites stay authoritative for defaults until later slices consume this
% catalog).
%
% Catalog rows:
%   model_entry(ProviderKind, ModelId, Tags) - the catalog row; Tags is a
%     canonical (sorted, duplicate-free) list from the origin vocabulary
%     preset | default | fallback | android | bench.
%   model_provider(ModelId, ProviderKind) - flat lookup projection; kept
%     consistent with model_entry/3 by registration and unregistration.
%     A model id may exist under several provider kinds.
%
% Registering a model again with the same tags is a no-op; different
% tags replace the single canonical row in place. Empty tag lists are
% valid (a fetched model may carry no origin tags yet).
%
% Provider kinds are seeded and extensible at runtime through the
% validated provider_kind_register/1; known_provider_kind/1 is the read
% surface. Kind terms are atoms; model ids accept an atom or a string
% and are stored canonically as atoms.

:- module(kb_models,
    [
        model_provider/2,           % ModelId, ProviderKind (flat lookup)
        model_entry/3,              % ProviderKind, ModelId, Tags (catalog row)
        known_provider_kind/1,
        model_register/3,           % ProviderKind, ModelId, Tags
        model_register/2,           % ProviderKind, ModelId (default tags)
        model_unregister/2,         % ProviderKind, ModelId
        model_models/2,             % ProviderKind, SortedIds
        provider_kind_register/1
    ]).

:- dynamic(model_provider/2).
:- dynamic(model_entry/3).
:- dynamic(provider_kind/1).

% --- Provider kinds ------------------------------------------------------------

provider_kind(ollama).
provider_kind(openai).
provider_kind(anthropic).
provider_kind(openrouter).
provider_kind(z_ai_coding_plan).

known_provider_kind(Kind) :-
    provider_kind(Kind).

% --- Seed catalog ---------------------------------------------------------------
% Origin-tagged mirrors of the hardcoded presets and fallbacks: preset
% (desktop _MODEL_PRESETS rows), default (provider's first preset or the
% construction default), fallback (construction/standalone fallback
% models), android (Android-local preset mirror; Android stays
% authoritative for Android presets).

model_entry(ollama, 'llama3.2:latest', [default, preset]).
model_entry(ollama, llama3, [fallback, preset]).
model_entry(ollama, mistral, [preset]).

model_entry(openai, 'gpt-4', [fallback, preset]).
model_entry(openai, 'gpt-4o', [preset]).
model_entry(openai, 'gpt-4o-mini', [fallback, preset]).
model_entry(openai, 'glm-4.6', [preset]).

model_entry(anthropic, 'claude-sonnet-4-20250514', [default, fallback, preset]).
model_entry(anthropic, 'claude-3-5-sonnet-20241022', [fallback, preset]).
model_entry(anthropic, 'claude-opus-4-5-20251101', [preset]).

model_entry(openrouter, 'anthropic/claude-sonnet-4.5', [default, preset]).
model_entry(openrouter, 'openai/gpt-4o-mini', [preset]).
model_entry(openrouter, 'z-ai/glm-4.6', [preset]).
model_entry(openrouter, 'deepseek/deepseek-chat', [preset]).
model_entry(openrouter, 'openrouter/free', [fallback]).

model_entry(z_ai_coding_plan, 'glm-4.6', [android, default]).

model_provider('llama3.2:latest', ollama).
model_provider(llama3, ollama).
model_provider(mistral, ollama).
model_provider('gpt-4', openai).
model_provider('gpt-4o', openai).
model_provider('gpt-4o-mini', openai).
model_provider('glm-4.6', openai).
model_provider('claude-sonnet-4-20250514', anthropic).
model_provider('claude-3-5-sonnet-20241022', anthropic).
model_provider('claude-opus-4-5-20251101', anthropic).
model_provider('anthropic/claude-sonnet-4.5', openrouter).
model_provider('openai/gpt-4o-mini', openrouter).
model_provider('z-ai/glm-4.6', openrouter).
model_provider('deepseek/deepseek-chat', openrouter).
model_provider('openrouter/free', openrouter).
model_provider('glm-4.6', z_ai_coding_plan).

% --- Validated mutation API ------------------------------------------------------
% Fail closed: every rejection throws a closed-vocabulary domain error
% before any catalog fact is touched, so invalid input never mutates the
% catalog.

known_model_tag(preset).
known_model_tag(default).
known_model_tag(fallback).
known_model_tag(android).
known_model_tag(bench).

model_register(ProviderKind, ModelId, Tags) :-
    require_provider_kind(ProviderKind),
    require_model_id(ModelId),
    require_tags(Tags),
    normalize_model_id(ModelId, Id),
    sort(Tags, CanonicalTags),
    (   model_entry(ProviderKind, Id, CanonicalTags)
    ->  true
    ;   retractall(model_entry(ProviderKind, Id, _)),
        assertz(model_entry(ProviderKind, Id, CanonicalTags)),
        (   model_provider(Id, ProviderKind)
        ->  true
        ;   assertz(model_provider(Id, ProviderKind))
        )
    ).

model_register(ProviderKind, ModelId) :-
    model_register(ProviderKind, ModelId, [preset]).

model_unregister(ProviderKind, ModelId) :-
    require_provider_kind(ProviderKind),
    require_model_id(ModelId),
    normalize_model_id(ModelId, Id),
    model_entry(ProviderKind, Id, _),
    retractall(model_entry(ProviderKind, Id, _)),
    retractall(model_provider(Id, ProviderKind)).

model_models(ProviderKind, Models) :-
    findall(Id, model_entry(ProviderKind, Id, _), Ids),
    sort(Ids, Models).

provider_kind_register(Kind) :-
    require_provider_kind_name(Kind),
    (   provider_kind(Kind)
    ->  true
    ;   assertz(provider_kind(Kind))
    ).

% --- Validation helpers ---------------------------------------------------------

require_provider_kind(Kind) :-
    (   atom(Kind),
        provider_kind(Kind)
    ->  true
    ;   throw(error(domain_error(kb_models_provider_kind, Kind), _))
    ).

require_model_id(ModelId) :-
    (   model_id_valid(ModelId)
    ->  true
    ;   throw(error(domain_error(kb_models_model_id, ModelId), _))
    ).

require_tags(Tags) :-
    (   is_list(Tags)
    ->  (   member(Tag, Tags),
            (   \+ atom(Tag)
            ;   \+ known_model_tag(Tag)
            )
        ->  throw(error(domain_error(kb_models_tag, Tag), _))
        ;   true
        )
    ;   throw(error(domain_error(kb_models_tags, Tags), _))
    ).

require_provider_kind_name(Kind) :-
    (   atom(Kind),
        text_atom_valid(Kind)
    ->  true
    ;   throw(error(domain_error(kb_models_provider_kind, Kind), _))
    ).

model_id_valid(ModelId) :-
    (   atom(ModelId)
    ->  text_atom_valid(ModelId)
    ;   string(ModelId),
        atom_string(Atom, ModelId),
        text_atom_valid(Atom)
    ).

text_atom_valid(Atom) :-
    atom(Atom),
    atom_length(Atom, Length),
    Length > 0,
    Length =< 128,
    atom_codes(Atom, Codes),
    forall(member(Code, Codes), id_char_code(Code)).

id_char_code(Code) :-
    Code >= 33,
    Code =\= 127.

normalize_model_id(Id, Atom) :-
    atom(Id),
    Atom = Id.
normalize_model_id(Id, Atom) :-
    string(Id),
    atom_string(Atom, Id).
