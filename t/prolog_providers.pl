:- begin_tests(provider_registry).

:- use_module('../kb/config').
:- use_module('../modules/config_loader').
:- use_module('../modules/provider_registry').

write_config(Path, Text) :-
    setup_call_cleanup(open(Path, write, Stream), write(Stream, Text), close(Stream)).

remove_config(Path) :-
    ( exists_file(Path) -> delete_file(Path) ; true ).

:- prolog_load_context(directory, LoadDir),
   directory_file_path(LoadDir, '../kb/config.pl', PackagedConfigPath),
   assertz(packaged_config_path(PackagedConfigPath)).

%% reset_provider_registry is det.
%
%  Restore the deterministic packaged-default state: retract every
%  registry and legacy provider clause (including loader-asserted user
%  facts and test-asserted clauses), forget the loader's loaded_clause/1
%  bookkeeping (otherwise dangling refs make the next reload silently
%  fail in replace_user_config/1), then re-consult kb/config.pl so the
%  packaged defaults are back.
reset_provider_registry :-
    retractall(kb_config:provider(_, _)),
    retractall(kb_config:provider_model(_, _)),
    retractall(kb_config:provider_endpoint(_, _)),
    retractall(kb_config:provider_models_allowlist(_, _)),
    retractall(kb_config:provider_secret(_, _)),
    retractall(kb_config:llm_provider(_)),
    retractall(kb_config:llm_model(_)),
    retractall(kb_config:llm_endpoint(_)),
    retractall(config_loader:loaded_clause(_)),
    packaged_config_path(Path),
    consult(Path).

test(packaged_generic_defaults_resolve) :-
    provider_registry:resolved_provider(image, gpt),
    provider_registry:resolved_provider(tts, llamacpp),
    provider_registry:resolved_provider(stt, 'faster-whisper'),
    provider_registry:resolved_provider(search, brave).

test(packaged_llm_default_resolves_through_legacy_shim) :-
    provider_registry:resolved_provider(llm, ollama).

test(embeddings_has_no_packaged_default_and_fails_cleanly) :-
    \+ provider_registry:resolved_provider(embeddings, _).

test(resolved_provider_first_clause_wins,
     [setup(reset_provider_registry), cleanup(reset_provider_registry)]) :-
    assertz(kb_config:provider(family(embeddings), id(openai))),
    assertz(kb_config:provider(family(embeddings), id(ollama))),
    provider_registry:resolved_provider(embeddings, openai),
    \+ provider_registry:resolved_provider(embeddings, ollama).

test(generic_fact_wins_over_legacy_llm_clause,
     [setup(reset_provider_registry), cleanup(reset_provider_registry)]) :-
    assertz(kb_config:provider(family(llm), id(anthropic))),
    assertz(kb_config:llm_provider(openrouter)),
    provider_registry:resolved_provider(llm, anthropic).

test(operator_generic_override_beats_packaged_default) :-
    config_loader:user_config_path(Path),
    config_loader:user_local_config_path(LocalPath),
    remove_config(LocalPath),
    write_config(Path, 'provider(family(image), id(nanogpt)).\n'),
    config_loader:reload_user_config,
    provider_registry:resolved_provider(image, nanogpt),
    findall(Id, kb_config:provider(family(image), id(Id)), Ids),
    Ids = [nanogpt, gpt].

test(local_overlay_beats_base_config_for_generic_facts) :-
    config_loader:user_config_path(BasePath),
    config_loader:user_local_config_path(LocalPath),
    write_config(BasePath, 'provider(family(image), id(gpt)).\n'),
    write_config(LocalPath, 'provider(family(image), id(glm)).\n'),
    config_loader:reload_user_config,
    provider_registry:resolved_provider(image, glm).

test(legacy_only_config_projects_onto_generic_surface) :-
    config_loader:user_config_path(Path),
    atomics_to_string([
        'llm_provider(openai).',
        'llm_model("gpt-4o-mini").',
        'llm_endpoint("https://llm.example.test").'
    ], '\n', Config),
    write_config(Path, Config),
    config_loader:reload_user_config,
    provider_registry:resolved_provider(llm, openai),
    provider_registry:resolved_provider_model(llm, "gpt-4o-mini"),
    provider_registry:resolved_provider_endpoint(llm, "https://llm.example.test"),
    once(kb_config:llm_provider(openai)).

test(mixed_legacy_and_generic_config_prefers_generic) :-
    config_loader:user_config_path(Path),
    atomics_to_string([
        'llm_provider(openrouter).',
        'provider(family(llm), id(anthropic)).'
    ], '\n', Config),
    write_config(Path, Config),
    config_loader:reload_user_config,
    provider_registry:resolved_provider(llm, anthropic),
    once(kb_config:llm_provider(openrouter)),
    \+ kb_config:provider(family(llm), id(openrouter)).

test(shim_is_idempotent_under_repeated_reload) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'llm_provider(openai).\n'),
    config_loader:reload_user_config,
    provider_registry:resolved_provider(llm, openai),
    config_loader:reload_user_config,
    provider_registry:resolved_provider(llm, openai),
    findall(Id, kb_config:llm_provider(Id), Ids),
    Ids = [openai, ollama].

test(unknown_family_fails_cleanly_not_exceptionally) :-
    \+ catch(provider_registry:resolved_provider(nosuchfamily, _), _, true),
    \+ catch(provider_registry:resolved_provider_model(nosuchfamily, _), _, true),
    \+ catch(provider_registry:resolved_provider_endpoint(nosuchfamily, _), _, true),
    \+ catch(provider_registry:resolved_provider_models_allowlist(nosuchfamily, _), _, true).

test(unknown_family_user_override_is_loader_accepted) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider(family(graph), id(local)).\n'),
    config_loader:reload_user_config,
    provider_registry:resolved_provider(graph, local).

test(full_generic_surface_is_loader_accepted) :-
    config_loader:user_config_path(Path),
    config_loader:user_local_config_path(LocalPath),
    remove_config(LocalPath),
    atomics_to_string([
        'provider(family(image), id(nanogpt)).',
        'provider_model(family(image), "nanogpt-image").',
        'provider_endpoint(family(image), "https://nanogpt.example.test/v1").',
        'provider_models_allowlist(family(image), ["nanogpt-image", "nanogpt-hd"]).'
    ], '\n', Config),
    write_config(Path, Config),
    config_loader:reload_user_config,
    provider_registry:resolved_provider(image, nanogpt),
    provider_registry:resolved_provider_model(image, "nanogpt-image"),
    provider_registry:resolved_provider_endpoint(image, "https://nanogpt.example.test/v1"),
    provider_registry:resolved_provider_models_allowlist(
        image, ["nanogpt-image", "nanogpt-hd"]).

test(generic_model_endpoint_allowlist_first_clause_wins,
     [setup(reset_provider_registry), cleanup(reset_provider_registry)]) :-
    assertz(kb_config:provider_model(family(image), "first-image")),
    assertz(kb_config:provider_model(family(image), "second-image")),
    assertz(kb_config:provider_endpoint(family(image), "https://first.example.test")),
    assertz(kb_config:provider_endpoint(family(image), "https://second.example.test")),
    assertz(kb_config:provider_models_allowlist(family(image), ["first-image"])),
    provider_registry:resolved_provider_model(image, "first-image"),
    provider_registry:resolved_provider_endpoint(image, "https://first.example.test"),
    provider_registry:resolved_provider_models_allowlist(image, ["first-image"]).

test(quoted_hyphenated_provider_id_is_accepted) :-
    config_loader:user_config_path(Path),
    config_loader:user_local_config_path(LocalPath),
    remove_config(LocalPath),
    write_config(Path, 'provider(family(stt), id(\'whisper-cpp\')).\n'),
    config_loader:reload_user_config,
    provider_registry:resolved_provider(stt, 'whisper-cpp').

test(string_family_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider(family("image"), id(gpt)).\n'),
    config_loader:reload_user_config.

test(unbound_family_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider(family(Image), id(gpt)).\n'),
    config_loader:reload_user_config.

test(empty_provider_id_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider(family(image), id("")).\n'),
    config_loader:reload_user_config.

test(empty_provider_model_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_model(family(image), "").\n'),
    config_loader:reload_user_config.

test(non_http_provider_endpoint_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_endpoint(family(image), "ftp://image.example.test").\n'),
    config_loader:reload_user_config.

test(non_list_allowlist_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_models_allowlist(family(image), gpt_image).\n'),
    config_loader:reload_user_config.

%% ---- Provider secret resolution (issue #621 slice 2) ----

test(provider_secret_key_fact_beats_env_fact,
     [setup(reset_provider_registry), cleanup(reset_provider_registry)]) :-
    assertz(kb_config:provider_secret(family(image), key('sk-key-literal'))),
    assertz(kb_config:provider_secret(family(image), env('IMAGE_API_KEY'))),
    provider_registry:resolved_provider_secret(image, key, 'sk-key-literal'),
    %% Strict shadowing: with a key fact present, an env-shape query
    %% fails cleanly instead of surfacing the shadowed env fact.
    \+ provider_registry:resolved_provider_secret(image, env, _).

test(provider_secret_env_fact_used_when_no_key_fact,
     [setup(reset_provider_registry), cleanup(reset_provider_registry)]) :-
    assertz(kb_config:provider_secret(family(image), env('IMAGE_API_KEY'))),
    provider_registry:resolved_provider_secret(image, env, 'IMAGE_API_KEY').

test(provider_secret_first_key_clause_wins,
     [setup(reset_provider_registry), cleanup(reset_provider_registry)]) :-
    assertz(kb_config:provider_secret(family(image), key('sk-first'))),
    assertz(kb_config:provider_secret(family(image), key('sk-second'))),
    provider_registry:resolved_provider_secret(image, key, 'sk-first'),
    \+ provider_registry:resolved_provider_secret(image, key, 'sk-second').

test(provider_secret_unknown_family_fails_cleanly) :-
    \+ catch(provider_registry:resolved_provider_secret(nosuchfamily, _, _), _, true).

test(provider_secret_surface_is_loader_accepted) :-
    config_loader:user_config_path(Path),
    config_loader:user_local_config_path(LocalPath),
    remove_config(LocalPath),
    atomics_to_string([
        'provider_secret(family(image), key(\'sk-image-literal\')).',
        'provider_secret(family(search), env(\'BRAVE_API_KEY\')).'
    ], '\n', Config),
    write_config(Path, Config),
    config_loader:reload_user_config,
    provider_registry:resolved_provider_secret(image, key, 'sk-image-literal'),
    provider_registry:resolved_provider_secret(search, env, 'BRAVE_API_KEY').

test(provider_secret_string_key_value_is_accepted) :-
    config_loader:user_config_path(Path),
    config_loader:user_local_config_path(LocalPath),
    remove_config(LocalPath),
    write_config(Path, 'provider_secret(family(image), key("sk-string-literal")).\n'),
    config_loader:reload_user_config,
    provider_registry:resolved_provider_secret(image, key, "sk-string-literal").

test(provider_secret_reload_is_idempotent) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_secret(family(image), env(\'IMAGE_API_KEY\')).\n'),
    config_loader:reload_user_config,
    provider_registry:resolved_provider_secret(image, env, 'IMAGE_API_KEY'),
    config_loader:reload_user_config,
    provider_registry:resolved_provider_secret(image, env, 'IMAGE_API_KEY'),
    findall(B, kb_config:provider_secret(family(image), B), Bindings),
    Bindings = [env('IMAGE_API_KEY')].

%% ---- Provider secret censored placeholder (issue #621 slice 2b) ----

test(provider_secret_censored_fact_resolves_with_ref,
     [setup(reset_provider_registry), cleanup(reset_provider_registry)]) :-
    assertz(kb_config:provider_secret(family(image),
                                      censored('keystore:provider:image'))),
    provider_registry:resolved_provider_secret(image, censored,
                                               'keystore:provider:image').

test(provider_secret_censored_fact_shadows_env_fact,
     [setup(reset_provider_registry), cleanup(reset_provider_registry)]) :-
    assertz(kb_config:provider_secret(family(image), env('IMAGE_API_KEY'))),
    assertz(kb_config:provider_secret(family(image),
                                      censored('keystore:provider:image'))),
    provider_registry:resolved_provider_secret(image, censored,
                                               'keystore:provider:image'),
    %% Strict shadowing: the censored ghost of a key fact keeps the key
    %% precedence, so an env-shape query fails cleanly.
    \+ provider_registry:resolved_provider_secret(image, env, _).

test(provider_secret_key_fact_beats_censored_fact,
     [setup(reset_provider_registry), cleanup(reset_provider_registry)]) :-
    assertz(kb_config:provider_secret(family(image),
                                      censored('keystore:provider:image'))),
    assertz(kb_config:provider_secret(family(image), key('sk-fresh'))),
    provider_registry:resolved_provider_secret(image, key, 'sk-fresh'),
    \+ provider_registry:resolved_provider_secret(image, censored, _).

test(provider_secret_censored_fact_is_loader_accepted) :-
    config_loader:user_config_path(Path),
    config_loader:user_local_config_path(LocalPath),
    remove_config(LocalPath),
    write_config(Path,
                 'provider_secret(family(image), censored(\'keystore:provider:image\')).\n'),
    config_loader:reload_user_config,
    provider_registry:resolved_provider_secret(image, censored,
                                               'keystore:provider:image').

test(empty_provider_secret_key_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_secret(family(image), key("")).\n'),
    config_loader:reload_user_config.

test(non_text_provider_secret_key_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_secret(family(image), key(12345)).\n'),
    config_loader:reload_user_config.

test(string_family_for_provider_secret_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_secret(family("image"), key("k")).\n'),
    config_loader:reload_user_config.

test(digit_leading_env_var_name_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_secret(family(image), env(\'9VARS\')).\n'),
    config_loader:reload_user_config.

test(hyphenated_env_var_name_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_secret(family(image), env(\'IMAGE-API-KEY\')).\n'),
    config_loader:reload_user_config.

test(empty_env_var_name_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_secret(family(image), env("")).\n'),
    config_loader:reload_user_config.

test(unknown_provider_secret_binding_shape_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_secret(family(image), gpg(\'provider-image.asc\')).\n'),
    config_loader:reload_user_config.

test(empty_censored_ref_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'provider_secret(family(image), censored("")).\n'),
    config_loader:reload_user_config.

test(oversized_censored_ref_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    format(atom(Ref), "keystore:provider-~w-~w",
           ["image", "oversized-ref-padding-padding-padding-padding-padding"]),
    format(string(Config), "provider_secret(family(image), censored('~w')).~n", [Ref]),
    write_config(Path, Config),
    config_loader:reload_user_config.

%% ---- Loader throw-site secret redaction (issue #621 slice 2b, R10 F1) ----

test(redact_secret_fact_replaces_key_value_keeps_shape) :-
    config_loader:redact_secret_fact(
        provider_secret(family(search), key('plainlowercanary-secret')),
        Safe),
    Safe == provider_secret(family(search), key('<redacted>')).

test(redact_secret_fact_handles_qualified_terms) :-
    config_loader:redact_secret_fact(
        kb_config:provider_secret(family(search), key(skplaincanary)),
        Safe),
    Safe == kb_config:provider_secret(family(search), key('<redacted>')).

test(redact_secret_fact_passes_non_secret_terms_through) :-
    config_loader:redact_secret_fact(llm_provider(openai), Same),
    Same == llm_provider(openai).

test(malformed_secret_fact_throws_redacted_term) :-
    %% A quote-free atom longer than the 4096 bound fails validation and
    %% the thrown domain_error term must carry '<redacted>' where the
    %% literal was: SWI renders the thrown term to stderr and write/1
    %% drops quotes on quote-free atoms, so redaction downstream of the
    %% throw cannot keep up (R10 F1).
    config_loader:user_config_path(Path),
    length(Parts, 300),
    maplist(=(plainlowercanary), Parts),
    atomic_list_concat(Parts, Giant),
    atom_length(Giant, GiantLength),
    assertion(GiantLength > 4096),
    format(string(Config), "provider_secret(family(search), key(~w)).~n", [Giant]),
    write_config(Path, Config),
    ( catch(config_loader:reload_user_config,
           error(domain_error(zarathushtra_user_config_fact, Redacted), _),
           true)
    -> assertion(Redacted == provider_secret(family(search), key('<redacted>')))
    ; assertion(fail)
    ).

:- end_tests(provider_registry).
