:- begin_tests(prolog_config).

:- use_module('../kb/intents').
:- use_module('../kb/config').
:- use_module('../kb/device_providers').
:- use_module('../kb/android_control').
:- use_module('../modules/config_loader').
:- use_module('../modules/file_skill_resolver').

write_config(Path, Text) :-
    setup_call_cleanup(open(Path, write, Stream), write(Stream, Text), close(Stream)).

remove_config(Path) :-
    ( exists_file(Path) -> delete_file(Path) ; true ).

test(all_supported_overrides_and_reload) :-
    config_loader:user_config_path(Path),
    atomics_to_string([
        'app_mapping(github, ["custom-browser", "--new-window"]).',
        'direct_app(custom_app).',
        'search_engine("https://example.test/?q=~w").',
        'project_name("Mara").',
        'llm_app_name("Mara Android").',
        'dictation_command("custom-dictate").',
        'timer_sound(disabled).',
        'alarm_sound("/tmp/custom-alarm.wav").',
        'llm_provider(openai).',
        'llm_model("custom-model").',
        'llm_endpoint("https://llm.example.test").',
        'file_repository(code, "/tmp/code-repo").',
        'verb_intent(hello, open, 1).'
    ], '\n', Config),
    write_config(Path, Config),
    config_loader:reload_user_config,
    once(kb_device_providers:app_mapping(github, ["custom-browser", "--new-window"])),
    once(kb_device_providers:direct_app(custom_app)),
    once(kb_config:search_engine("https://example.test/?q=~w")),
    once(kb_config:project_name("Mara")),
    once(kb_config:llm_app_name("Mara Android")),
    once(kb_device_providers:dictation_command("custom-dictate")),
    once(kb_device_providers:timer_sound(disabled)),
    once(kb_device_providers:alarm_sound("/tmp/custom-alarm.wav")),
    once(kb_config:llm_provider(openai)),
    once(kb_config:llm_model("custom-model")),
    once(kb_config:llm_endpoint("https://llm.example.test")),
    once(kb_config:file_repository(code, "/tmp/code-repo")),
    once(kb_intents:verb_intent(hello, open, 1)),
    write_config(Path, 'app_mapping(github, "new-browser").\n'),
    config_loader:reload_user_config,
    once(kb_device_providers:app_mapping(github, "new-browser")),
    \+ kb_device_providers:app_mapping(github, ["custom-browser", "--new-window"]),
    findall(Command, kb_device_providers:app_mapping(github, Command), Commands),
    Commands = ["new-browser", "xdg-open https://github.com"].

test(file_skills_resolve_from_kb) :-
    findall(Skill-Tool, file_skill_resolver:resolved_tool(Skill, Tool), Pairs),
    sort(Pairs, Sorted),
    Sorted = [diff-diff_file, list-list_dir, read-read_file, write-write_file],
    file_skill_resolver:tool_for_action(write, write_file),
    \+ file_skill_resolver:tool_for_action(delete, _).

test(relative_file_repository_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'file_repository(code, "relative/path").\n'),
    config_loader:reload_user_config.

test(device_facts_never_land_in_shared_semantic_config) :-
    config_loader:user_config_path(Path),
    write_config(Path,
        'app_mapping(split_app, "split-browser").\ntimer_sound(disabled).\n'),
    config_loader:reload_user_config,
    once(kb_device_providers:app_mapping(split_app, "split-browser")),
    \+ current_predicate(kb_config:app_mapping/2),
    \+ current_predicate(kb_config:timer_sound/1).

test(android_adb_facts_are_device_scope_and_validated) :-
    config_loader:user_config_path(Path),
    atomics_to_string([
        'android_app_package(settings, "com.android.settings").',
        'android_adb_plan(open_settings, [open_app(settings), wait(250), key(home)]).',
        'android_vision_policy(observe_only).'
    ], '\n', Config),
    write_config(Path, Config),
    config_loader:reload_user_config,
    once(kb_android_control:android_app_package(settings, "com.android.settings")),
    once(kb_android_control:android_adb_plan(
        open_settings,
        [open_app(settings), wait(250), key(home)]
    )),
    once(kb_android_control:android_vision_policy(observe_only)),
    \+ current_predicate(kb_config:android_adb_plan/2).

test(unsafe_android_adb_action_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'android_adb_plan(bad, [shell("id")]).\n'),
    config_loader:reload_user_config.

test(invalid_android_package_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'android_app_package(bad, "not a package;id").\n'),
    config_loader:reload_user_config.

test(unsafe_declaration_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, ':- initialization(shell("false")).\n'),
    config_loader:reload_user_config.

test(hyphenated_surface_atom_error_names_quoting_guidance) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'direct_app(torbrowser-launcher).\n'),
    catch(config_loader:reload_user_config, Error, true),
    nonvar(Error),
    Error = error(domain_error(zarathushtra_user_config_fact, _), context(_, Message)),
    atom_string(Message, Text),
    sub_string(Text, _, _, _, "quote"),
    sub_string(Text, _, _, _, "hyphen").

test(unsafe_command_string_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'app_mapping(browser, "safe; touch marker").\n'),
    config_loader:reload_user_config.

test(invalid_sound_setting_is_rejected,
     [ forall(invalid_sound_config(Config)),
       throws(error(domain_error(zarathushtra_user_config_fact, _), _))
     ]) :-
    config_loader:user_config_path(Path),
    write_config(Path, Config),
    config_loader:reload_user_config.

invalid_sound_config('timer_sound(false).\n').
invalid_sound_config('timer_sound("").\n').
invalid_sound_config('timer_sound(["tone.wav"]).\n').
invalid_sound_config('timer_sound("disabled").\n').

test(default_project_identity_is_zara) :-
    once(kb_config:project_name("Zara")),
    once(kb_config:llm_app_name("Zara")).

test(project_identity_overrides_are_supported) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'project_name("Nova").\nllm_app_name("Nova Android").\n'),
    config_loader:reload_user_config,
    kb_config:project_name(Project),
    Project == "Nova",
    kb_config:llm_app_name(App),
    App == "Nova Android".

test(empty_project_identity_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'project_name("").\n'),
    config_loader:reload_user_config.

test(wake_word_override_is_supported) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'wake_word("jarvis").\n'),
    config_loader:reload_user_config,
    once(kb_config:wake_word("jarvis")).

test(empty_wake_word_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'wake_word("").\n'),
    config_loader:reload_user_config.

test(openrouter_provider_override_is_accepted) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'llm_provider(openrouter).\n'),
    config_loader:reload_user_config,
    once(kb_config:llm_provider(openrouter)).

test(unknown_llm_provider_override_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'llm_provider(gpt4all).\n'),
    config_loader:reload_user_config.

test(local_overlay_wins_without_modifying_provisioned_config) :-
    config_loader:user_config_path(BasePath),
    config_loader:user_local_config_path(LocalPath),
    Base = 'search_engine("https://base.example/?q=~w").\n',
    Local = 'search_engine("https://local.example/?q=~w").\n',
    write_config(BasePath, Base),
    write_config(LocalPath, Local),
    config_loader:reload_user_config,
    once(kb_config:search_engine("https://local.example/?q=~w")),
    read_file_to_codes(BasePath, BaseAfter, []),
    atom_codes(Base, BaseAfter).

test(local_overlay_is_not_auto_created) :-
    config_loader:user_config_path(BasePath),
    config_loader:user_local_config_path(LocalPath),
    write_config(BasePath, 'search_engine("https://base-only.example/?q=~w").\n'),
    remove_config(LocalPath),
    config_loader:load_user_config,
    \+ exists_file(LocalPath),
    once(kb_config:search_engine("https://base-only.example/?q=~w")).

test(local_overlay_reload_replaces_old_value_without_duplicates) :-
    config_loader:user_config_path(BasePath),
    config_loader:user_local_config_path(LocalPath),
    write_config(BasePath, 'search_engine("https://base-reload.example/?q=~w").\n'),
    write_config(LocalPath, 'search_engine("https://local-old.example/?q=~w").\n'),
    config_loader:reload_user_config,
    write_config(LocalPath, 'search_engine("https://local-new.example/?q=~w").\n'),
    config_loader:reload_user_config,
    \+ kb_config:search_engine("https://local-old.example/?q=~w"),
    findall(URL, kb_config:search_engine(URL), URLs),
    URLs = ["https://local-new.example/?q=~w",
            "https://base-reload.example/?q=~w",
            "https://search.brave.com/search?q=~w"].

test(invalid_local_overlay_leaves_previous_loaded_state) :-
    config_loader:user_config_path(BasePath),
    config_loader:user_local_config_path(LocalPath),
    write_config(BasePath, 'search_engine("https://base-atomic.example/?q=~w").\n'),
    write_config(LocalPath, 'search_engine("https://local-valid.example/?q=~w").\n'),
    config_loader:reload_user_config,
    write_config(LocalPath, ':- initialization(shell("false")).\n'),
    catch(config_loader:reload_user_config, Error, true),
    nonvar(Error),
    Error = error(domain_error(zarathushtra_user_config_fact, _), _),
    once(kb_config:search_engine("https://local-valid.example/?q=~w")).

test(remote_budget_facts_are_loader_accepted_and_apply_on_startup) :-
    config_loader:user_config_path(Path),
    config_loader:user_local_config_path(LocalPath),
    remove_config(LocalPath),
    write_config(Path,
        'remote_request_timeout_ms(20000).\nremote_turn_wait_ms(90000).\n'),
    config_loader:reload_user_config,
    kb_config:remote_request_timeout_ms(Request),
    Request == 20000,
    kb_config:remote_turn_wait_ms(Turn),
    Turn == 90000,
    findall(Value, kb_config:remote_request_timeout_ms(Value), RequestValues),
    RequestValues = [20000, 15000].

test(fact_kind_registry_is_declared) :-
    \+ \+ config_loader:user_config_fact_kind(_, _, _, _, _).

test(registry_conformance_every_declared_fact_is_loader_accepted) :-
    forall(config_loader:user_config_fact_kind(Kind, Module, Sample, _, _),
           ( config_loader:validate_user_fact(Sample, Module, Fact),
             Fact == Sample )).

test(registry_conformance_server_scope_accepts_only_semantic_modules) :-
    forall(config_loader:user_config_fact_kind(_, Module, Sample, _, _),
           ( config_loader:validate_server_user_fact(Sample, Module, Fact)
           -> memberchk(Module, [kb_config, kb_intents]),
              Fact == Sample
           ;  \+ memberchk(Module, [kb_config, kb_intents])
           )).

test(registry_kb_config_facts_are_declared_dynamic) :-
    forall(config_loader:user_config_fact_kind(_, kb_config, Sample, _, _),
           ( functor(Sample, Name, Arity),
             current_predicate(kb_config:Name/Arity),
             functor(Head, Name, Arity),
             predicate_property(kb_config:Head, dynamic) )).

test(budget_kind_and_predicate_agree_with_kb_config_declarations) :-
    config_loader:user_config_fact_kind(remote_request_timeout, kb_config, Sample, _, _),
    Sample == remote_request_timeout_ms(15000),
    config_loader:user_config_fact_kind(remote_turn_wait, kb_config, TurnSample, _, _),
    TurnSample == remote_turn_wait_ms(60000).

test(below_range_request_budget_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'remote_request_timeout_ms(999).\n'),
    config_loader:reload_user_config.

test(above_range_request_budget_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'remote_request_timeout_ms(600001).\n'),
    config_loader:reload_user_config.

test(above_range_turn_budget_is_rejected,
     [throws(error(domain_error(zarathushtra_user_config_fact, _), _))]) :-
    config_loader:user_config_path(Path),
    write_config(Path, 'remote_turn_wait_ms(3600001).\n'),
    config_loader:reload_user_config.

test(non_integer_budget_is_rejected,
     [forall(non_integer_budget_config(Config)),
      throws(error(domain_error(zarathushtra_user_config_fact, _), _))
     ]) :-
    config_loader:user_config_path(Path),
    write_config(Path, Config),
    config_loader:reload_user_config.

non_integer_budget_config('remote_request_timeout_ms("15000").\n').
non_integer_budget_config('remote_turn_wait_ms(true).\n').

test(server_rejects_device_fact_from_local_overlay,
     [throws(error(domain_error(zarathushtra_server_config_fact, _), _))]) :-
    config_loader:user_config_path(BasePath),
    config_loader:user_local_config_path(LocalPath),
    write_config(BasePath, 'search_engine("https://server-base.example/?q=~w").\n'),
    write_config(LocalPath, 'app_mapping(browser, ["xdg-open"]).\n'),
    config_loader:load_server_config.

test(server_rejects_android_adb_policy,
     [throws(error(domain_error(zarathushtra_server_config_fact, _), _))]) :-
    config_loader:user_config_path(BasePath),
    config_loader:user_local_config_path(LocalPath),
    write_config(BasePath, 'search_engine("https://server-base.example/?q=~w").\n'),
    write_config(LocalPath, 'android_vision_policy(confirm_each_action).\n'),
    config_loader:load_server_config.

:- end_tests(prolog_config).
