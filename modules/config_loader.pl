:- module(config_loader,
    [
        load_user_config/0,
        load_server_config/0,
        reload_user_config/0,
        ensure_user_config/0,
        user_config_path/1,
        user_local_config_path/1,
        search_url/2,
        command_argv/3,
        user_config_fact_kind/5,
        validate_user_fact/3,
        validate_server_user_fact/3,
        redact_secret_fact/2
    ]).

:- use_module(library(filesex)).

:- dynamic loaded_clause/1.
:- dynamic loaded_server_clause/1.

%% user_config_path(-Path) is det.
%
%  Resolves ~/.config/zarathushtra/config.pl to absolute path
user_config_path(Path) :-
    user_config_dir(Dir),
    directory_file_path(Dir, 'config.pl', Path).

%% user_local_config_path(-Path) is det.
%
%  Resolves the mutable user-owned Prolog overlay beside config.pl.
user_local_config_path(Path) :-
    user_config_dir(Dir),
    directory_file_path(Dir, 'config.local.pl', Path).

%% user_config_dir(-Dir) is det.
%
%  Gets the user config directory
user_config_dir(Dir) :-
    ( getenv('XDG_CONFIG_HOME', Xdg), Xdg \= ''
    -> directory_file_path(Xdg, 'zarathushtra', Dir)
    ; expand_file_name('~/.config/zarathushtra', [Dir])
    ).

%% ensure_user_config is det.
%
%  Creates user config directory and file from template if they don't exist
ensure_user_config :-
    user_config_dir(Dir),
    user_config_path(Path),

    % Create directory if needed
    ( exists_directory(Dir)
    -> true
    ; make_directory_path(Dir),
      format('Created config directory: ~w~n', [Dir])
    ),

    % Create config file from template if needed
    ( exists_file(Path)
    -> true
    ; create_default_config(Path),
      format('Created default config: ~w~n', [Path])
    ).

%% create_default_config(+Path) is det.
%
%  Writes a default user config file with examples
create_default_config(Path) :-
    open(Path, write, Stream),
    write_default_config(Stream),
    close(Stream).

write_default_config(Stream) :-
    writeln(Stream, '% Zarathushtra User Configuration'),
    writeln(Stream, '% ================================'),
    writeln(Stream, '% Supported facts are validated and loaded into kb_config or kb_intents.'),
    writeln(Stream, '% config.pl is the provisioned/base layer and may be managed declaratively.'),
    writeln(Stream, '% Put mutable/private operator changes in config.local.pl beside this file.'),
    writeln(Stream, '% config.local.pl loads after config.pl and therefore overrides base values.'),
    writeln(Stream, '% Zara never creates or overwrites config.local.pl.'),
    writeln(Stream, '%'),
    writeln(Stream, '% Uncomment and modify as needed.'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- Project Identity ----'),
    writeln(Stream, '% Rename the assistant/project. Default wake words follow this name:'),
    writeln(Stream, '% project_name("Mara").'),
    writeln(Stream, '% Optional separate identity presented to LLM providers:'),
    writeln(Stream, '% llm_app_name("Mara Android").'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- Custom TODO Settings ----'),
    writeln(Stream, '% todo_destination("~/my-custom-org/tasks.org").'),
    writeln(Stream, '% todo_context_mode(llm_only).  % Options: infer, infer_with_llm, llm_only'),
    writeln(Stream, '% file_repository(code, "/absolute/path/to/git-worktree").'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- Custom App Mappings ----'),
    writeln(Stream, '% Override existing apps or add new ones:'),
    writeln(Stream, '% app_mapping(editor, ["code"]).'),
    writeln(Stream, '% app_mapping(browser, ["xdg-open", "https://example.com"]).'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- Custom Direct Apps ----'),
    writeln(Stream, '% direct_app(wireshark).'),
    writeln(Stream, '% direct_app(nmap).'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- Custom Intent Verbs ----'),
    writeln(Stream, '% Add your own voice commands:'),
    writeln(Stream, '% verb_intent(hack, open, 1).'),
    writeln(Stream, '% verb_intent(scan, search, 1).'),
    writeln(Stream, '% verb_intent(exploit, ask, rest).'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- Dictation (zara-dictate) ----'),
    writeln(Stream, '% Configure how zara-dictate is launched:'),
    writeln(Stream, '% dictation_command(["zara-dictate", "small", "cpu", "16", "2"]).'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- Wake Words ----'),
    writeln(Stream, '% Optional explicit wake phrases replace project-name-derived defaults:'),
    writeln(Stream, '% wake_word("jarvis").'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- Timer and Alarm Sounds ----'),
    writeln(Stream, '% Use the unquoted atom disabled to turn either sound off:'),
    writeln(Stream, '% timer_sound(disabled).'),
    writeln(Stream, '% alarm_sound(disabled).'),
    writeln(Stream, '% timer_sound("/path/to/timer.wav").'),
    writeln(Stream, '% alarm_sound("/path/to/alarm.wav").'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- Android ADB Control ----'),
    writeln(Stream, '% Typed plans only; Zara never exposes arbitrary adb shell through Prolog:'),
    writeln(Stream, '% android_adb_plan(open_music, [open_app(music)]).'),
    writeln(Stream, '% android_app_package(music, "com.google.android.apps.youtube.music").'),
    writeln(Stream, '% android_vision_policy(confirm_each_action).'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- LLM Provider (for conversational queries) ----'),
    writeln(Stream, '% Choose provider: ollama (default, local) | openai | openrouter | anthropic'),
    writeln(Stream, '% llm_provider(ollama).'),
    writeln(Stream, '% llm_model("llama3.2").'),
    writeln(Stream, '% llm_endpoint("http://localhost:11434/api/chat").'),
    writeln(Stream, '%'),
    writeln(Stream, '% For OpenAI (requires OPENAI_API_KEY env var):'),
    writeln(Stream, '% llm_provider(openai).'),
    writeln(Stream, '% llm_model("gpt-4o-mini").'),
    writeln(Stream, '%'),
    writeln(Stream, '% For OpenRouter (requires OPENROUTER_API_KEY env var):'),
    writeln(Stream, '% llm_provider(openrouter).'),
    writeln(Stream, '% llm_model("openrouter/free").'),
    writeln(Stream, '%'),
    writeln(Stream, '% For Anthropic (requires ANTHROPIC_API_KEY env var):'),
    writeln(Stream, '% llm_provider(anthropic).'),
    writeln(Stream, '% llm_model("claude-sonnet-4-20250514").'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- OSINT/Security Shortcuts ----'),
    writeln(Stream, '% app_mapping(shodan, ["brave", "--new-window", "https://shodan.io"]).'),
    writeln(Stream, ''),
    writeln(Stream, '% ---- Slash Commands ----'),
    writeln(Stream, '% Composer commands declared in Prolog; the desktop menu reads the same registry:'),
    writeln(Stream, '% slash_command(review, "Review recent work",'),
    writeln(Stream, '%               insert("Please review the changes in %s and report findings.", manual)).'),
    writeln(Stream, '% slash_command(reload, "Reload runtime config", invoke("config_loader:reload_user_config")).'),
    writeln(Stream, '').

%% load_user_config is det.
%
%  Ensures user config exists, then loads base + optional mutable overlay.
load_user_config :-
    ensure_user_config,
    user_config_path(BasePath),
    user_local_config_path(LocalPath),
    read_optional_user_config(BasePath, BaseFacts),
    read_optional_user_config(LocalPath, LocalFacts),
    append(BaseFacts, LocalFacts, Facts),
    replace_user_config(Facts).

%% reload_user_config is det.
%
%  Utility to atomically reload provisioned + mutable user config.
reload_user_config :-
    user_config_path(BasePath),
    user_local_config_path(LocalPath),
    ( exists_file(BasePath) ; exists_file(LocalPath) ),
    !,
    read_optional_user_config(BasePath, BaseFacts),
    read_optional_user_config(LocalPath, LocalFacts),
    append(BaseFacts, LocalFacts, Facts),
    replace_user_config(Facts),
    format('User config reloaded: ~w + ~w~n', [BasePath, LocalPath]).
reload_user_config :-
    format('No user config to reload~n').

%% load_server_config is det.
%
%  Server-scope user config load (issue #158): semantic and intent facts
%  only. Device facts (app mappings, dictation, sounds) are
%  server-inappropriate and fail the load with a typed domain error
%  instead of being silently accepted. Never creates the user config file.
load_server_config :-
    user_config_path(BasePath),
    user_local_config_path(LocalPath),
    ( exists_file(BasePath) ; exists_file(LocalPath) ),
    !,
    read_optional_server_user_config(BasePath, BaseFacts),
    read_optional_server_user_config(LocalPath, LocalFacts),
    append(BaseFacts, LocalFacts, Facts),
    replace_server_user_config(Facts).
load_server_config.

read_optional_server_user_config(Path, Facts) :-
    ( exists_file(Path)
    -> read_server_user_config(Path, Facts)
    ; Facts = []
    ).

read_server_user_config(Path, Facts) :-
    setup_call_cleanup(
        open(Path, read, Stream),
        read_server_user_terms(Stream, Path, Facts),
        close(Stream)
    ).

read_server_user_terms(Stream, Path, Facts) :-
    read_term(Stream, Term, [syntax_errors(error)]),
    ( Term == end_of_file
    -> Facts = []
    ; validate_server_user_fact(Term, Module, Fact)
    -> Facts = [Module-Fact | Rest],
       read_server_user_terms(Stream, Path, Rest)
    ; redact_secret_fact(Term, SafeTerm),
      throw(error(domain_error(zarathushtra_server_config_fact, SafeTerm),
                  context(Path, 'server-inappropriate or invalid user configuration fact')))
    ).

replace_server_user_config(Facts) :-
    forall(retract(loaded_server_clause(Ref)), erase(Ref)),
    forall(member(Module-Fact, Facts),
           ( asserta(Module:Fact, Ref),
             assertz(loaded_server_clause(Ref))
           )).

read_optional_user_config(Path, Facts) :-
    ( exists_file(Path)
    -> read_user_config(Path, Facts)
    ; Facts = []
    ).

read_user_config(Path, Facts) :-
    setup_call_cleanup(
        open(Path, read, Stream),
        read_user_terms(Stream, Path, Facts),
        close(Stream)
    ).

read_user_terms(Stream, Path, Facts) :-
    read_term(Stream, Term, [syntax_errors(error)]),
    ( Term == end_of_file
    -> Facts = []
    ; validate_user_fact(Term, Module, Fact)
    -> Facts = [Module-Fact | Rest],
       read_user_terms(Stream, Path, Rest)
    ; user_fact_error_message(Term, Message),
      redact_secret_fact(Term, SafeTerm),
      throw(error(domain_error(zarathushtra_user_config_fact, SafeTerm),
                  context(Path, Message)))
    ).

%% redact_secret_fact(+Term, -SafeTerm) is det.
%
%  Replace the VALUE inside a provider_secret key binding with
%  '<redacted>' before the term is carried in a domain_error exception
%  (issue #621 slice 2b, R10 finding F1). SWI renders the thrown term
%  to stderr on load failures and write/1 drops quotes on quote-free
%  atoms, so redaction downstream of the throw (a regex over rendered
%  text) structurally cannot keep up: the literal must be gone from the
%  term itself. Every downstream surface — SWI stderr, plunit reports,
%  pyswip exceptions, Python logs — then renders a safe term regardless
%  of quoting. Shape and family stay visible for diagnostics.
redact_secret_fact(Term, SafeTerm) :-
    Term = Module:provider_secret(family(Family), key(_)),
    !,
    SafeTerm = Module:provider_secret(family(Family), key('<redacted>')).
redact_secret_fact(Term, SafeTerm) :-
    Term = provider_secret(family(Family), key(_)),
    !,
    SafeTerm = provider_secret(family(Family), key('<redacted>')).
redact_secret_fact(Term, Term).

user_fact_error_message(Term, Message) :-
    ( hyphenated_subterm(Term)
    -> format(atom(Message),
              "unsupported or invalid user configuration fact; hyphenated names are not single atoms because - is an operator: quote them, e.g. direct_app('torbrowser-launcher')",
              [])
    ; Message = 'unsupported or invalid user configuration fact'
    ).

hyphenated_subterm(Term) :-
    compound(Term),
    Term =.. [_ | Args],
    member(Arg, Args),
    compound(Arg),
    Arg =.. ['-', Left, Right],
    atom(Left),
    atom(Right),
    !.

replace_user_config(Facts) :-
    forall(retract(loaded_clause(Ref)), erase(Ref)),
    forall(member(Module-Fact, Facts),
           ( asserta(Module:Fact, Ref),
             assertz(loaded_clause(Ref))
           )).

validate_user_fact(Module:Term, Module, Fact) :-
    memberchk(Module, [kb_config, kb_intents, kb_device_providers, kb_android_control]),
    validate_user_fact(Term, Module, Fact).
validate_user_fact(Term, Module, Fact) :-
    user_config_fact_kind(_, Module, Sample, Validator, _),
    registry_sample_shape(Sample, Term),
    registry_validates(Validator, Term),
    Fact = Term.

%% user_config_fact_kind(Kind, Module, Sample, Validator, Writer) is det.
%
%  The authoritative user-config fact-kind registry. One entry per
%  user-config-writable fact kind: the desktop fact kind name, the target
%  module, a canonical valid sample term (its functor is the accepted
%  predicate), the validation selector, and the writer scope (guided means
%  the desktop Settings fact editor offers it; manual means loader-accepted
%  and hand-edit only). validate_user_fact/3 and validate_server_user_fact/3
%  derive from this table, and the desktop writer enumerates the guided
%  kinds through zara.desktop.prolog_studio.fact_kind_specs. Adding a
%  config fact is a single registry entry here.
user_config_fact_kind(app_mapping, kb_device_providers,
                      app_mapping(editor, ["code"]), app_mapping, guided).
user_config_fact_kind(direct_app, kb_device_providers,
                      direct_app(wireshark), atom, guided).
user_config_fact_kind(search_engine, kb_config,
                      search_engine("https://search.brave.com/search?q=~w"), text, guided).
user_config_fact_kind(dictation_command, kb_device_providers,
                      dictation_command(["zara-dictate", "small"]), command_argv, guided).
user_config_fact_kind(timer_sound, kb_device_providers,
                      timer_sound(disabled), sound, guided).
user_config_fact_kind(alarm_sound, kb_device_providers,
                      alarm_sound("/tmp/alarm.wav"), sound, guided).
user_config_fact_kind(llm_provider, kb_config,
                      llm_provider(ollama), llm_provider, guided).
user_config_fact_kind(llm_model, kb_config,
                      llm_model("llama3.2"), text, guided).
user_config_fact_kind(llm_endpoint, kb_config,
                      llm_endpoint("http://localhost:11434/api/chat"), text, guided).
user_config_fact_kind(provider, kb_config,
                      provider(family(image), id(gpt)), provider, manual).
user_config_fact_kind(provider_model, kb_config,
                      provider_model(family(image), "gpt-image-1"), provider_model, manual).
user_config_fact_kind(provider_endpoint, kb_config,
                      provider_endpoint(family(image), "https://image.example.test/v1"),
                      provider_endpoint, manual).
user_config_fact_kind(provider_models_allowlist, kb_config,
                      provider_models_allowlist(family(image), ["gpt-image-1"]),
                      provider_models_allowlist, manual).
user_config_fact_kind(provider_secret, kb_config,
                      provider_secret(family(image), env('IMAGE_API_KEY')),
                      provider_secret, manual).
user_config_fact_kind(todo_destination, kb_config,
                      todo_destination("~/todo.org"), text, guided).
user_config_fact_kind(todo_context_mode, kb_config,
                      todo_context_mode(infer), todo_context_mode, guided).
user_config_fact_kind(remote_request_timeout, kb_config,
                      remote_request_timeout_ms(15000), budget_ms(1000, 600000), guided).
user_config_fact_kind(remote_turn_wait, kb_config,
                      remote_turn_wait_ms(60000), budget_ms(5000, 3600000), guided).
user_config_fact_kind(verb_intent, kb_intents,
                      verb_intent(hello, open, 1), verb_intent, guided).
user_config_fact_kind(project_name, kb_config,
                      project_name("Zara"), nonempty_text, manual).
user_config_fact_kind(llm_app_name, kb_config,
                      llm_app_name("Zara"), nonempty_text, manual).
user_config_fact_kind(wake_word, kb_config,
                      wake_word("jarvis"), nonempty_text, manual).
user_config_fact_kind(file_repository, kb_config,
                      file_repository(code, "/tmp/code-repo"), file_repository, manual).
user_config_fact_kind(android_adb_plan, kb_android_control,
                      android_adb_plan(open_settings, [open_app(settings), key(home)]),
                      android_adb_plan, manual).
user_config_fact_kind(android_app_package, kb_android_control,
                      android_app_package(settings, "com.android.settings"),
                      android_app_package, manual).
user_config_fact_kind(android_vision_policy, kb_android_control,
                      android_vision_policy(observe_only), android_vision_policy, manual).
user_config_fact_kind(slash_command, kb_config,
                      slash_command(review, "Review recent work",
                                    insert("Please review the changes in %s.", manual)),
                      slash_command, manual).

registry_sample_shape(Sample, Term) :-
    functor(Sample, Name, Arity),
    functor(Term, Name, Arity).

registry_validates(text, Term) :-
    arg(1, Term, Value),
    text_value(Value).
registry_validates(nonempty_text, Term) :-
    arg(1, Term, Value),
    nonempty_text(Value).
registry_validates(atom, Term) :-
    arg(1, Term, Value),
    atom(Value).
registry_validates(llm_provider, Term) :-
    arg(1, Term, Value),
    memberchk(Value, [ollama, openai, openrouter, anthropic]).
registry_validates(provider, Term) :-
    provider_family_arg(Term),
    arg(2, Term, id(Id)),
    bounded_text(Id, 64).
registry_validates(provider_model, Term) :-
    provider_family_arg(Term),
    arg(2, Term, Model),
    bounded_text(Model, 128).
registry_validates(provider_endpoint, Term) :-
    provider_family_arg(Term),
    arg(2, Term, Endpoint),
    http_endpoint_url(Endpoint).
registry_validates(provider_models_allowlist, Term) :-
    provider_family_arg(Term),
    arg(2, Term, Models),
    is_list(Models),
    length(Models, Count),
    Count =< 64,
    maplist(bounded_text_limit(128), Models).
registry_validates(provider_secret, Term) :-
    provider_family_arg(Term),
    arg(2, Term, Binding),
    provider_secret_binding(Binding).
registry_validates(todo_context_mode, Term) :-
    arg(1, Term, Value),
    memberchk(Value, [infer, infer_with_llm, llm_only]).
registry_validates(file_repository, Term) :-
    arg(1, Term, Alias),
    arg(2, Term, Path),
    file_repository_setting(Alias, Path).
registry_validates(command_argv, Term) :-
    arg(1, Term, Command),
    command_argv(Command, _, _).
registry_validates(app_mapping, Term) :-
    arg(1, Term, Name),
    atom(Name),
    arg(2, Term, Command),
    command_argv(Command, _, _).
registry_validates(sound, Term) :-
    arg(1, Term, Setting),
    sound_setting(Setting).
registry_validates(budget_ms(Low, High), Term) :-
    arg(1, Term, Value),
    integer(Value),
    Low =< Value,
    Value =< High.
registry_validates(android_adb_plan, Term) :-
    arg(1, Term, Name),
    arg(2, Term, Actions),
    kb_android_control:valid_android_adb_plan(Name, Actions).
registry_validates(android_app_package, Term) :-
    arg(1, Term, Alias),
    arg(2, Term, Package),
    kb_android_control:valid_android_app_package(Alias, Package).
registry_validates(android_vision_policy, Term) :-
    arg(1, Term, Policy),
    kb_android_control:valid_android_vision_policy(Policy).
registry_validates(slash_command, Term) :-
    arg(1, Term, Name),
    atom(Name),
    atom_length(Name, NameLength),
    NameLength > 0,
    NameLength =< 32,
    arg(2, Term, Description),
    bounded_text(Description, 200),
    arg(3, Term, Action),
    slash_action_valid(Action).
registry_validates(verb_intent, Term) :-
    arg(1, Term, Surface),
    atom(Surface),
    arg(2, Term, Intent),
    valid_intent(Intent),
    arg(3, Term, Arity),
    ( Arity == rest ; integer(Arity), Arity >= 0 ).

%% Slash-command action shapes (#648): insert templates may carry %s slots
%% and an explicit send flag; invoke actions carry one bounded goal template.
slash_action_valid(insert(Template)) :-
    bounded_text(Template, 2000).
slash_action_valid(insert(Template, Send)) :-
    bounded_text(Template, 2000),
    memberchk(Send, [manual, auto]).
slash_action_valid(invoke(Goal)) :-
    bounded_text(Goal, 500).

text_value(Value) :-
    atom(Value) ; string(Value).

nonempty_text(Value) :-
    text_value(Value),
    text_string(Value, Text),
    Text \= "".

%% Generic provider registry (issue #621): structural validation only.
%% Families and provider ids are an open set — no closed enumeration gate.
provider_family_arg(Term) :-
    arg(1, Term, family(Family)),
    provider_family(Family).

provider_family(Family) :-
    atom(Family),
    atom_length(Family, Length),
    Length >= 1,
    Length =< 32,
    atom_codes(Family, [First|Rest]),
    code_type(First, lower),
    forall(member(Code, Rest),
           (code_type(Code, alnum) ; Code =:= 0'_)).

bounded_text(Value, Max) :-
    text_value(Value),
    text_string(Value, String),
    String \= "",
    string_length(String, Length),
    Length =< Max.

bounded_text_limit(Max, Value) :-
    bounded_text(Value, Max).

%% Provider secret bindings (issue #621 slices 2/2b): structural
%% validation only. Families stay an open set; binding shapes are
%% exactly key/Value (interim plaintext literal, moved into the store
%% and replaced by the boot censor-rewrite), censored/Ref (the
%% censor-rewrite placeholder: a keystore or GPG entry reference, e.g.
%% keystore:provider:image — configuration, never secret material) and
%% env/VarName. Validators only ever see shapes and lengths — a failing
%% key value must not be echoed into diagnostics by callers.
provider_secret_binding(env(Name)) :-
    env_var_name(Name).
provider_secret_binding(key(Value)) :-
    bounded_text(Value, 4096).
provider_secret_binding(censored(Ref)) :-
    bounded_text(Ref, 64).

env_var_name(Name) :-
    bounded_text(Name, 128),
    text_string(Name, String),
    string_codes(String, [First|Rest]),
    ( code_type(First, alpha) ; First =:= 0'_ ),
    forall(member(Code, Rest),
           ( code_type(Code, alnum) ; Code =:= 0'_ )).

http_endpoint_url(Endpoint) :-
    bounded_text(Endpoint, 2048),
    text_string(Endpoint, String),
    ( sub_string(String, 0, 8, _, "https://")
    ; sub_string(String, 0, 7, _, "http://")
    ).

file_repository_setting(Alias, Path) :-
    atom(Alias),
    atom_codes(Alias, [First|Rest]),
    code_type(First, lower),
    forall(member(Code, Rest), (code_type(Code, lower) ; code_type(Code, digit) ; Code =:= 0'_)),
    nonempty_text(Path),
    text_string(Path, PathText),
    sub_string(PathText, 0, 1, _, "/").

sound_setting(disabled).
sound_setting(Path) :-
    text_value(Path),
    Path \== disabled,
    Path \== true,
    Path \== false,
    text_string(Path, Text),
    Text \= "",
    Text \= "disabled".

command_argv(Command, Executable, Args) :-
    is_list(Command),
    !,
    Command = [ExecutableValue|ArgValues],
    text_value(ExecutableValue),
    maplist(text_value, ArgValues),
    executable_atom(ExecutableValue, Executable),
    maplist(expand_command_arg, ArgValues, Args).
command_argv(Command, Executable, Args) :-
    text_value(Command),
    text_string(Command, CommandString),
    split_string(CommandString, " \t", " \t", Parts),
    Parts = [ExecutableString|ArgStrings],
    maplist(constrained_command_token, Parts),
    executable_atom(ExecutableString, Executable),
    maplist(expand_command_arg, ArgStrings, Args).

text_string(Value, String) :-
    ( string(Value) -> String = Value ; atom_string(Value, String) ).

executable_atom(Value, Executable) :-
    text_string(Value, ExecutableString),
    ExecutableString \= "",
    \+ sub_string(ExecutableString, 0, 1, _, "-"),
    atom_string(Executable, ExecutableString),
    file_base_name(Executable, Base),
    \+ memberchk(Base, [sh, bash, dash, zsh, ksh, fish]).

constrained_command_token(Token) :-
    string_codes(Token, Codes),
    Codes \= [],
    maplist(constrained_command_code, Codes).

constrained_command_code(Code) :-
    code_type(Code, alnum), !.
constrained_command_code(Code) :-
    memberchk(Code, `-_./:@%+=,~?&#`).

expand_command_arg(Value, Arg) :-
    text_string(Value, String),
    ( String = "~"
    ; sub_string(String, 0, 2, _, "~/")
    ),
    !,
    expand_file_name(String, [Expanded]),
    atom_string(Expanded, Arg).
expand_command_arg(Value, Arg) :-
    text_string(Value, Arg).

valid_intent(Intent) :-
    atom(Intent), !.
valid_intent(python(Skill)) :-
    atom(Skill).

%% Server scope (issue #158): semantic + intent facts only, derived from
%% the same authoritative registry as the desktop scope. Device facts
%% (app_mapping, direct_app, dictation_command, timer_sound, alarm_sound,
%% Android ADB plans/packages/vision policy) are registry entries whose
%% module fails the server_scope_module/1 filter, so a server boot fails
%% loudly on server-inappropriate mappings instead of accepting shell
%% commands.
validate_server_user_fact(Module:Term, Module, Fact) :-
    server_scope_module(Module),
    validate_server_user_fact(Term, Module, Fact).
validate_server_user_fact(Term, Module, Fact) :-
    server_scope_module(Module),
    user_config_fact_kind(_, Module, Sample, Validator, _),
    registry_sample_shape(Sample, Term),
    registry_validates(Validator, Term),
    Fact = Term.

server_scope_module(kb_config).
server_scope_module(kb_intents).

search_url(Query, URL) :-
    % 1. Get search template from user config (with default fallback). The
    % current_predicate guard keeps this robust when kb_config was not
    % consulted (server boot); the module is auto-created on override.
    (   current_predicate(kb_config:search_engine/1),
        kb_config:search_engine(Template)
    ->  true
    ;   Template = "https://search.brave.com/search?q=~w"
    ),

    % 2. URL-encode the query (crucial for special chars)
    uri_encoded(query_value, Query, Encoded),

    % 3. Format the template with encoded query
    format(atom(URL), Template, [Encoded]).
