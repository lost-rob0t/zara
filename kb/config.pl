% ======================================================================
% FILE: kb/config.pl
% ======================================================================
% Shared semantic configuration (issue #158 split).
%
% Everything here is safe to consult on any host, including a headless
% server: settings and data templates only, never shell commands. Linux
% device provider configuration (app mappings, dictation, sounds) lives in
% kb/device_providers.pl and is consulted only by the desktop boot.
% Server provider configuration lives in kb/server_providers.pl.

:- module(kb_config,
    [
        todo_destination/1,
        todo_destination_md/1,
        todo_context_mode/1,
        todo_format/1,              % org | markdown
        todo_template/2,            % todo_template(Format, TemplateString)

        search_engine/1,
        project_name/1,             % product/project identity; first clause wins
        wake_word/1,                % explicit wake phrase; otherwise derived
        llm_app_name/1,             % app identity presented to LLM providers

        llm_provider/1,             % anthropic | openai | openrouter | ollama
        llm_model/1,                % model name/ID
        llm_endpoint/1,             % API endpoint URL
        provider/2,                 % provider(family(Family), id(Id)); first clause wins
        provider_model/2,           % provider_model(family(Family), Model)
        provider_models_allowlist/2, % provider_models_allowlist(family(Family), [Model,...])
        provider_secret/2,          % provider_secret(family(Family), key(Secret)|censored(Ref)|env(Var)); key wins
        reply_format/1,             % org (default) | markdown
        file_repository/2,          % named absolute Git worktree path
        remote_request_timeout_ms/1, % ZARA/1 handshake/acknowledgement wait
        remote_turn_wait_ms/1       % ZARA/1 per-receive turn event stream wait
    ]).

:- discontiguous kb_config:todo_destination/1.
:- discontiguous kb_config:todo_template/2.
:- discontiguous kb_config:project_name/1.
:- discontiguous kb_config:wake_word/1.
:- discontiguous kb_config:llm_app_name/1.
:- discontiguous kb_config:llm_provider/1.
:- discontiguous kb_config:llm_model/1.
:- discontiguous kb_config:llm_endpoint/1.
:- discontiguous kb_config:provider/2.
:- discontiguous kb_config:provider_model/2.
:- discontiguous kb_config:provider_endpoint/2.
:- discontiguous kb_config:provider_models_allowlist/2.
:- discontiguous kb_config:provider_secret/2.
:- discontiguous kb_config:reply_format/1.
:- dynamic todo_destination/1.
:- dynamic todo_destination_md/1.
:- dynamic todo_context_mode/1.
:- dynamic search_engine/1.
:- dynamic project_name/1.
:- dynamic wake_word/1.
:- dynamic llm_app_name/1.
:- dynamic llm_provider/1.
:- dynamic llm_model/1.
:- dynamic llm_endpoint/1.
:- dynamic provider/2.
:- dynamic provider_model/2.
% provider_endpoint/2 is deliberately not exported from this module while
% modules/llm_client.pl still defines its own local provider_endpoint/2
% (issue #621 slice 1): exporting it would shadow-import into llm_client
% with a load warning on every boot. Qualified kb_config:provider_endpoint/2
% access works; revisit the export when llm_client migrates behind
% modules/provider_registry.pl.
:- dynamic provider_endpoint/2.
:- dynamic provider_models_allowlist/2.
:- dynamic provider_secret/2.
:- dynamic reply_format/1.
:- dynamic slash_command/3.
:- dynamic file_repository/2.
:- dynamic remote_request_timeout_ms/1.
:- dynamic remote_turn_wait_ms/1.

% ============================================================
% ZARATHUSTRA DEFAULT CONFIGURATION
% ============================================================
% This configuration provides sensible defaults that work across
% most Linux distributions. Provisioned/base overrides may live in
% ~/.config/zarathushtra/config.pl. Mutable/private operator overrides belong
% in ~/.config/zarathushtra/config.local.pl, which is loaded after config.pl.
% The config loader installs user facts with asserta/2, so the effective
% scalar identity is the first matching clause: local overlay, provisioned
% base, then the packaged fallback below.

% ---- Project Identity ----
%
% Renaming the project changes generated default wake words. With no explicit
% wake_word/1 facts, project_name("Mara") yields "hey mara" and "mara".
% Zara keeps its legacy recognition aliases for backwards compatibility.
project_name("Zara").

% Name sent to LLM providers as the application identity (for example,
% OpenRouter's X-Title header and model system identity). It may differ from
% project_name/1 when a deployment wants a more specific client label.
llm_app_name("Zara").

% ---- TODO Settings ----
% Where to store TODO entries (Org-mode format)
todo_destination("~/todo.org").

% Optional markdown destination (used when todo_format(markdown)).
% If missing, markdown falls back to todo_destination/1.
% todo_destination_md("~/todo.md").

% Context inference mode for TODO categorization
% Options: infer | infer_with_llm | llm_only
todo_context_mode(infer).

% Output format for todo capture templates
% Options: org | markdown
todo_format(org).

% ---- TODO Template System ----
% Placeholders you can use:
%   {task} {tag} {category} {created}
%   {scheduled}        -> e.g. "2026-01-30 15:00" or ""
%   {scheduled_org}    -> "<2026-01-30 Tue 15:00>" or ""
%   {scheduled_line}   -> org helper: "SCHEDULED: <...>\n" or ""
%   {due_suffix}       -> markdown helper: " (due: 2026-01-30 15:00)" or ""
%   {cursor}           -> marker string: "%%"

todo_template(org,
"* TODO {task} :{tag}:
:PROPERTIES:
:CREATED:  {created}
:CATEGORY: {category}
:END:
{scheduled_line}{cursor}

").

todo_template(markdown,
"- [ ] {task}{due_suffix}  <!-- tag:{tag} cat:{category} created:{created} -->
  - {cursor}

").


% Search engine template for the `search` intent.
% Data only: the device side opens the browser with it; the server side
% answers with the resolved URL. Mutable/private overrides belong in
% ~/.config/zarathushtra/config.local.pl.
search_engine("https://search.brave.com/search?q=~w").

% ---- Wake Words ----
% Explicit wake_word/1 facts override generated project-name wake words.
% Matching tolerates small transcription errors (edit distance ~25% of the
% phrase length). Example operator overrides:
%
%   wake_word("computer").
%   wake_word("hey computer").
%
% With no explicit facts, wake words are derived from project_name/1.

% ---- Remote Client Budgets ----
% How long a ZARA/1 client waits for handshake/acknowledgement replies and
% for each receive inside the open-ended turn event stream. Slow LLM turns
% are normal; the turn stream budget must comfortably exceed the longest
% silent generation window. Desktop overrides belong in the managed fact
% block of ~/.config/zarathushtra/config.pl; Android mirrors these defaults
% in its Prolog workspace store.
remote_request_timeout_ms(15000).
remote_turn_wait_ms(60000).

% ---- LLM Provider Configuration ----

% Used by Python wake listener for conversational queries.
% Options: anthropic | openai | openrouter | ollama
llm_provider(ollama).

% Model name (provider-specific)
% Ollama: llama3.2, mistral, neural-chat, etc.
% OpenAI: gpt-4o-mini, gpt-4, gpt-4-turbo
% Anthropic: claude-sonnet-4-20250514, claude-opus-4-5-20251101
llm_model("llama3.2:latest").

% API endpoint (optional, uses provider defaults if not specified)
% Ollama default: http://localhost:11434/api/chat
% OpenAI default: https://api.openai.com/v1/chat/completions
% OpenRouter default: https://openrouter.ai/api/v1/chat/completions

% ---- Reply Markup Format ----
% Controls the assistant reply markup contract: org (default) | markdown.
% The desktop renders both; the prompt tells the agent which to emit.
reply_format(org).
% Anthropic: handled by SDK (don't override)
llm_endpoint("http://localhost:11434/api/chat").

% ---- Generic Provider Registry (issue #621 slice 1) ----
%
% One fact surface for every provider family; modules/provider_registry.pl
% resolves it (first clause wins). Families are an open set: llm, image,
% tts, stt, search, embeddings today, whatever comes next tomorrow. A family
% with no clause fails cleanly; there is no closed enumeration.
%
% Operator overrides belong in ~/.config/zarathushtra/config.pl or
% config.local.pl:
%
%   provider(family(image), id(nanogpt)).
%   provider_model(family(image), "nanogpt-image").
%   provider_endpoint(family(image), "https://nanogpt.example.test/v1").
%   provider_models_allowlist(family(image), ["nanogpt-image"]).
%
% The llm family has no packaged generic default on purpose: the legacy
% llm_provider/1 fact above stays authoritative until the migration
% sunset, and modules/provider_registry.pl projects it onto this surface
% for llm-family queries. Explicit generic facts always beat the legacy
% projection.
%
% Secrets bind a family to either a key literal or an environment
% variable name (issue #621 slice 2); modules/provider_registry.pl
% projects the winning binding and zara/provider_secrets.py resolves it
% through keystore -> GPG -> env -> config plaintext. There is NO
% packaged provider_secret default on purpose: secrets never live in
% git or in the packaged config. Operators write them to
% ~/.config/zarathushtra/config.pl or config.local.pl:
%
%   provider_secret(family(image), env('IMAGE_API_KEY')).
%   provider_secret(family(image), key('sk-...')).   % interim plaintext
%   provider_secret(family(image),
%                   censored('keystore:provider:image')).  % boot censor-rewrite placeholder
%
% When both shapes exist for a family the key fact wins and the env
% fact is ignored entirely. Plaintext key literals are interim: the
% boot censor-rewrite (slice 2b) moves them into the secret store and
% replaces them with censored placeholders.
provider(family(image), id(gpt)).
provider(family(tts), id(llamacpp)).
provider(family(stt), id('faster-whisper')).
provider(family(search), id(brave)).
