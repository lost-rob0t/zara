%% Durable knowledge: harness-agnostic coding agent sessions.
%% Verified 2026-11-26 against local CLI help output and tmux 3.8 live probe.

coding_session_architecture(
    'zara/coding/{harnesses,sessions,skills}.py + kb/intents.pl coding_python_skill_intent family + registry gating').

harness_cli_contract(opencode,
    'opencode run --format json --session ID "prompt"; --session continues or creates (one flag for both); cwd selects project',
    local_cli_help).
harness_cli_contract(claude,
    'claude --print --output-format json --session-id UUID "prompt" (new); --resume ID (continue); --session-id requires valid UUID',
    local_cli_help).
harness_cli_contract(tmux,
    'tmux new-session -d -s NAME -c DIR CMD; send-keys -l + separate Enter; capture-pane -p -S -N; kill-session',
    live_probe_tmux_3_8).

coding_session_invariant(session_ids_readable,
    'session ids are session-<hex8>; tmux_name equals session_id; harness-facing uuid kept separate for claude compatibility',
    user_decision).
coding_session_invariant(prompt_last_argv,
    'headless argv: harness prefix flags, optional session args with {session}, prompt always last; harness cwd = project dir',
    design).
coding_session_invariant(gated_by_default,
    '[coding_agents] enabled=false gates tools + skills + voice intents; registry syncs kb_intents:set_coding_intents_enabled/1 at load like todos',
    design).
coding_session_invariant(no_shell,
    'all harness/tmux commands run via create_subprocess_exec argv lists, never a shell',
    design).

resolver_pattern_python_intent_arity(
    'python(Skill) intents with rest arity pass ALL tokens as args; arg1/3 receives the WRAPPED python(Skill) atom, not the bare name',
    debugging_symptom).

query_once_falsy_empty_dict(
    'PrologEngine.query_once returns {} for goals with no bindings: assert with "is not None", never truthiness',
    debugging_symptom).

main_pl_script_quirk(
    'main.pl has initialization(main, main): swipl -s main.pl starts the REPL after -g goals; use PrologEngine(pyswip) or isolated module loads for scripted checks',
    debugging_symptom).

user_config_interference(
    '~/.config/zarathushtra/config.pl adds verb_intent facts (latest/update/magit -> open) into kb_intents at load',
    observed).

brave_quota_failure_mode(
    'Brave Search monthly usage cap returns 402 USAGE_LIMIT_EXCEEDED; fall back to local CLI --help evidence and record research_required(false)',
    observed).
