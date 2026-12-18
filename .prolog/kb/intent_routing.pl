%% Durable knowledge: deterministic intent routing (verb-head anchoring,
%% fallback policy, remember memory skill). Verified 2026-12-17 on
%% fix/intent-resolution-misrouting at the recorded gate HEAD.
%%
%% Supersedes the rage/364 research notes' refine_override and
%% fixture_gate findings: those behaviors were removed by the
%% intent-misroute fix (live misroute reports 2026-12-16/17).

resolver_anchoring(
    'select_verb_head/3 (modules/intent_resolver.pl) and scan_verb_head/scan_skill_head/frame_head_ (modules/intent_frames.pl) require the verb head to lead the core tokens: first token, or the first token after ONE lead token that is a light imperative (do/take/make via light_imperative_verb/1, module-local) or a vocative (kb/intents.pl address_word/1: zarathushtra/zarathustra/zara/sarah/sara). Mid-utterance verb-like tokens never capture; the utterance fails resolution and every consumer routes it to the conversational agent.',
    traced).

routing_surface_map(
    'daemon: zara/runtime/intent_router.py PrologFirstRouter.route (resolve None/ask -> RouteDecision("delegate") = agent path; python kind -> python_skills.execute reply string becomes the assistant message; prolog kind -> commands:execute then "Executed: <intent> <args>" becomes the assistant message). console/voice: modules/command_loop.pl handle_command (resolved -> execute + zara_hooks phrase; unmatched -> typed command_result(failure, command_resolution) failure signal). frames: modules/intent_frames.pl resolve_frames (desktop pure-symbolic + clarification follow-ups; skill heads project ns(skill) frames with a query text slot).',
    traced).

fallback_policy(
    'Strict protocol conformance: unmatched or ambiguous input never executes and never resolves to a default intent. The daemon delegates; command_loop returns command_result(failure, command_resolution, [Input], failed). The ZARA-027-era rewrite_with_llm fallback (LLM invents an executable intent from unmatched input, including text/open) was removed from command_loop together with its llm_client import.',
    traced).

text_intent_contract(
    'verb_intent(text/message/sms, text, 2) still resolves (pending/clarification shapes are designed, frames project ns(message) send frames), but commands:execute has NO text clause: execution fails closed and the turn falls through. The format-only execute(text/2) stub and the zara_hooks success phrases ("Sent the message to ~w.", rich variant) were removed per the prolog-intents doctrine "parser vocabulary must not pretend an executable handler exists". t/commands.pl text_intent_has_no_handler pins it.',
    traced).

remember_memory_contract(
    'declared_python_skill_intent(remember, remember_fact, rest) in kb/intents.pl (NOT todo-gated, always available); the remember_fact python skill (zara/memory_skills.py) writes MemoryManager.remember_fact(text, source="voice") and answers "Stored memory (id: ...)". remember is no longer a todo capture verb; remind/reminder/note/task/add/todo still capture todos. Skill-layer memory writes are principal-less (default local-owner collection), the same trust boundary as the todo store; principal-scoped skill writes are future work.',
    traced).

intent_table_precedence(
    'Resolution order in resolve/4: state_control -> aux-question(ask) -> timer branch (memberchk anywhere, parse-gated) -> alarm branch -> [hello|Rest] -> todo_search -> coding sessions -> missing_slots(pending: bare verbs, text+1 token, open) -> verb head match. Within the verb_intent table the first matching clause wins, so precedence is: (1) user config facts asserta-ed by config_loader into kb_intents, (2) built-in static verb_intent facts, (3) declared_python_skill_intent workspace additions, (4) todo_python_skill_intent (gated by todo_intents_enabled), (5) coding_python_skill_intent (gated). kb/config.kb declaring kb_user_intents is dead (nothing consults it); rage/154 D8 says to delete it.',
    traced).

refine_override_removed(
    'object_intents:refine_intent no longer runs in resolve_canonical; modules/object_intents.pl is deleted (its only consumer). Before the fix any utterance whose tokens contained an object word (todo/note/reminder/volume/brightness/timer/alarm) had a resolved python(Skill) intent overwritten by a handler-less object intent: "set reminder call mom" -> reminder, "edit todo milk" -> todo, "todo <quoted capture>" -> todo (execution then failed and the daemon silently delegated). kb/object_words.pl survives: modules/desktop_ade.pl introspects it.',
    traced).

vacuous_fixture_lesson(
    't/intents.pl intent_fixture rows bind Intent, and resolve/4 backtrackable branches can satisfy a wrong expectation (the removed refine_intent had no cut, so python(schedule_todo) passed via its second clause while the free-variable corpus emitted reminder). t/fixtures/intents.expected (the emit_intent_corpus golden diff, free variables) is the authoritative contract; a fixture that passes must also match its corpus row.',
    traced).

normalizer_binding(
    'normalizer.pl remove_punct keeps only [a-z0-9 space apostrophe]: quotes, periods, hyphens, colons and newlines are deleted and adjacent words merge BEFORE resolution ("recived\"\nAndroid" -> atom recivedandroid). The daemon hides this by pre-joining whitespace (intent_router.py _strip_wake_span); Prolog surfaces see merged tokens. Quoted payloads are indistinguishable from bare text at the token layer.',
    traced).

verification_gates(
    'Focused: bash scripts/test-intents.sh (plunit corpus + golden diff + pytest t/test_intent_adapter.py), bash scripts/test-command-routing.sh (t/commands.pl + pytest t/test_daemon_intent_router.py), bash scripts/test-replies.sh, pytest t/test_semantic_corpus.py (frames corpus), pytest t/test_memory_skills.py. Full battery: nix develop -c bash scripts/test-all.sh. plunit failures exit 1 through swipl -g run_tests -t halt.',
    traced).

normalizer_quote_degradation(
    'Double-quoted spans are split codes-first (quote_pieces/2 on char code 34). An UNTERMINATED quote degrades its remainder to its own plain piece WITHOUT re-including the already-emitted leading plain tokens: the original branch rebuilt AllPlain = Plain ++ [34|Remainder] after Plain was already emitted, duplicating the leading words ("open x\\"), throw(injected)), (" tokenized as [open,x,open,x,throwinjected]). The duplicate broke the injection-defusal pin (t/test_prolog_frame_adapter.py resolver_never_builds_dynamic_goals_from_user_strings: the defused alias must be exactly x throwinjected). All three splitter predicates carry cuts: without them quote_take_plain reinterprets the quote character on backtracking and leaks the unquoted parse as a second solution that resolve/4 finds (verified 2026-12-17).',
    traced).

injection_defusal_contract(
    'The resolvers never build dynamic goals from user strings: punctuation-stripped injection payloads ("open x\\"), throw(injected)), (") must resolve to at most one frame whose alias slot carries the defused joined tokens. Pinned by t/test_prolog_frame_adapter.py::test_resolver_never_builds_dynamic_goals_from_user_strings; rerun it after ANY normalizer/resolver tokenizer change (it caught the quote-degradation duplication).',
    traced).

adversarial_hardening(
    '2026-12-17 adversarial pass (135 utterances, both resolvers + execution truth) drove four HIGH fixes beyond the two live repros: (1) double-quoted spans are opaque single tokens end to end (normalizer.pl quote_pieces/2 codes-based, Trealla-safe: no split_string-with-empty-pad, no atom_string/2, cuts make the splitter deterministic — non-deterministic quote_take_plain produced the unquoted parse as a second solution that resolve/4 found through backtracking); (2) timer branch anchored via timer_head_split/2 (head/light/address lead) + duration reachable only directly or through one <named|called name> prefix, so "my pasta timer went off after 5 minutes" and "timer pasta" never set anything while "set timer named pasta for 1 hour" (t/timers.pl pin) survives; (3) session-terminal intents (stop, end_conversation) claim only bare utterances (state_control bare-exact for passive/conversation, try_exact/frame_head_ terminal guard) — "the end is near" converses, dictation stop stays loose; (4) noaa_weather skill raises on >2 payload tokens instead of claiming a report; the router catches and delegates. Remaining known-limits: frames layer lacks the #363 todo gate (list/show hijacks there fail closed only because no capability providers exist — the rage/364 verb_class/2 project), capture verbs (task/note/remind/remember + words) store by design, and verb-first prose like "message queue overflowed again" resolves text but cannot execute.',
    traced).

trealla_parity_notes(
    'scripts/test-android-semantic-parity.sh runs kb/semantic_corpus.pl + normalizer + intent_frames + kb/intents under SWI and the pinned Trealla (rev b25ccfb8e) and diffs case-by-case verdicts; source it with ZARA_TREALLA_SOURCE_DIR=$(nix build --no-link --print-out-paths --impure --expr fetchFromGitHub trealla rev+hash from flake.nix treallaRevision). Trealla constraints honored in shipped modules: plain facts for multifile, no atom_string/2, no split_string with empty pad, atomic_list_concat([],...) yields [] not a string, include/3 avoided in the quote filter.',
    traced).
