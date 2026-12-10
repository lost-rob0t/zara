%% Durable knowledge: intent resolver misroutes (issues #363/#364/#456).
%% Verified 2026-12-09 at master c46af5e63 by resolution traces over a
%% 21-utterance corpus (scripts/resolver-traces.py +
%% scripts/intent_resolver_trace.pl); full writeup in
%% rage/364-resolver-misroute-research.org.

resolver_architecture(
    'TWO production resolvers share kb/intents.pl vocabulary: modules/intent_resolver.pl (clause path: wake/daemon PrologFirstRouter resolve/4, console command_loop) and modules/intent_frames.pl (frames path: desktop pure_symbolic policy via symbolic_dialogue_turn.pl, Android portable semantic_core.pl, clarification follow-ups)',
    traced).

misroute_root_cause(bare_noun_verb_heads,
    'kb/intents.pl maps bare nouns as verb heads (todo/todos/tasks -> capture_todo/list_todos); select_verb_head/3 skips unknown first words like "clear"/"delete"/"lsit" and hands the turn to the noun head with Rest=[]',
    traced).

misroute_root_cause(catch_all_gate,
    'todo_skill_gate/3 first clause fails BEFORE its cut for noun heads (ambiguous_todo_verb/1 = show/list/set/edit/update/export only), so the catch-all clause todo_skill_gate(_,_,_) passes trivially; "clear all todos" -> python(list_todos) with empty args',
    traced).

misroute_root_cause(split_gating,
    'the #363 ambiguous-verb gate lives ONLY in intent_resolver.pl; intent_frames.pl generic rest-skill projection dispatches the same hijacks ("list tools" -> complete list_todos frame query=tools; "show off your prolog skills" -> list_todos; "clear all todos" -> open frame -> clarify(slot(query)))',
    traced).

misroute_root_cause(refine_override,
    'object_intents:refine_intent overrides ANY resolved intent when a kb/object_words.pl token appears; "clear todo buy milk" loses its verb twice and becomes intent todo args=[buy,milk] (destructive inverted into creative); object_words.pl lacks plural todos/tasks',
    traced).

misroute_root_cause(no_fuzzy_normalizer,
    'modules/normalizer.pl is exact-only (slang_map string rewrites + u->you + filler strip); the only fuzzy matcher is zara/command_gate.py match_registered_target bounded to registered APP targets and unreachable from "list tools"; issue #456 grounding text claiming a normalizer fuzzy path is wrong',
    traced).

fails_outright_map(
    'wake/daemon: resolve fail -> silent delegate (by design); console: rewrite_with_llm prompt (intent list has NO todo skills) then visible command_result(failure,command_resolution) if LLM unreachable; frames path: open frames -> clarify(slot(query)) irrelevant questions after clear-utterances',
    traced).

fixture_gate(
    't/fixtures/intents.expected locks: "show" -> python(list_todos) [] (empty-rest claiming is intended), "edit todo milk" -> todo and "set reminder call mom" -> reminder (refine overrides are LOCKED, not accidental); #363 nontodo fixtures cover the clause resolver only - frames resolver has no hijack fixtures',
    read_at_c46af5e63).

gate_design_invariant(
    'a fix must gate at the shared vocabulary layer (kb/intents.pl verb_class/2 facts consumed by both resolvers) because resolver-local gates are bypassed by the frames path and by Android (PortableSemanticAssetsTest stages modules/intent_frames.pl + kb/intents.pl; Trealla accepts multifile FACT additions only)',
    design).

trace_harness_usage(
    'nix develop -c python3 scripts/resolver-traces.py [utterance...] traces both resolvers stage by stage; XDG_CONFIG_HOME is isolated to a temp dir (same technique as t/ tests) because ~/.config/zarathushtra/config.pl overlay facts change resolution; scripts/intent_resolver_trace.pl is diagnostic-only and must stay out of modules/ (t/test_packaging.py sweeps modules/*.pl into the wheel)',
    traced).
