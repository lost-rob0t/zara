#!/usr/bin/env python3
"""Resolver trace harness for issue #364 (research, diagnostic only).

Loads the production KB exactly as zara.runtime does (PrologEngine on
main.pl), then re-derives every resolver branch for each corpus
utterance through scripts/intent_resolver_trace.pl, which observes the
real modules/intent_resolver.pl predicates via explicit qualification.
No production file is modified; no python skill is executed (the router
layer is mirrored as a decision table).

Usage:
    nix develop -c python3 scripts/resolver-traces.py
    nix develop -c python3 scripts/resolver-traces.py 'clear all todos' ...

Exit code is 0 when every utterance produced a complete trace.
"""

from __future__ import annotations

import os
import sys
import tempfile
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent
sys.path.insert(0, str(REPO_ROOT))

from zara import command_gate  # noqa: E402  (router-layer signals only)
from zara.prolog_engine import PrologEngine, locate_main_pl  # noqa: E402


def _isolate_user_config() -> None:
    """Point config_loader at an empty XDG dir (same trick as t/ tests).

    main.pl's ``initialization(load_user_config)`` consults
    ``$XDG_CONFIG_HOME/zarathushtra/config.pl``; a machine-specific
    overlay would make traces machine-dependent and can even reject
    stale facts. An empty dir means stock defaults: the consult set is
    exactly production's, minus operator overlay.
    """
    xdg = tempfile.mkdtemp(prefix="zara-trace-xdg-")
    os.environ["XDG_CONFIG_HOME"] = xdg

CORPUS = [
    # (utterance, why it is in the corpus)
    ("clear all todos", "#364 headline: operator journal shows python(list_todos) with empty args"),
    ("clear my todos", "#364 desired-behavior variant; 'my' is not a filler"),
    ("delete all todos", "#364 desired-behavior variant; 'delete' has no verb_intent"),
    ("clear todo buy milk", "#364: destructive verb aimed at one concrete todo"),
    ("list tools", "#456 headline: operator reports list_todos / outright failure"),
    ("list my todos", "sanity: gated verb WITH object word must claim the turn"),
    ("list todos", "#456 acceptance list baseline"),
    ("list totos", "#456 acceptance list: typo'd object word"),
    ("lst tools", "#456 acceptance list: typo'd verb with non-todo object"),
    ("lsit todos", "typo'd verb with todo object (bare-noun rescue suspected)"),
    ("claer all todos", "typo'd destructive verb with bare todo noun"),
    ("show todos", "pre-#363 lock: gated verb + object word must still resolve"),
    ("show off your prolog skills", "#363 journal hijack; must fall through post-fix"),
    ("list experts", "#363 journal hijack; must fall through post-fix"),
    ("show", "#363 fix lock: bare gated verb stands alone and claims"),
    ("what are my todos", "borderline: question about todos, plural not in object_words"),
    ("I should clear the terminal", "#364 note: 'clear the terminal' must not be hijacked"),
    ("clear the terminal", "#364 note: concrete non-todo clear target"),
    ("add a todo", "capture-style verb keeps payload semantics (ungated by design)"),
    ("schedule dentist", "fixture-locked capture path (t/fixtures/intents.expected)"),
    ("wow thats quick", "#363 design reference: clean conversational fall-through"),
]

# resolve/4 branch order, mirrored from modules/intent_resolver.pl.
BRANCHES = [
    "state_control",
    "timer",
    "alarm",
    "hello",
    "todo_search",
    "coding_sessions",
    "missing_slots",
    "try_exact",
]


def quote(term: str) -> str:
    return term


class ResolverTrace:
    def __init__(self) -> None:
        _isolate_user_config()
        self.engine = PrologEngine(locate_main_pl())
        # Mirror PureSymbolicRuntimeBackend's consult set so the frames
        # stage observes the second production resolver exactly as the
        # desktop pure_symbolic conversation policy loads it.
        frames_pl = REPO_ROOT / "modules" / "symbolic_dialogue_turn.pl"
        self.engine.consult(frames_pl)
        trace_pl = REPO_ROOT / "scripts" / "intent_resolver_trace.pl"
        self.engine.consult(trace_pl)

    def once(self, goal: str) -> dict | None:
        return self.engine.query_once(goal)

    def tokens(self, raw: str) -> tuple[list[str], list[str]]:
        row = self.once(
            "normalizer:normalize_string("
            f"{_pl_string(raw)}, Toks0), "
            "normalizer:strip_fillers(Toks0, Core)"
        )
        if row is None:
            return [], []
        return [_atom(v) for v in row["Toks0"]], [_atom(v) for v in row["Core"]]

    def slang_hit(self, raw: str) -> bool:
        return self.once(
            f"normalizer:map_all_slang({_pl_string(raw).lower()}, Out), "
            f"\\+ normalizer:string_lower({_pl_string(raw)}, Out)"
        ) is not None

    def state_control(self, state: str, core: list[str]) -> str | None:
        row = self.once(
            f"{_tokens_binding('C', core)}, "
            "intent_resolver_trace:trace_state_control("
            f"{state}, C, Intent), "
            "format(atom(S), '~q', [Intent])"
        )
        return str(row["S"]) if row else None

    def todo_search(self, core: list[str]) -> bool:
        return self.once(
            f"{_tokens_binding('C', core)}, "
            "intent_resolver_trace:trace_todo_search(C, _)"
        ) is not None

    def coding_phrase(self, core: list[str]) -> bool:
        return self.once(
            f"{_tokens_binding('C', core)}, "
            "intent_resolver_trace:trace_coding_phrase(C)"
        ) is not None

    def missing_slots(self, core: list[str]) -> tuple[str, list[str]] | None:
        row = self.once(
            f"{_tokens_binding('C', core)}, "
            "intent_resolver_trace:trace_missing_slots("
            "C, P, S), "
            "format(atom(Ps), '~q', [P]), format(atom(Ss), '~q', [S])"
        )
        if row is None:
            return None
        return str(row["Ps"]), _pl_list_parse(str(row["Ss"]))

    def canonical(self, raw_tokens: list[str]) -> tuple[list[str], str | None, list[str]]:
        row = self.once(
            f"{_tokens_binding('L', raw_tokens)}, "
            "intent_resolver:canonicalize_tokens(L, Toks), "
            "format(atom(Cs), '~q', [Toks])"
        )
        if row is None:
            return raw_tokens, None, []
        toks = _pl_list_parse(str(row["Cs"]))
        head = self.once(
            f"{_tokens_binding('L', toks)}, "
            "intent_resolver_trace:trace_verb_head("
            "L, V, R), "
            "format(atom(Vs), '~q', [V]), format(atom(Rs), '~q', [R])"
        )
        if head is None:
            return toks, None, []
        verb = str(head["Vs"])
        rest = _pl_list_parse(str(head["Rs"]))
        return toks, verb, rest

    def verb_intent(self, word: str) -> tuple[str, str] | None:
        row = self.once(
            f"{_pl_atom_goal('W', word)}, "
            "intent_resolver_trace:trace_verb_intent(W, I, A)"
        )
        if row is None:
            return None
        return str(row["I"]), str(row["A"])

    def gate(self, skill: str, word: str, rest: list[str]) -> str | None:
        row = self.once(
            f"{_pl_atom_goal('Sk', skill)}, {_pl_atom_goal('W', word)}, "
            f"{_tokens_binding('R', rest)}, "
            "intent_resolver_trace:trace_gate("
            "python(Sk), W, R, Verdict)"
        )
        return str(row["Verdict"]) if row else None

    def resolve(self, raw: str, state: str) -> tuple[str, str, str]:
        row = self.once(
            "intent_resolver_trace:trace_resolve("
            f"{_pl_string(raw)}, {state}, Status, I, A)"
        )
        if row is None:
            return "fail", "", ""
        return str(row["Status"]), str(row["I"]), str(row["A"])

    def timer_branch(self, core: list[str]) -> tuple[bool, str]:
        row = self.once(
            f"{_tokens_binding('C', core)}, "
            "catch(intent_resolver:parse_timer_command("
            "C, A), _, fail), "
            "format(atom(As), '~q', [A])"
        )
        if row is None:
            return False, ""
        return True, str(row["As"])

    def frames_turn(self, utterance: str) -> tuple[str, str]:
        """Second production resolver: symbolic_dialogue_turn -> intent_frames.

        The desktop pure_symbolic conversation policy (and the Android
        portable semantic core, via resolve_frames) route through this
        path, which has NO todo-ambiguity gate.
        """
        row = self.once(
            "catch(symbolic_dialogue_turn:dialogue_turn("
            f"{_pl_string(utterance)}, passive, [], "
            "turn(Frames, Act, _)), _, fail), "
            "format(atom(Fs), '~q', [Frames]), format(atom(As), '~q', [Act])"
        )
        if row is None:
            return "[]", "unsupported"
        return str(row["Fs"]), str(row["As"])


def _pl_string(text: str) -> str:
    escaped = text.replace("\\", "\\\\").replace('"', '\\"')
    return f'"{escaped}"'


def _tokens_binding(name: str, tokens: list[str]) -> str:
    """Conjunction binding ``name`` to a Prolog list of ATOMS.

    KB facts are atoms; double-quoted terms are strings and would
    silently fail every verb_intent/2 lookup. The conjunction must be
    evaluated OUTSIDE the module-qualified call: SWI expands
    ``M:(a, b)`` so a parenthesized conjunction as an argument is not
    callable as such.
    """
    bindings = []
    names = []
    for index, token in enumerate(tokens):
        var = f"{name}{index}"
        bindings.append(f"atom_string({var}, {_pl_string(token)})")
        names.append(var)
    if not names:
        return f"{name} = []"
    return ", ".join(bindings) + f", {name} = [" + ", ".join(names) + "]"


def _pl_atom_goal(name: str, value: str) -> str:
    """Bind ``name`` (a Prolog variable name) to the atom for ``value``."""
    return f"atom_string({name}, {_pl_string(value)})"


def _pl_list_parse(rendered: str) -> list[str]:
    body = rendered.strip()
    if body == "[]":
        return []
    return [t for t in body.strip("[]").split(",") if t]
    body = rendered.strip()
    if body == "[]":
        return []
    return [t for t in body.strip("[]").split(",") if t]


def _atom(value) -> str:
    name = getattr(value, "name", None)
    if isinstance(name, str):
        return name
    return str(value)


def trace_one(engine: ResolverTrace, utterance: str, state: str = "passive") -> dict:
    raw_tokens, core = engine.tokens(utterance)
    result: dict = {"utterance": utterance, "state": state}
    result["raw_tokens"] = raw_tokens
    result["core_tokens"] = core
    result["slang_rewritten"] = engine.slang_hit(utterance)
    result["state_control"] = engine.state_control(state, core)
    result["has_timer_token"] = "timer" in core
    timer_ok, timer_args = engine.timer_branch(core)
    result["timer_parse"] = timer_args if timer_ok else None
    result["todo_search"] = engine.todo_search(core)
    result["coding_phrase"] = engine.coding_phrase(core)
    result["coding_enabled"] = engine.once("kb_intents:coding_intents_enabled") is not None
    hello = bool(core) and core[0] == "hello"
    result["hello_head"] = hello

    canonical_tokens, verb_head, verb_rest = engine.canonical(raw_tokens)
    result["canonical_tokens"] = canonical_tokens
    result["verb_head"] = verb_head
    result["verb_head_position"] = (
        canonical_tokens.index(verb_head) if verb_head in canonical_tokens else None
        if verb_head else None
    )
    result["verb_rest"] = verb_rest
    verb_intent = engine.verb_intent(verb_head) if verb_head else None
    result["verb_intent"] = verb_intent

    gate = None
    if verb_intent and verb_intent[0].startswith("python("):
        skill = verb_intent[0][len("python("):-1]
        gate = engine.gate(skill, verb_head, verb_rest)
    result["gate"] = gate
    result["missing_slots"] = engine.missing_slots(core)
    status, intent, args = engine.resolve(utterance, state)
    result["resolve_status"] = status
    result["intent"] = intent
    result["args"] = args
    frames, frames_act = engine.frames_turn(utterance)
    result["frames"] = frames
    result["frames_act"] = frames_act

    # Mirror PrologFirstRouter.route()'s decision table (no skill execution).
    looks_like = command_gate.looks_like_command(utterance)
    result["looks_like_command"] = looks_like
    result["router_action"] = _router_action(result)
    return result


def _router_action(result: dict) -> str:
    if not result["looks_like_command"]:
        return "delegate(agent_skipped_prolog)"
    if result["resolve_status"] != "ok":
        return "delegate(no_match)"
    intent = result["intent"]
    if intent.startswith("python("):
        return f"execute_python_skill({intent[len('python('):-1]})"
    if intent.startswith("pending("):
        name = intent[len("pending("):-1]
        if name in {"open", "text", "python(schedule_todo)"}:
            return f"clarification_session({name})"
        return f"ask_for_slots({result['args']})"
    if intent == "ask":
        return "delegate(ask_intent)"
    if intent in {"end_conversation", "stop"}:
        return f"prolog_execute({intent})"
    return f"prolog_execute({intent})"


def print_trace(result: dict) -> None:
    u = result["utterance"]
    print(f"### utterance: {u!r}  (state={result['state']})")
    print(f"raw_tokens:      {result['raw_tokens']}")
    print(f"core_tokens:     {result['core_tokens']}  (slang_rewritten={result['slang_rewritten']})")
    print(f"state_control:   {result['state_control']}")
    print(
        f"timer_branch:    token_present={result['has_timer_token']} "
        f"parse={result['timer_parse']}"
    )
    print(f"todo_search:     {result['todo_search']}")
    print(
        f"coding_phrase:   {result['coding_phrase']} "
        f"(coding_intents_enabled={result['coding_enabled']})"
    )
    print(f"hello_head:      {result['hello_head']}")
    print(f"missing_slots:   {result['missing_slots']}")
    print(f"canonical_tokens:{result['canonical_tokens']}")
    print(
        f"verb_head:       {result['verb_head']} "
        f"(canonical position={result['verb_head_position']}, rest={result['verb_rest']})"
    )
    print(f"verb_intent:     {result['verb_intent']}")
    print(f"gate:            {result['gate']}")
    print(f"resolve:         status={result['resolve_status']} intent={result['intent']} args={result['args']}")
    print(f"frames_resolver: {result['frames']} act={result['frames_act']}")
    print(f"command_gate:    looks_like_command={result['looks_like_command']}")
    print(f"router_action:   {result['router_action']}")
    print()


def main() -> int:
    utterances = sys.argv[1:]
    corpus = [u for u in CORPUS] if not utterances else [(u, "cli arg") for u in utterances]
    engine = ResolverTrace()
    print(f"# resolver traces @ commit-agnostic; corpus={len(corpus)} utterances")
    print(f"# main.pl: {locate_main_pl()}")
    print()
    for utterance, _why in corpus:
        result = trace_one(engine, utterance)
        print_trace(result)
    print("# summary table")
    print("utterance|clause_intent|gate|router_action|frames_intent|frames_act|status")
    for utterance, _why in corpus:
        result = trace_one(engine, utterance)
        gate = result["gate"] or "-"
        frames_intent = _frames_intent_name(result["frames"])
        print(
            f"{utterance}|{result['intent'] or 'NO_RESOLUTION'}|{gate}|"
            f"{result['router_action']}|{frames_intent}|"
            f"{result['frames_act']}|{result['resolve_status']}"
        )
    return 0


def _frames_intent_name(frames: str) -> str:
    if frames == "[]":
        return "NO_FRAME"
    marker = "name("
    start = frames.find(marker)
    if start < 0:
        return "?"
    rest = frames[start + len(marker):]
    end = rest.find(")")
    return rest[:end] if end >= 0 else "?"


if __name__ == "__main__":
    sys.exit(main())
