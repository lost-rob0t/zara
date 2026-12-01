# Design your own intent — and a unique expert to answer it

A hands-on walkthrough. You will teach Zara Android a brand-new intent —
*"brew"* — and build the expert that answers it: an **espresso dial-in
coach**. Nothing here is a mockup: every predicate below is executable in
the shipped app, and the resolver machinery you are extending is covered by
cross-runtime tests (`t/test_user_skill_intents.py` and the SWI↔Trealla
parity harness).

The espresso coach is just the worked example. The same three-step shape —
declare a skill verb, write an expert over evidence, query it — works for
anything you can express as *evidence → conclusion*: sourdough hydration,
plant watering, sleep debt, fantasy football trades.

## 0. What you will build

| Piece | What it is | Where it lives |
|-------|------------|----------------|
| Skill verb `brew` | One fact in the dynamic intent KB | Workspace source `user_skills.pl` |
| Frame projection | `{skill, espresso_dial_in}` with a `query` slot | Automatic — the resolver projects it |
| Expert system | Evidence keys → extraction adjustment + explanation | Workspace source `espresso_expert.pl` (or Logic → Expert builder) |
| Invocation | A query binding `Result` | Logic → KB query box |

## 1. Declare the intent (one fact)

Workspace → Logic → IDE, create a new source named `user_skills.pl`:

```prolog
kb_intents:declared_python_skill_intent(brew, espresso_dial_in, rest).
```

Save & reload. `declared_python_skill_intent/3` is the workspace-extensible
fact base of the intent knowledge base — it ships as `prolog/shared/kb`
inside the app and is consulted before your workspace, so your fact joins
the stock vocabulary (`greet`, `weather`, `forecast`, …) at runtime.

- The first argument is the **trigger word** (lowercase atom).
- The second is your **skill name** — any lowercase atom you own.
- The third is the argument shape: `rest` means *the remaining words of the
  utterance become the slot value*.

That single fact changes resolution. Open Logic → KB and run:

```prolog
resolve_frames("brew a ristretto", passive, [], Frames), member(Result, Frames)
```

You get a typed intent frame:

```prolog
frame(intent(ns(skill), name(espresso_dial_in)),
      [slot(name(query), value(text(ristretto)), origin(utterance))],
      complete)
```

Notes on the shape:

- `a` disappeared — the normalizer strips filler words before resolution.
- `origin(utterance)` records where the slot value came from (you will see
  `follow_up` and `correction` when dialogue continues).
- The bare utterance `brew` resolves to `missing([query])` — an *open*
  frame. Answer "ristretto" in a follow-up and the frame completes with
  `origin(follow_up)`; say "actually a lungo" and it becomes a
  `correction` that supersedes the previous frame. Say "cancel" and the
  frame is cancelled without executing anything.
- `ns(skill)` means *your* namespace. No capability runs just because a
  frame resolved — resolution is pure selection; execution is a separate,
  typed layer.

Stock rest-skill words project the same shape: "weather berlin" resolves to
`{skill, noaa_weather}` with `query = berlin`. Your skill is a first-class
citizen of the same grammar.

## 2. Build the expert

Workspace → Logic → **Expert** walks you through: expert name, evidence
keys, conclusion. It generates ordinary Prolog — no hidden format — which
you can then edit in the IDE. Here is the full source if you prefer writing
it directly; call it `espresso_expert.pl`:

```prolog
% Espresso dial-in coach.
% Evidence: one shot log per session.
%   dose_g    - ground coffee in the basket (grams)
%   yield_g   - espresso out of the cup (grams)
%   time_s    - shot time from pump start (seconds)
%   taste     - sour | balanced | bitter | weak
%
% Conclusion: the next adjustment to dial the shot in.

ratio(Session, Result) :-
    shot(Session, dose_g(Dose), yield_g(Yield), time_s(_), taste(_)),
    Dose > 0,
    Result is Yield / Dose.

% Underextracted: sour + fast shot -> grind finer.
adjustment(Session, grind_finer) :-
    shot(Session, _, _, time_s(Time), taste(sour)),
    Time < 25.
% Overextracted: bitter + long shot -> grind coarser.
adjustment(Session, grind_coarser) :-
    shot(Session, _, _, time_s(Time), taste(bitter)),
    Time > 32.
% Weak: low ratio -> raise the yield, keep the grind.
adjustment(Session, longer_ratio) :-
    shot(Session, dose_g(_), yield_g(Yield), _, taste(weak)),
    Yield < 18.
% Balanced between 1:2 and 1:3 in the window: hold.
adjustment(Session, hold) :-
    ratio(Session, R),
    R >= 2.0,
    R =< 3.0,
    shot(Session, _, _, time_s(Time), taste(balanced)),
    Time >= 25,
    Time =< 32.

explanation(Session, Result) :-
    (   adjustment(Session, Move) ->
        ratio(Session, R),
        Result = diagnosis(Session, adjustment(Move), ratio(R))
    ;   Result = diagnosis(Session, adjustment(log_more_evidence), ratio(unknown))
    ).
```

Feed it one shot of evidence:

```prolog
shot(morning, dose_g(18), yield_g(36), time_s(18), taste(sour)).
```

Then ask the expert (Logic → KB):

```prolog
explanation(morning, Result)
```

```prolog
diagnosis(morning, adjustment(grind_finer), ratio(2.0))
```

Why this shape matters:

- **Evidence is data.** `shot/5` facts are your shot log; add them one per
  brew, or generate them from a workspace rule.
- **The conclusion is a term, not a side effect.** `explanation/2` returns
  structured data that Zara can render, log, compare against policy, or
  hand to a typed capability adapter — model output never becomes authority
  here because there is no model. `reasoning_kind = symbolic` experts are
  auditable to zero LLM calls.
- **Every conclusion is explainable.** The rules that fired *are* the
  explanation; nothing is hidden in weights.

## 3. Make the intent and the expert meet

The frame `{skill, espresso_dial_in}` is now part of your vocabulary; the
expert lives in the same runtime. Wire them with a small bridge predicate
in `espresso_expert.pl`:

```prolog
% One entry point for the assistant surface: query text in, diagnosis out.
espresso(Result) :-
    resolve_frames("brew", passive, [], Frames),
    member(Frame, Frames),
    Frame = frame(intent(ns(skill), name(espresso_dial_in)), _, _),
    explanation(morning, Result).
```

Query `espresso(Result)` and you have an intent-driven expert call that is
fully deterministic, offline, and inspectable in the Graph pane
(`espresso/1 → explanation/2 → adjustment/2`, `resolve_frames/4` pointing
into the shared core).

## 4. Where the seams are

- **More verbs for the same skill:** add facts
  (`declared_python_skill_intent(dial, espresso_dial_in, rest).` — now
  "dial a lungo" resolves too).
- **A second expert:** repeat step 2 with different evidence keys; experts
  are plain Prolog and can call each other.
- **Automation side effects:** expert conclusions stay data. If you want a
  conclusion to *do* something on the phone (start a 30-second timer plan,
  log to a file through a supported adapter), that belongs to the typed
  automation grammar — see [`tutorial-automation.md`](tutorial-automation.md).
- **Server-side life:** the same `resolve_frames/4` runs on your
  `zara-server` (SWI-Prolog). A skill declared on the desktop KB resolves
  identically in Local mode on the phone — one vocabulary, two engines,
  verified byte-identical by the cross-runtime parity harness.

## 5. Boundaries worth knowing

- Skill names and verbs are bounded lowercase atoms; queries bind `Result`;
  the query boundary rejects file/process/assert/metacall predicates — your
  workspace is a logic sandbox, not a shell.
- Custom skills project frames with a `query` slot; skills that need a
  different slot shape (like the built-in `schedule_todo`, which uses
  `task`) declare it in the KB instead of the workspace.
- Frames never execute. If a capability is unavailable, the plan says so
  explicitly — the frame stays complete while the *execution plan* carries
  `unavailable(...)`.

The full frame contract (slots, status semantics, wire format) is
`docs/intentframe-contract.md`; the expert protocol is
`wiki/expert-protocol.org`.
