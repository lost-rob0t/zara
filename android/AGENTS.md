# AGENTS.md — Zara Android

This file supplements the repository root `AGENTS.md` for all work under `android/`.

## Canonical UI authority

Before changing Android UI, navigation, feature surfaces, screenshots, or theme code, read:

1. `android/DESIGN.md`
2. `android/design/reference-2026-09-07.svg`
3. GitHub epic #648 and the specific child issue being consumed

The reference is now **frozen implementation input**. Do not continue treating it as an external mockup or optional inspiration.

## Worker rule

Android workers are expected to move the app toward the frozen reference while implementing real behavior behind the visible surfaces.

Do not:

- preserve the current plain bottom-navigation Material shell merely because it already exists;
- create a ChatGPT clone;
- render fake feature buttons without behavior or an explicit disabled state tied to an issue;
- hide Prolog/Logic as an internal-only concern;
- add an Android-only plugin runtime, scheduler, task engine, authority layer, history owner, or second symbolic runtime;
- wait for a hypothetical Prolog-RLM abstraction before proving a needed product contract in Zara.

## Zara-first, Prolog-RLM reuse

For missing reusable symbolic/runtime capabilities:

1. implement the smallest coherent product behavior in Zara with RED-first tests;
2. identify the domain-neutral seam from executable behavior, not speculation;
3. open/update a focused `lost-rob0t/prolog-rlm` issue linking to the Zara issue and concrete implementation/tests;
4. keep Android/Compose/product policy in Zara;
5. later replace Zara-local generic logic with the upstream reusable contract when it is green and compatible.

A Prolog-RLM issue must not become a blocker for Zara UI/product progress unless Zara literally cannot implement the behavior safely without the missing runtime primitive.

## Docs truth gate

`android/docs/` is the user-facing documentation set (hub + tutorials:
using the app, designing intents/experts, automation). Tutorial claims
must map to shipped, tested behavior — no invented screens, no aspirational
grammar, no stale flows.

When a change touches any of these surfaces:

- the automation grammar or aliases (`AndroidAutomation.kt`,
  `AndroidAppAliases.kt`, `WebSearchAdapter`),
- resolver/intent behavior (`modules/intent_frames.pl`, `kb/intents.pl`),
- shipped UI flows, modes, settings, or diagnostics,

update, in the same change: the relevant `android/docs/` tutorial,
`wiki/android-automation.org` (and sibling wiki pages), and the
`AndroidAutomationCatalog` grammar comment and examples.

`DocsConformanceTest` enforces this mechanically as part of the app unit
gate: every action inside a fenced ```prolog block in `android/docs/*.md`
must be in `AndroidAutomationPlanParser.actionNames`; every alias must be
in the reviewed alias tables; every plan name referenced by docs must be
defined by the docs themselves or the in-app catalog; the catalog grammar
comment must stay complete. Prose may demonstrate fail-closed invalid
examples (invalid actions, raw package ids) — fenced teaching blocks
cannot. Never weaken the gate to make stale docs pass; fix the docs or
the code, in the same commit.

## Screenshot gate

Every Zara change must retain deterministic screenshot evidence from **both Android and desktop** at the exact reviewed source SHA. This is a repo-wide regression gate, not a visual-issue-only requirement. Non-UI changes still capture canonical smoke states so incidental layout, startup, theme, navigation, or integration regressions remain visible.Android CI must boot the candidate APK, exercise real native surfaces, emit a manifest plus PNGs, and pass the dual-surface evidence validator together with the desktop fixture manifest. A synthetic pull-request merge SHA must never be substituted for the reviewed head SHA.

For visual Android work, include every state required by `android/DESIGN.md` that the issue touches in addition to the canonical smoke matrix.

Review screenshots for:

- hierarchy against the canonical reference;
- composer visibility with IME;
- density and wasted space;
- drawer geometry/history placement;
- empty-state collapse after first turn;
- readable long messages/code;
- theme-token correctness;
- minimum-width/font-scale/accessibility failures;
- local/offline versus remote status clarity.

Do not claim visual completion from Compose tests alone.

## Doubled test-depth gate

Behavior-changing Android work must be tested through at least two distinct layers before the repository-wide gates run. Prefer a focused unit/contract test plus an integration, emulator, E2E, persistence, or system-level test. Re-running the same assertion does not count as a second layer.

Add negative and recovery coverage wherever the changed behavior has meaningful failure modes, including permission denial, offline/unavailable services, malformed Prolog effects, restart/persistence boundaries, races/timeouts, lifecycle transitions, migration/compatibility, and shared desktop/Android parity. The normal Android/Wear gate, the booted-emulator screenshot acceptance pass, the cross-platform evidence validator, and the independent deep-regression matrix all need to be green for the exact candidate head.

## Implementation order

Unless issue dependencies say otherwise, prefer this order:

1. shared semantic theme/component primitives;
2. app shell + drawer + navigation state;
3. chat empty/active states + compact composer;
4. Logic/source inspection;
5. Voice/Remote/Diagnostics restyle and state projection;
6. Projects;
7. Scheduled;
8. Plugins;
9. Themes/settings polish;
10. accessibility, screenshot matrix, real-device hardening.

Keep each slice independently testable and usable. Preserve #622 offline-first behavior and all root repository security/runtime invariants.
