# Zara Android documentation

Zara Android is the native Android client of the Zara symbolic assistant. It
is a client of the same runtime architecture as Linux — not a second,
mobile-only assistant. It runs a portable Prolog subset locally through an
embedded Trealla runtime, connects to your own `zara-server` over an
authenticated, key-pinned channel, and keeps working offline in Local mode.

Documentation map:

| Document | Read it to |
|----------|------------|
| [`tutorial.md`](tutorial.md) | Install, first launch, modes, chat, voice, Logic studio, settings, diagnostics — the full user tutorial. |
| [`tutorial-intent-expert.md`](tutorial-intent-expert.md) | Design your own intent and a unique expert system on-device, step by step. |
| [`tutorial-automation.md`](tutorial-automation.md) | Automate the phone with typed Prolog plans — includes the full "launch Chrome and search for *zara project*" walkthrough. |
| [`../DESIGN.md`](../DESIGN.md) | The frozen UI design authority (Outrun reference, tokens, shells). |
| [`../integration/README.md`](../integration/README.md) | The UI acceptance harness that produces screenshot/hierarchy evidence. |

## Feature truth

This documentation describes shipped behavior. The app is actively evolving;
surfaces that are not implemented yet are explicit placeholders in the UI
(Projects, Scheduled, and Plugins tabs explain their state rather than
rendering fake features). Do not trust any third-party description of Zara
Android over this directory, and do not add tutorials for behavior that does
not exist — the docs-truth gate in [`../AGENTS.md`](../AGENTS.md) treats
stale or invented tutorial claims as a build failure.

## The one-sentence security model

Prolog selects typed data; Android executes it. Every capability that lets
Zara act on the phone — launching apps, driving the UI, injecting input,
running commands — is granted by you, the device owner, through Android's
own permission surfaces, and every action grammar is closed and bounded.
