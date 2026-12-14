# Zara Android — the full tutorial

From an empty phone to a working local symbolic assistant, remote connection,
voice, and on-device logic. Every step maps to a real screen in the shipped
app.

## 1. Install

Zara Android ships as a sideloaded APK — there is no Play Store listing.

1. Pick a channel:
   - **Immutable release**: published only from an explicit `v*` tag whose
     name matches `version.properties` after promotion. Each release carries
     the release-signed APK (canonical ids, label "Zara"), a checksum, and a
     provenance manifest. This is the mainlined daily app.
   - **Rolling `android-latest`**: the newest green `master` build.
     Debug-signed under `.debug` application ids and labeled "Zara Debug",
     so it installs side-by-side with the mainlined app instead of
     replacing it.
2. Install: open the APK on the phone and confirm the sideload prompt
   (Settings → Apps → Special access → Install unknown apps, once).
3. The install produces separate launchers: **Zara** (the assistant),
   **Zara Automation** (the Prolog automation surface), **Zara Watch Setup**
   (Wear pairing), and the Zara Code Editor where built.

Version state lives in the repository's `version.properties`
(`zara.version`, `android.versionCode`); inspect the machine-readable
context with `python scripts/version-context.py --format json`. A rolling
build and an installed release never silently replace each other: if an
older development build was signed with a different debug key, uninstall it
once (`adb uninstall ai.zara.app`) before installing the current APK.

Minimum device: Android 10 (API 29, `minSdk`). Build it yourself with
`nix develop ./android -c bash scripts/test-android.sh`; the debug APK lands
at `android/app/build/outputs/apk/debug/app-debug.apk`.

## 2. First launch — pick a mode

Settings → **Runtime & local AI** owns routing:

| Mode | What runs | Network |
|------|-----------|---------|
| **Auto** | Local symbolic runtime when capable; remote when configured | as needed |
| **Local** | Embedded Trealla Prolog only | none — fully offline |
| **Remote** | Your `zara-server` over authenticated ZARA/1 | LAN/TCP |

Start in **Local**. The local mode gives you the Prolog workspace, the Logic
studio, deterministic intent frames, and safe device actions with zero
network. Local failures never tombstone the app: per the offline-first
contract, a broken remote connection leaves local symbolic capability
usable.

The same screen hosts the **Local AI** model manager: verified `.litertlm`
imports (document picker → SHA-256 verified copy into app-private storage),
explicit load/select/unload, and the on-device embedding toggle. Opening the
screen never changes routing or loads anything implicitly.

## 3. The shell

Three left menus; no bottom navigation bar.

- **Chat** — `Chat | Voice` tabs.
- **Workspace** — `Logic | Health | Projects | Scheduled` tabs.
- **Settings** — a grouped overview that opens focused child screens:
  Runtime & local AI · Connection · Permissions · Appearance · Plugins ·
  Chat import · Updates · Diagnostics · About.

On a window at least 600dp wide the drawer becomes a persistent left rail.
Each menu remembers its last selected route. Back closes the drawer first,
then returns from a child screen to its menu root, then to Chat. Drafts,
forms, and scroll positions survive route changes and process recreation.

Honest placeholders: Projects, Scheduled, and Plugins tabs are wired to
their tracking issues and explain their state; pinned/recent conversation
history is an explicit unavailable placeholder until its backend lands.

## 4. Chat

The chat surface is the primary destination. Before the first turn it shows
the symbolic home (sigil, bounded runtime labels, action tiles); after the
first real turn the decoration collapses and messages own the viewport.

- Type into the compact composer — it stays reachable with the keyboard open.
- In Local mode your text resolves through the deterministic intent-frame
  resolver (`resolve_frames/4`, contract `ZARA-SEMANTIC/1`): utterances
  become typed frames (`device.timer.set`, `web.search`, `app.open`,
  `skill.…`) with slot origins and dialogue status. Bare requests open a
  clarification ("set a timer" → *missing duration*), corrections supersede
  the open frame, "cancel" cancels it. Nothing executes during resolution.
- A failed turn renders one structured error card (subsystem, typed code,
  connection state, recovery actions) with **Copy error details** attaching
  an immutable `ZARA-CHAT-ERROR/1` snapshot.
- The footer always states mode, authentication, and transport truth
  separately (`REMOTE • AUTHENTICATED • CONNECTED • SYMBOLIC`); a valid
  identity is never presented as a live connection.

## 5. Voice

The Voice tab exposes real state, not decoration: mic permission, listening,
partial and final transcript, assistant audio playback, and the
local-versus-remote voice path. The large circular action is a state
control (start/cancel/barge-in where supported). Grant the microphone in
Settings → Permissions — opening the screen requests nothing; requesting is
an explicit action.

## 6. Remote — connect to your own server

The phone talks `ZARA/1` over ZeroMQ with CURVE encryption and server-key
pinning. On the machine running `zara-server`:

```sh
# while the service is stopped:
zara-server --security-dir /path/private --security-init
zara-server --security-dir /path/private --security-show-public-key
# start with an authenticated TCP listener for the phone:
zara-server --remote-endpoint tcp://<LAN-IP>:6060 --security-dir /path/private
# enroll the phone's public key:
zara-server --security-dir /path/private \
  --security-enroll-key <Z85-KEY> --security-device-id <DEVICE-ID>
```

On the phone, Settings → **Connection** holds identity, boxes, endpoint,
server pin, remote budgets, and Connect in one place. Rules that matter:

- A changed server key **fails closed**. "Change trusted server key"
  requires you to paste the explicit replacement key and drops the old
  session.
- "Enrollment ready" on the phone means local identity + pin only — not
  server-side authorization, and not a live connection.
- "Remote budgets" control how long the phone waits for ZARA/1
  acknowledgements (default 15000 ms) and how long the turn event stream
  may stay silent between events (default 60000 ms). Both are stored as
  Prolog facts in the device workspace (`zz-remote-budgets.pl`) and apply
  on the next connect. Slow LLM turns stream assistant text live instead
  of timing out.
- The **BOXES** section stores named SSH boxes for reaching a daemon
  off-LAN. Connect on a box starts an SSH local-port-forward tunnel and
  points the phone at `tcp://127.0.0.1:<assigned port>`; Disconnect stops
  the tunnel. The tunnel provides SSH reachability only: identity, server
  pin, and CURVE/ZAP trust apply to the tunneled endpoint exactly as to a
  direct one, and no passwords are stored on the phone. The **Direct
  endpoint** field remains for LAN connections.
- Remote failure degrades to local capability instead of killing the app.
- Reconnect restores the persisted session (`session.restore.*`) and stale
  frames from previous generations are fenced, recorded, and dropped.

## 7. Workspace — Logic, the Prolog studio

Workspace → **Logic** is a first-class product surface: the effective
runtime configuration, user facts, intent rules, plugin rules, and sources —
plus the studio with six panes:

| Pane | What it does |
|------|--------------|
| **IDE** | Edit workspace sources (facts, rules, config, automation plans); save analyzes the source, then recreates the runtime and consults the whole workspace. |
| **Expert** | Guided builder for expert systems: name, evidence keys, conclusion → generates ordinary readable Prolog (decision predicate + explanation predicate). |
| **Syntax** | Source analysis: syntax diagnostics with file/line provenance. Fix diagnostics before Save & reload; the last green runtime stays authoritative until a complete replacement loads. |
| **KB** | Query boxes. Queries must bind `Result`; file, process, dynamic-database, meta-call, and arbitrary consult predicates are rejected by the query boundary. |
| **Graph** | Predicate dependency graph derived from your source (see which predicate calls which). |
| **Learn** | The built-in tutorial (facts → rules → backtracking → expert systems → configuration), runnable against your own workspace. |

The workspace is yours: `family.pl`, `config.pl`, `android_automation.pl`,
and anything you add. Saving never uploads anything anywhere; remote
connection does not implicitly sync the workspace.

**Health** is the Samsung Health integration surface (see
`wiki/android-samsung-health.org` for the adapter contract).

## 8. Diagnostics that respect you

Settings → **Diagnostics** exports `ZARA-LOCAL-DIAGNOSTICS/2`: a
deterministic text + canonical JSON bundle with a `primary_failure` block,
remote/protocol context, voice stage states, and a correlated timeline.
Protocol records carry metadata only — never payloads, credentials, audio,
or prompt text. Clearing Diagnostics clears global records; snapshots
retained on a failed chat message stay until you delete the conversation.

## 9. Wear and device integrations

- **Wear OS**: run **Zara Watch Setup** on the phone; the full procedure
  lives in `wiki/android-watch-install.org` (wireless debugging pairing,
  APK install, signer continuity rules).
- **Termux** *(optional, experimental)*: `android/termux-bridge/` can onboard
  Termux integration (RUN_COMMAND permission + `allow-external-apps`
  probe) for users who want a Linux userspace on-device. This is **not**
  the product path for device control — the automation roadmap goes
  through Zara's own wireless-debugging connection instead (see
  `android/docs/tutorial-automation.md`).
- **Samsung/SmartThings**: modeled as explicit capability adapters
  (`wiki/android-samsung-health.org`), routed through the normal
  authorization model — never as hidden side effects of chat parsing.

## 10. Updates

Settings → **Updates** performs the verified APK download/install flow.
Immutable releases require the matching `v*` tag and are signed with the
release key; `android-latest` moves with green `master` and is signed with
the update-compatible debug key. Each build is offered only the channel it
can install (the debug side-by-side app rolls master, the mainlined app
takes versioned releases), and the updater refuses packages whose signing
certificate or checksum does not match the release metadata.

## 11. Chat import

Settings → **Plugins** → the *zara-chat-import* card → **Import chat
history** (or Settings → **Chat import** directly) walks a consent-gated
flow: pick a chat export (ChatGPT, Claude, Discord, opencode) through the
Android document picker, review the daemon's preview (conversation count,
date window, model eras, masked account email), acknowledge consent, deselect
any conversations (do-not-remember rows start excluded), then run the import
and read the report — including a forget affordance for partial results and
a consent-gated purge. The archive streams straight through to the paired
desktop runtime in bounded chunks; nothing is copied onto the phone. Every
failure names its next action, and an interrupted import reports as failed
with a recovery hint — never as a silent half-import. Imports run in the
desktop Zara runtime; the phone needs a connected desktop runtime that
supports the import transport.

## Where to go next

- Design your own intent + expert: [`tutorial-intent-expert.md`](tutorial-intent-expert.md)
- Automate the phone (Chrome walkthrough): [`tutorial-automation.md`](tutorial-automation.md)
- Architecture and protocol truth: `wiki/android.org`, `docs/server.org`
- UI acceptance harness: `android/integration/README.md`
