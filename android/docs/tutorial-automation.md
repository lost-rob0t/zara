# Zara Android automation — from "open Chrome and search" to full device control

Zara's automation system is how the assistant acts on your phone. Its
architecture is one sentence:

> **Prolog selects typed actions; Android executes them.**

The Prolog runtime never sees a package name to launch, a raw Intent, a
shell, or a reflection API. It produces a bounded list of closed, typed
actions; reviewed adapters turn them into Android effects. That is what
makes it safe to let a symbolic rule engine touch a device — and, layered
over the tiers below, it is also what lets Zara do *anything on Android*:
not by making the grammar unsafe, but by making every tier reachable
through an explicit, Android-owned grant that only you can give.

## The three tiers (+ the system tier on the roadmap)

| Tier | Grant (Android-owned) | Actions | Reach |
|------|-----------------------|---------|-------|
| **Device intents** | none | `open_app`, `open_uri`, `app_search`, `web_search` | Launch reviewed apps and URIs, in-app searches, deterministic web search in a chosen browser |
| **Accessibility** | Zara AccessibilityService (you enable it in Android settings) | `ui_click`, `ui_set_text`, `ui_scroll_forward`, `global_action` | Drive any app's UI by text/view-id/description; Back/Home/Recents/Notifications |
| **Wireless ADB** | Wireless debugging pairing (you pair it) | `adb_tap`, `adb_swipe`, `adb_text`, `adb_key`, `adb_wait` | Input injection anywhere on the device, bounded keys, PNG screencap |
| **ADB system** | the same wireless debugging pairing — nothing new to install | `adb_settings_put(Namespace, Key, Value)`, `adb_svc(Service, State)` — more families (permissions, display, bounded logcat) land as reviewed follow-ups | OS-level control: system settings and service toggles |

The union of the tiers is total device control, unlocked tier by tier.
Every tier is fail-closed: plans stop at the first unavailable action,
report exactly where, and Prolog rules can never self-grant access — the
Automation surface opens Android's own grant screens, and *you* flip the
switch.

## 1. Open the Automation surface

Zara Automation is its own launcher icon (separate task from the assistant,
so automation never interrupts a conversation). First open seeds the
`android_automation.pl` demo source into your workspace — the YouTube
examples plus the grammar reference in comments. If you already created
that file yourself, nothing is overwritten; you manage it in Logic → IDE.

## 2. The plan: launch Chrome and search for *zara project*

This is the tutorial's worked example. In Logic → IDE, add to
`android_automation.pl` (or any workspace source):

```prolog
automation(chrome_search_zara,
    actions([
        web_search(chrome, "zara project")
    ])).
```

One action. Then run it: the Automation screen's **Chrome · zara project**
button invokes the plan by name.

What happens, end to end:

1. The runner queries the local Trealla runtime:
   `automation(chrome_search_zara, Result)`.
2. Your plan binds `Result = actions([web_search(chrome, "zara project")])`.
   The parser accepts only the closed action grammar and rejects anything
   else — a raw package id (`web_search(com.android.chrome, …)`), unquoted
   text, unknown actions, or more than 32 actions all fail closed.
3. `WebSearchAdapter` validates the alias (`browser` or `chrome` — the
   reviewed web-search set), bounds the query (≤ 512 bytes, no control
   characters), and builds the deterministic URL
   `https://www.google.com/search?q=zara%20project` (percent-encoded,
   normalized through the URI policy — http/https only, no userinfo or
   fragments).
4. `AndroidWebSearchLauncher` resolves `chrome` → its reviewed package,
   picks the first installed candidate, targets it explicitly
   (`setPackage`), and starts a `VIEW` intent — **Chrome opens with the
   results for *zara project***. No special access is required for any of
   this.

If Chrome is not installed the action fails with a typed `unavailable`
error instead of silently opening a different app. Alias `browser` is the
fallback-friendly variant: it resolves Samsung Internet → Chrome → Brave →
Firefox, first installed wins.

Variants of the same plan:

```prolog
% Default-browser search (opens whatever reviewed browser is installed).
automation(zara_project_search,
    actions([web_search(browser, "zara project")])).

% Two-step, no special access: launch the browser, then a URI.
automation(zara_project_github,
    actions([
        open_app(chrome),
        open_uri("https://github.com/lost-rob0t/zara")
    ])).
```

To search a private SearXNG (or any other engine) instead of Google, use
`open_uri` with the engine's search URL — `open_uri` opens your default
browser, so if Chrome is your default this still lands in Chrome:

```prolog
automation(zara_project_searx,
    actions([
        open_uri("https://searx.example/search?q=zara+project")
    ])).
```

> Heads-up: `web_search`'s engine URL is fixed to Google Search in v1; a
> configurable engine is future work. `open_uri` is the general escape
> hatch for any http(s) URL today — normalized through the URI policy
> (no userinfo, no fragments, ≤ 2048 bytes).

## 3. Tier two: drive Chrome's UI with Accessibility

The device tier *searches*; the accessibility tier *operates*. Type into
Chrome's address bar without any URI at all:

```prolog
automation(chrome_omnibox_zara,
    actions([
        open_app(chrome),
        ui_click(description("Search or type web address")),
        ui_set_text(view_id("com.google.android.chrome:id/url_bar"),
                    "zara project"),
        adb_key(enter)
    ])).
```

Reading the plan:

- `ui_click`/`ui_set_text` take a selector: `text("visible label")`,
  `view_id("package:id/view")`, or `description("accessibility label")`.
  Labels are Chrome-version specific — inspect the real hierarchy with
  `adb shell uiautomator dump` or desktop's `android_adb_ui_tree` tool and
  pick stable selectors.
- Typing into the omnibox does not submit it; there is no accessibility
  key-press action in v1, so the plan finishes the job with the ADB tier's
  `adb_key(enter)`.

**Granting access:** run the plan; the runner returns `NeedsAccess` *before
executing* the first accessibility action, Zara opens Android's
Accessibility settings, and **you** enable the Zara service. On return Zara
re-checks the platform state; run the plan again. The same flow covers the
other special accesses reported on the Automation screen: Assistant role,
Usage access, Modify system settings, Draw over other apps. Capabilities,
never implied grants.

## 4. Tier three: Wireless ADB — input anywhere

With wireless debugging paired (Settings → Developer options → Wireless
debugging), the ADB family gives you bounded, typed input injection:

```prolog
automation(chrome_omnibox_adb,
    actions([
        adb_key(home),
        adb_tap(540, 1700),
        adb_wait(400),
        adb_text("zara project"),
        adb_key(enter)
    ])).
```

- Coordinates are bounded (0–16384) and **device-specific** — measure them
  once for your screen and keep them in a comment.
- `adb_key` accepts only `back, home, enter, recents, tab, escape, delete,
  up, down, left, right`.
- `adb_text` is restricted by the native adapter to shell-safe characters.
- `screenshotPng()` captures the screen through bounded binary ADB with PNG
  signature validation — the primitive behind desktop's vision loop.

ADB actions run only while Zara already owns the authorized wireless
debugging connection; pairing and debug authorization remain explicit
Android-controlled steps.

**System commands over the same connection.** Two typed command families
ship today, both runnable from the Automation screen's *System* demo
buttons:

```prolog
% Keep the screen awake while charging (Settings → System → Developer-ish
% toggle, scripted deterministically).
automation(stay_awake,
    actions([
        adb_settings_put(global, stay_on_while_plugged_in, "1")
    ])).

% Turn Wi-Fi off without leaving your current app.
automation(wifi_off,
    actions([
        adb_svc(wifi, disable)
    ])).
```

Rules for the system family:

- `adb_settings_put(Namespace, Key, Value)` — namespace is
  `system | secure | global`; keys are bounded lowercase dotted atoms;
  values are bounded shell-safe strings (no spaces, quotes, `$`, `;`,
  backticks, pipes).
- `adb_svc(Service, State)` — service is `wifi | data`; state is
  `enable | disable`.
- Nothing is ever interpolated into a shell: the adapter builds fixed
  command strings from the typed values and rejects anything outside the
  alphabets above.

## 5. Plans fail honestly

`automation(Name, actions([...]))` executes top to bottom:

- **`Completed`** — every action ran.
- **`NeedsAccess(plan, index, access)`** — the plan stopped *before* the
  first action needing a grant you haven't given.
- **`Failed(plan, index, code)`** — action `index + 1` failed with a typed
  wire code (`unavailable`, `permission_denied`, `invalid_arguments`, …).

Unknown actions, oversized text, control characters, raw package names,
Intents, and shell commands never parse. `automation/1` must resolve to
exactly one plan. Nothing silently falls back.

## 6. Keep plans in your dotfiles: Git template import

The Automation screen clones a public HTTPS Git repository (shallow, via
JGit, no hooks) and imports Prolog config through the transactional
workspace importer:

- manifest: `zara-template.properties` or `.zara/config-template.properties`
  (`version=1`, `name=…`, `org=path/to/file.org` and/or
  `directory=path/to/prolog`);
- no declaration → the canonical dotfiles layout
  `.config/zarathushtra/android/*.pl`;
- Org files tangle only explicit `prolog` blocks with
  `:tangle basename.pl`;
- generated Prolog is analyzed at the boundary: initialization, process,
  file, meta-call, and dynamic-db predicates are rejected; only reviewed
  declarative directives (`zara_schema/3`, `op/3`) pass;
- the imported HEAD SHA is recorded, and a failed reload restores the prior
  workspace.

## 7. Desktop supervision loop

Desktop Zara ships an optional `android-adb` plugin (read-only discovery,
UI tree, screenshots; state-changing actions through canonical interactive
approval) with an observe → decide → act → verify vision loop governed by
`android_vision_policy/1`. `disabled` and `observe_only` reject mutations;
`confirm_each_action` allows one typed mutation per approval. See
`wiki/android-automation.org` for the full desktop-side contract.

## 8. The system tier — where it goes next

The system tier rides the **wireless debugging connection Zara already
owns** — no third-party app, no second toolchain, nothing new to install.
It shipped with two reviewed families (settings and service toggles,
section 4 above). The remaining families land the same way, each as a
typed, allowlisted, bounded action — never a shell string:

- runtime permissions (`pm grant`/`pm revoke`) — under design review,
  deliberately not shipped yet: self-granting Zara persistent privileges
  would amplify authority beyond the ADB session;
- direct component starts (`am start`) — overlaps `open_app` unless it
  grows a reviewed component registry;
- display (`wm` density/size) and bounded diagnostics (`logcat -d`).

This deliberately replaces the earlier Termux plan. Termux would have
required every user to sideload a second terminal app, grant a special
permission to a bridge, and hand-edit `allow-external-apps` in Termux's
properties — a hostile setup chain for capability that the existing ADB
connection already reaches. (`android/termux-bridge/` remains in the tree
as an optional experimental integration, not the product path.)

## Rules that never change

1. Prolog never receives `adb shell`, Intents, package managers, or
   executables — only typed action terms.
2. Adapters are reviewed and closed; unknown actions fail closed.
3. Every special access is Android-owned and user-granted; Zara re-checks
   on resume.
4. Local automation power never silently expands the remote `ZARA/1`
   capability enum — protocol expansion is its own schema/version change.
5. Plans are bounded (32 actions; bounded atoms, texts, coordinates,
   durations).
