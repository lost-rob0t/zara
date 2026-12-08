# Zara Changelog

This is the canonical user-facing changelog for Zara. Entries describe behavior that has landed on `master`; workers update this file in the same change that lands user-visible behavior or release-facing fixes.

## Unreleased

### Added

- Zara now ships a Prolog-native project ledger: projects get durable namespaced knowledge plus an IDEA/BUG/TODO/NEXT/STRT work lifecycle stored entirely as Prolog fact files. Bugs are weighted and outrank feature todos, starting a task requires a worktree claim (so an agent fleet can't double-claim), queue order is symbolic, and contradictory knowledge facts create explicit conflicts instead of silently overwriting. See `wiki/project-ledger.org`.

### Changed

- CI now tiers its testing instead of running the whole battery four to five times per change. Every push runs a fast tier (deterministic phases, the pytest suite sharded six ways across parallel jobs, and the daemon-lifecycle security scripts) that reports in roughly half an hour; the heavy battery (hash-seed matrices, sandboxed suite re-run, packaged builds, microphone stacks, emulator device acceptance, formal gates) moved to a scheduled nightly workflow with the same failure reporting as the push tier; and releases keep gating on the full battery via the unchanged single `scripts/test-all.sh` command. See `wiki/ci-test-tiering.org`.
- Pairing is rebuilt around where the daemon actually lives: a Zara on the same host pairs itself out-of-band with no ceremony, and the manual QR / OTP-code / URI flow exists only for pairing to a daemon on a remote host. `zara pair` gained `qr` (default; QR art plus the plain `zara://pair/v1` URI, which is now always printed instead of being hidden behind the QR), `desktop` (URI plus one-time code for desktops and other services), and `code` (6-digit OTP pairing on endpoint port + 1, `--pairing-port` to override); `zara pair-client --code CODE --server HOST:PORT` pairs a remote desktop or service without pasting a URI. The OTP code is 6 digits (typed as `123-456`), generated from the secrets CSPRNG and compared constant-time; three wrong codes lock the pairing session and the host says so, and every claim attempt is time-bounded instead of hanging until the session clock runs out.

### Fixed

- A long multi-line `[agent] system_prompt` in config.toml no longer crashes startup (or the TTS plugin) with "File name too long": inline prompt text containing newlines or exceeding 512 characters is treated as prompt text, never probed as a prompt-file path.
- CI spawn-heavy tests no longer time out on the shared git-server runners: the fork-storm join window (8s→60s), the security-admin client socket timeout (1s→10s), the packaged-entrypoint shutdown wall (60s→300s), context-summary drain waits (1s→30s, subprocess 60s→300s), installed-restart walls (120s→300s, 45s→120s), and the CLI context runtime fixture (5s→60s) are all widened on remote failure evidence from runs 415/416/423/424, with no assertion weakened — and CI failure reports now dump the runner's actual ceilings (CPU, memory, cgroup pids) into issue #383 so the next red comes with numbers.
- The desktop no longer starts up unpaired on its own machine: an unpaired same-host desktop or service enrolls its own CURVE identity through the owner-local security-admin control socket the moment it needs daemon credentials, so the desktop app works immediately after daemon startup instead of waiting for a manual pairing dance.
- `zara pair` finally works against `--remote-endpoint` daemons: host pairing now reaches the live owner-local admin socket through the runtime-lease gateway location when the security-dir socket is not the live one (issue #1539).

- Android voice mode no longer crashes on entry: the shared UI library now runs the same Compose compiler as the app, so the voice orb's generated signature matches what the app compiled against instead of dying with NoSuchMethodError the moment the voice surface composes.
- The Android chat mic no longer disables itself after one use: dictation ending on its own (final result, no-speech timeout, or recognizer error) now reaches the composer through a controller callback, so the button re-arms for the next press instead of staying stuck on "Stop dictation".
- The Android chat composer stays put when the keyboard opens: the main activity now resizes for the IME instead of panning the whole window, so the prompt remains docked above the keyboard rather than drifting to mid-screen.
- The Android chat screen shows one menu again: the Chat|Voice tab bar is gone (Workspace keeps its tabs, Settings keeps its grouped overview), and voice mode is entered through the composer's voice button.
- The Android chat composer is a full-width bordered prompt box: the input owns the width (up to four lines) with the mic, symbolic toggle, voice, and send controls inside the container instead of squeezing the field between floating icons.

- The Forgejo CI gate can now actually finish: the monolithic `test` job chained test-all, the flake check (which re-runs the whole pytest suite), formal verification, packaged builds, and screenshots into one job that the runner hard-kills at its 3-hour wall — so master was ungreenable no matter what landed. The job is now staged (`test`, `flake-gates`, `package-gates`, each with its own budget under the wall), the deep-regression job's 90-minute timeout was raised to match the cold-store suite it runs, and the Android release workflow reports build failures to the CI evidence issue instead of failing invisibly.
- Back-to-back voice tasks no longer race a zombie turn: when a daemon turn times out, the wake listener now cancels it (and stops its playback) before listening again, so the next spoken task starts clean instead of interleaving with the abandoned turn's late output or clobbered bookkeeping.
- The desktop chat viewport no longer drifts upward while typing: the conversation stays pinned to the bottom as the composer grows or replies stream in, streaming no longer yanks the view away when you scroll up to read history, and returning to the bottom re-pins it.
- The desktop composer now grows with soft-wrapped long lines (not just explicit newlines), expands up to roughly eleven lines before capping, and shrinks back after clearing.
- Typing in the desktop chatbox no longer triggers a per-keystroke restyle storm: the composer send/stop control only re-renders when its mode actually changes, and message bubbles skip redundant content rebuilds when nothing visible changed.

### Added

- The optional Prolog-RLM backend streams replies now: the sidecar returns a streaming handshake and executes the RLM on a scheduler worker while depth-0 model text deltas flow through the trusted `text_delta_handler` pump into a bounded cursor-polled events feed; the backend publishes the same AssistantStarted/AssistantDelta/AssistantComplete events the LangGraph path emits, so desktop chat and voice see streaming bubbles either way. Effect-tool turns keep the buffered transport (their synchronous approval flow cannot interleave with streaming). LangGraph remains the default backend.
- The optional Prolog-RLM backend keeps Zara's per-chat capabilities now: plugin memory providers bind to it and non-task turns persist user/assistant messages (session summarised on stop), Prolog query commands and the desktop inspector run against the daemon's canonical engine, runtime customization diagnostics report the backend honestly, and the desktop per-chat file access selector drives the same persistent policy — per-chat overrides and the guest ceiling now gate sidecar file reads. LangGraph remains the default backend.
- Uploaded file context now works when the optional Prolog-RLM backend is active: attachments cross to the sidecar as structured `context_documents` over ZARA-RUNTIME/1 and become the opaque context the RLM inspects, searches, and slices, instead of the turn failing with "sidecar does not support context handles". LangGraph remains the default backend; the sidecar owns the context only while `[agent] backend = "prolog_rlm"` is explicitly selected. See `wiki/customization.org`.
- Prolog-native runtime skills (ZARA-SKILL/1): author skills as literate org files (the default zara format — `#+begin_src prolog` blocks are tangled and consulted), markdown `SKILL.md` with prolog fences, or native `.pl`, in the project's `.zara/skills/`, the global `~/.config/zarathushtra/skills/`, configured extra roots, or the bundled `skills/runtime/`. The agent gets one `skill_list`/`skill_run` tool pair over the Prolog contract (descriptor validation, typed argument schemas, bounded results, closed error vocabulary); no skill logic lives in Python, and skill files consult unchanged into the prolog-rlm sidecar for the upcoming runtime migration. See `wiki/prolog-skills.org`.
||||||| ad181fcb
- Agent steering: sending a chat message while Zara is still replying no longer drops it. On the desktop Copilot and full chat the message joins a visible queue piled up directly above the prompt (each entry removable before it is sent), and once the current reply finishes the queued messages start their turns in order, including after a stop. The Android chat mirrors the behavior: typing stays available mid-reply and a queued strip above the prompt shows what will send next.
- Settings gains a Plugins page: every installed, discovered, disabled, or failed service plugin appears with its version, builtin/user source, health (ready/disabled/unavailable/degraded/error), registered capabilities, the capabilities it may compose, and its `plugins.<name>` config entry point — read straight from the runtime's plugin manager, never rendering configuration values, with refresh and an explicit unavailable state when the runtime is not attached.
- Desktop Connections settings gain "Pair Remote device": the desktop hosts a short-lived pairing window for any mesh device with a scannable QR code, the exact steps, the advertised endpoint data, a countdown, six-digit code verification with approve/reject, and operator nicknames ("Pixel 9", "Kitchen display") that persist with the enrolled device in the security state. Renaming paired devices is available from the same page.
- The desktop Copilot gains a Prolog inspector drawer (Ctrl+I or the header Inspector button): a live, read-only view of the one authoritative engine with a bounded query console (generation-fenced results, honest cancel, 50-solution and 4096-byte caps), a KB facts browser over allowlisted `desktop_ade:*` projections, and the conversation's live symbolic state — no engine mutation, no new dependencies, and desktop themes keep projecting from the Android authority.
- Conversation history in expanded mode is now a summoned palette (History button or Ctrl+K) instead of a permanent sidebar, keeping the chat column full width; search still surfaces matching chats and Escape or an outside click dismisses it.
- Voice profiles: say "game mode" or "normal mode" (or run `zara voice-mode game|normal|status`) to switch speech between the low-latency Edge voice and the local llamacpp voice. The choice persists in config and live output switches without a restart.
- Tools & Privacy settings now include a data-access permissions menu: readable and writable directory roots are listed, addable through a directory picker, and removable per entry, alongside a max file size control. Edits persist as validated TOML arrays in the canonical `[file_tools]` configuration (with `~`/env expansion and repository-relative roots unchanged), so the agent's file access stays explicit and owner-controlled.
- Assistant settings now offer a real model picker: an editable per-provider preset list (grounded on Zara's defaults and the z.ai coding-plan preset) with a "Provider default" entry, custom model ids preserved across provider switches, and free-text always accepted.
- File access is now permissioned per chat: every conversation runs under Full access, Sandbox, Read-only, or Ask. The global default lives in `[file_tools] mode` (default `sandbox`), chats can override it through revision-safe UI changes that survive restarts, Ask routes every file write through the existing approval prompt, Read-only refuses writes, and guest/service-plugin turns never exceed the configured `guest_ceiling` (default `readonly`). Model output and remote peers can never change the mode.
- The agent file toolset gained `edit_file` (exact-text replacement that refuses ambiguous matches unless `replace_all` is set, atomic write), `find_files` (glob search bounded to readable roots), and `search_text` (literal or regex content search with bounded results), all under the same per-chat gating.
- The desktop Copilot chat gains a per-chat file access selector: when Zara owns the runtime in-process, the composer header shows the effective mode (Ask / Sandbox / Read-only / Full access) for the open conversation, applies revision-safe changes, surfaces conflicts honestly, and follows conversation switches; without runtime ownership the selector stays hidden rather than pretending to control a remote daemon.
### Added

- The Android Plugins surface is real: it shows the paired desktop runtime's plugin catalog over the encrypted link with bounded name search, per-plugin health (ready/disabled/unavailable/degraded/error), capabilities, and config keys, and it states plainly when plugins are unavailable because the on-device runtime has no plugin loader — no Android-only plugin execution was added.
- Android voice mode is rebuilt around a real voice loop with a speaking orb: the orb shows idle, listening, transcribing, thinking, speaking, and error states, hands-free mode re-listens automatically after every spoken reply, and barge-in interrupts playback. The assistant-role system overlay now renders the same pulsing orb instead of a text-and-button shell.
- Android composer has a mic dictation button that types speech directly into the chat box (partials stream live, finals merge with the existing draft, never auto-sent) and a rings button that opens voice mode.
- Assistant replies now stream into the chat as they are generated, with a typing indicator while the model works.
- Assistant turns collapse their work into a "n thoughts · m commands ran" chip that expands into the model's narration segments and per-tool rows with live queued/running/success/failure states and reasons; tool activity streams in live and persists per conversation.
- The Android navigation drawer now has a Projects section: folder-icon rows with an active highlight expand into each project's recent chats; opening one routes to Chat scoped to that project with its breadcrumb.
- The Android Logic workspace gains a first-class query console (query echo, bounded numbered solutions, honest running/empty notices) and a workspace browser showing each source's load state, fact/rule counts, diagnostics, and predicates with source:line provenance.
- Voice-mode rendering is pluggable: an orb is the default presenter, and alternate renderers (for a future VRM avatar) can register and be selected through Prolog config (`effective(voice_renderer, Result)`) with safe fallback. See `wiki/android-voice-renderer-seam.org`.
- Android ships a dedicated 39-icon monochrome vector set (navigation routes, activity states, voice controls); top bar, drawer, rails, route tabs, composer, and the Logic studio are icon-first with labeled accessibility.
- Zara Android gains a `web_search` automation action and a `chrome` app alias: typed Prolog plans can now launch Chrome (or the reviewed `browser` alias chain) directly on a deterministic search URL with no special access — the Automation screen ships a runnable "Chrome · zara project" demo and the plan is documented end to end in `android/docs/tutorial-automation.md`.
- The ADB system tier ships its first two typed command families over the existing wireless-debugging connection: `adb_settings_put(Namespace, Key, Value)` (system|secure|global, bounded dotted keys, shell-safe values) and `adb_svc(Service, State)` (wifi|data, enable|disable), with runnable Stay awake / Wi-Fi off demos on the Automation screen and no third-party setup.
- Android ships a modernized user documentation set under `android/docs/`: a full using tutorial (install, modes, shell, chat, voice, remote, Logic studio, diagnostics, Wear), a design-your-own-intent + expert walkthrough (espresso dial-in coach), and the automation tutorial with the tiered full-device-control model. A docs-truth gate (`DocsConformanceTest` + `android/AGENTS.md`) mechanically keeps tutorial grammar, aliases, and plan names in check with the shipped app.
- Workspace-extensible skill intents: user Prolog workspaces (including the Android one) can register brand-new skill verbs as facts on `kb_intents:declared_python_skill_intent/3`, and the intent resolver projects them as typed `{skill, name}` frames with a query slot — bare verbs open a frame, follow-ups fill it, and SWI-Prolog and Trealla resolve them byte-identically (verified by the cross-runtime semantic parity harness).
- The Android semantic parity harness now includes a user-workspace skill case, proving on real Trealla that multifile intent facts from later-consulted user sources resolve identically to SWI-Prolog.

### Changed

- Android chat messages render in a virtualized bottom-anchored list keyed by turn, replacing the full-scroll re-render; empty-state hero collapses after the first turn as before.

### Fixed

- Remote Android turns previously failed outright when the server ran tools (`tool.*` wire events were unsupported); they now decode, render as commands, and complete normally.
- Remote assistant deltas were previously dropped, so replies only appeared when complete; they now stream live.
- The dead unpaired pairing shell is removed; the pairing QR entry point lives in Settings ▸ Connection.

### Added

- Zara now speaks ZARA-EXPERT/1 natively in conversation: the agent gets `expert_list`, `expert_describe`, `expert_match`, `expert_activate`, `expert_invoke`, `expert_status`, `expert_explain`, and `expert_deactivate` tools over the one canonical expert registry, seeded from the shared descriptor fixture with the deterministic Prolog todo expert wired as its first real handler. Invocations are generation-fenced and fail closed with typed protocol errors; `[experts] enabled = true` ships on by default and can be turned off in config.
- Zara can read and write expert packs out of the box: `expert_read_file`, `expert_write_file`, `expert_diff_file`, and `expert_list_dir` are scoped to the resolved expert roots only (project `.zara/experts/`, the user XDG `zarathushtra/experts/` dir, and configured `[experts] extra_roots` such as the dotfiles expert library), so authoring expert KBs needs no general file-tool access. Missing or symlinked roots are skipped at startup instead of failing it.
- Assistant replies now default to Emacs Org mode markup that the desktop chat renders natively (headings, lists, tables, links, inline markers, and SRC code blocks with copy buttons); Markdown remains fully supported. The markup contract is controlled by the new `kb_config:reply_format/1` Prolog fact (org by default), and the agent prompt is injected with the matching formatting instructions at run time.
- AI replies now carry common chat function buttons: Copy puts the reply on the clipboard, and Regenerate resubmits the last user message as a fresh turn (ignored while a turn is already active).
- Tool calls and thoughts collapse into compact activity chips by default: a per-message toggle expands each one manually, and an "Expand thoughts" header button expands or collapses every activity chip at once — manual per-item toggles still win on the fly, new activity follows the current mode, and the button label adapts to narrow headers without clipping.
- The desktop composer can attach small text files: a "+" button in the prompt area opens a file picker, chosen files appear as removable chips that wrap without scrollbars, and attachment content is embedded in the submitted message with explicit named markers. Up to 8 files of 20 KB each are accepted (matching the file-tool policy), unreadable or oversized files are reported instead of silently attached, and an attachment that disappears before sending blocks the turn with a clear error.
- The desktop Copilot header now has a history panel toggle: hide the chat history sidebar while staying in the expanded window (full-width chat), and Zara remembers the choice across sessions.
- Android remote model settings now offer the Z.AI GLM coding-plan endpoint as an explicit provider with a one-tap preset (endpoint plus GLM model) and an enforced coding purpose. Every provider profile now carries an explicit Chat/Coding purpose, and direct-provider chat turns use it instead of always sending a general request, so coding-plan subscriptions power Zara chat without route ambiguity.
- Coding agent sessions: Zara can start, drive, and stop external coding agents (opencode, Claude Code, or custom harnesses) in tracked sessions — voice intents ("code zarathushtra", "close zarathushtra", "code sessions"), five agent tools for prompt-and-read driving, and managed headless turns or interactive tmux launches. Harness definitions are declarative and config-overridable, with voice-friendly session ids like `session-1a2b3c4d`. The subsystem is gated by `[coding_agents] enabled` (default off).
- Long-horizon agent tasks now ship enabled: the voice agent can create, run, and track multiple concurrent tasks, task lifecycle events carry the human-readable goal, and Zara speaks terse spoken summaries ("Plants research done.", "needs approval") as tasks finish. Spoken task status is configurable via `[tasks] status_announcements`.
- The desktop pet is now a visual task notifier: running tasks show a pulsing working-dots indicator (static under reduced motion), and completion, failure, and approval-gated tasks raise an auto-dismissing bubble with the task goal ("Deploy done.", "Run needs approval."), mirroring the spoken status. Task activity is tracked in its own pet slot so it never disturbs the conversational activity indicator.

### Changed

- The connected CLI can attach bounded UTF-8 stdin context with `--context-stdin`, using explicit authorized acquisition and cleanup through the existing daemon protocol.

- Local runtime clients can explicitly acquire and revoke pasted text context through typed commands, with bounded private payloads and metadata-only receipts.
- Explicitly acquired text snapshots can supply bounded, expiring context through the runtime, with principal/conversation isolation, turn cleanup and no attachment text in transcript history.
- Agent context now bounds complete turns, isolates task context, supports atomic compaction with bounded summary work across restarts, and selects declarative Python/Prolog skills with metadata-only browser entries.
- Memory can be explicitly supplied by a service plugin through the canonical runtime. Missing or failed selected providers block turns; principal binding, memory tools and daemon session persistence share one provider.
- Service plugins now finish startup before building configured tools. Failed tool setup stops the service and cleans owned resources while preserving existing tools.
- Zara Desktop now includes a full Prolog IDE workspace with approved-source navigation, syntax highlighting, dirty and cursor state, bounded find/replace, validation diagnostics, guided fact management, and a query console with history, bounded results, and honest stale-result cancellation. IDE queries use the canonical runtime through an admin-gated ZARA/1 command instead of creating a second Prolog engine or blocking Qt's main thread.
- Zara Desktop now mirrors the Android app's design language: Outrun is the default, the Android Outrun, StarIntel, Midnight, Terminal, and Light themes are available in desktop settings, and chat, history, composer, status, tool activity, and Org surfaces share the same semantic colors, borders, spacing, and rounded hierarchy. Existing desktop themes remain selectable.
- Conversational questions are no longer hijacked into the todo screen: utterances like "show off your prolog skills", "list experts", "set up bluetooth", "edit the prolog file", or "export the report to pdf" now reach the conversational agent instead of deterministically resolving to a todo skill. Explicit todo requests ("show todos", "list tasks", "set reminder ...", "edit todo ...", "export todos ...") still resolve exactly as before.
- An opt-in code environment can run coding tasks in parallel, isolated Git worktrees and return persistent task status and results to Zara.
- File skills can use a Prolog-declared repository to limit reading and writing to an operator-selected worktree.
- Zara can use a local Prolog-RLM sidecar for conversation turns, with bounded conversation history and turn cancellation.
- The Prolog-RLM sidecar can read files from a Prolog-declared repository through an authenticated, turn-scoped callback when file tools are enabled.
- Prolog-RLM can now start approved coding tasks in configured worktrees, resume the same conversation after the tool result, and read persistent task status. Effect dispatch is journaled in a Prolog-declared repository.
- The default voice output is now the new `llamacpp` TTS provider, which shells the local `llama-tts` binary (Pocket TTS GGUF) and runs fully on the GPU through Vulkan — measured at ~1 GiB VRAM and several times faster than realtime on AMD RADV, with optional voice cloning from a reference clip. The previous local/Edge/Qwen3 providers remain selectable, and `qwen` still aliases to `qwen3`.

### Fixed

- Production turns with approval-protected tools were silently failing over authenticated ZARA/1 (empty reply, `AgentCompleted(success=False)`, no approval prompt): the merge that landed per-chat file access clobbered `ToolRegistry.requires_approval` back to the pre-conversation signature while the agent graph kept the new call shape. The conversation-scoped signature, the file-access policy attachment surface, and the ASK-mode escalation for file-write tools are restored, and a registry-level regression test now pins them.
- Forgejo CI is unblocked and runnable again: the Forgejo-unsupported `permissions:` field is removed from all workflows so the default job token applies (restoring test, deep-regression, shared-mic, android, evidence, and agentic-gate), unmirrored actions are pinned to their upstream GitHub URLs so the Nix install and emulator-runner steps resolve, distro-container jobs install node before checkout, gates are staged so no stage exceeds the runner pool's proven concurrency, and job timeouts match real runner duration.
- Forgejo CI can now complete a whole pipeline run: `actions/upload-artifact@v4` aborts with `GHESNotSupportedError` on Forgejo after every test has passed, so artifact uploads and downloads are best-effort (`continue-on-error`) across all workflows instead of vetoing green runs; the Android gate's ZaraServer interop fixtures tolerate cold Nix store copies with ~6-minute readiness windows; and the dual-surface screenshot evidence validation now runs inside the Android job itself, rendering the deterministic desktop fixtures at the exact source SHA locally, replacing the artifact-download `evidence` job that could never receive artifacts on Forgejo.
- When a second `zara-server` refuses to start because another instance already owns the runtime lease, the error now identifies the actual owner: the holder's PID, start time, and full command line are read from the lock file metadata and `/proc`, so journal lines like "another zara-server owns ..." immediately name the blocking process instead of leaving an unattributable crash loop.

## 0.4.0-alpha

### Changed

- Android chat retains bounded, private error details on each failed message with a Copy error details action that survives later turns and app restoration. Local failures now appear in Diagnostics.
- Android Updates now remembers the selected Master or Versioned release channel and specific version across refreshes and app restarts. Both channels remain selectable even when their catalog is unavailable.
- Android updates select the phone APK by its exact filename and provenance manifest, display its actual version/code/source, and reject rolling builds with a lower Android version code.
- Android adds an explicit Symbolic-only mode that keeps Prolog, tools, and the KB active while forbidding local-model and remote-provider inference; Local mode remains Prolog-first with optional on-device LLM fallback.
- Android system-assistant invocation now requests the Assistant role through RoleManager and automatically attempts on-device speech recognition for the selected Symbolic/Local/Auto/Remote route, with the existing remote push-to-talk stream retained as fallback; explicit Remote mode can use local STT/TTS around an enabled OpenRouter or OpenAI-compatible model profile when no Zara server session is active.
- Runtime settings now configure OpenRouter or generic OpenAI-compatible HTTPS model APIs with explicit endpoint/model selection and Android-Keystore-wrapped credentials; remote model APIs are only used by explicit Remote routing.
- The Org app fleet now renders on the canonical Zara semantic token layer: the Outrun theme's near-black ground with restrained magenta/cyan accents, thin luminous panel outlines, and small status lights for workspace connection, reminder urgency, and timer state. No Org surface hard-codes theme colors, so the whole fleet inherits the shared theme system (Outrun, StarIntel, Midnight, Terminal, Light, System) without divergent implementations.

### Fixed

- Wear Voice now uses the configured Zara update signing key, matching the rest of the Android app fleet and allowing versioned and master APK publication to pass signature verification.
- Android Refresh voices now reopens the selected offline speech engine after installing or switching voices, cancels old speech, and rejects stale initialization callbacks.
- Android installed acceptance verifies Back from Runtime through Settings to Chat and explicitly returns remembered menu child screens to their roots before remote/error-recovery checks.
- Android isolates external speech-engine calls from its UI/IPC thread, bounds unavailable-engine initialization, and fences stopped speech during late startup.
- Android test downloads now include both debug APKs and exact-source checksums even when installed acceptance fails, clearly labeled as unverified. Failed acceptance still blocks release-candidate artifacts.
- Android chat-error acceptance scrolls to copy feedback and restored actions in long conversations.
- Android acceptance scrolls long failed conversations to the error action and runs cross-process speech/model and persisted cloud-history checks in CI.
- Android document imports pass a file descriptor to the canonical model owner after checksum calculation, avoiding an extra copy through an IPC pipe.
- Local transport shutdown releases its resolved endpoint before deferred socket destruction, so immediate gateway restart can rebind reliably.
- Android local models and offline speech now use the cross-process service protocol correctly. Speech settings expose installed voice status, a test/stop control, voice installation, and retry after setup.
- Android remote model setup can check a saved HTTPS connection, list and select models, stream replies, and stop pending replies while retaining bounded per-chat context. Provider errors no longer display untrusted response bodies.
- Android discovers the matching LLM Serve companion APK and opens it only when its signing certificate matches Zara. The companion reports a missing model instead of claiming readiness.
- Security management with an explicit state directory now targets that directory's live Zara daemon instead of an unrelated daemon on the default runtime socket.
- Fixed ZARA/1 turn ownership under fast symbolic/runtime interleavings: runtime events cannot overtake `turn.accepted`, bounded pre-accept overflow fails closed without silent event loss, reconnect retries transfer an unsent acceptance barrier to one current route, stale gateway generations cannot erase a current stable-request owner, completed/disconnected turns are fenced without breaking legitimate conversation routing, runtime `AgentFailed` closes an accepted turn as `turn.completed(success=false)`, negotiated early PCM survives the acceptance barrier byte-for-byte while unnegotiated audio stays private, terminal turns retire only after `turn.completed` is written, approval ownership cannot outlive an evicted prompt, and a rotated CURVE device key supersedes its revoked route before connection quota is charged.

## 0.3.1-alpha

### Fixed

- The 0.3.0-alpha release ships with its matching changelog section embedded, so the first-launch What's-new overlay now shows the Org app fleet notes instead of finding no section for the running version. This patch republishes the same Org app fleet with the corrected in-app changelog and the CI dex-merge heap fix.

## 0.3.0-alpha

### Fixed

- CI Android builds now give the Gradle daemon a larger heap, so building the full 13-APK fleet gate no longer dies mid dex-merge with an out-of-memory error.

### Added

- The Zara Android Org app fleet now ships as one installable APK per Org app system on the versioned release page: the full Org flagship plus focused Org Editor, Todo, Reminder, Timer, Roam, Graph, and Home apps. Every app works standalone over ordinary canonical Org files (its own SAF-selected directory or the optional shared Org Sync workspace), needs none of the other apps or the main Zara phone app installed, and keeps Todo/Roam/Daily/Reminder/Timer/Graph projections derived from the shared Org parser/storage stack with no per-app shadow database. The versioned release is now a full release so it serves as the latest release page, with per-app SHA-256 checksums and provenance manifests on both the release and the rolling `android-latest` channel.
- The Zara Wear watch client now pairs with the phone automatically: the watch discovers the paired Android phone over the Wear Data Layer, requests provisioning with no watch-side code entry, and renders the canonical phone conversation (dialogue state, entities, open questions, verified outcomes) with truthful link states (`SEARCHING FOR PHONE`, `PAIRING VIA PHONE`, `PAIRED`, `LINK OFFLINE`). Pairing pins to the first phone and scope; later updates pass the canonical continuity gate, and stale/malformed/foreign updates never replace accepted truth. No credentials or transcripts travel to the watch, and the watch client launches the dedicated Zara Voice app directly.
- Native Emacs integration now exposes the versioned `ZARA-EMACS/1` semantic bridge with opaque buffer/window identities, bounded buffer reads, live command/key introspection, revision-safe edit preview/apply/cancel, ordinary Emacs undo, typed window control, and a closed trusted command-adapter registry. Zara chat remains on the canonical Zara runtime rather than creating an Emacs-local agent loop.

### Fixed

- Android local-model settings preserve the canonical session diagnostics, remote recovery telemetry, and actionable Retry/Reconnect/Diagnostics failure card.
- Standalone LLM Serve APK builds now include the shared Kotlin inference sources through the Android plugin's Kotlin source set and guard nullable model-import intents before dispatch.
- Android embedding preferences now use one application-owned path with recoverable storage errors. Existing directories no longer cause saves to fail, valid legacy settings remain active when migration cannot finish, and file-access or cleanup failures are reported instead of escaping to the UI as crashes.
- Desktop pure-symbolic project switches now fence stale clarification, discourse, expert, and verified-fact context before the next turn, matching project-scoped Android semantics without enabling provider or model fallback.
- Native Emacs symbolic replay now validates provider/model hard-zero state before replacing the live transcript, so a rejected replay leaves the visible presentation and cached symbolic status untouched.
- Android remote sessions no longer break after a successful voice turn: the client now decodes the server's `voice.speech.started`/`voice.speech.ended` markers and the legal `turn.cancelled`/`runtime.error`/`runtime.stopped` lifecycle messages it previously rejected as protocol errors, and interleaved text frames no longer kill the voice stream.
- A failed remote frame can no longer leave Android in a fake-connected state: voice pump death and session-desyncing protocol/transport failures now collapse the connection with a typed reason and drive the existing bounded reconnect.
- Android restores a persisted remote session on launch with `session.restore` telemetry instead of silently staying disconnected after process recreation.
- Android chat failures now render one specific, actionable error card (failed subsystem, operation, stable typed code, connection state, recovery, incident id, Retry/Reconnect/Diagnostics actions) instead of umbrella `protocol_error`/`operation_failed`, and no longer duplicate the failure into a second banner.
- The Android chat footer now separates mode, authentication, and transport/protocol truth (`REMOTE • AUTHENTICATED • CONNECTED/RECONNECTING/DISCONNECTED`) instead of showing `REMOTE • AUTHENTICATED • SYMBOLIC` regardless of connection health.

### Added

- A standalone Zara LLM Serve APK provides loopback-only, bounded Ollama-compatible inference endpoints using Zara's existing local-model store and actor-owned inference runtime, with explicit model metadata and SHA-256-verified private imports.
- Android Runtime & local AI settings can now import SHA-256-verified app-private LiteRT-LM models, list installed models, select/load them, unload model memory, and inspect the active model/backend/context without leaving Local mode.
- Android Settings now uses a grouped overview with focused child screens instead of an eight-item horizontal tab strip, while Chat and Workspace retain their compact tab navigation.
- Zara can now control an explicitly authorized Android ADB target from Desktop and Android through bounded Prolog actions; Desktop can capture PNG screenshots/UI hierarchies for multimodal observe→act→verify control, while all state-changing ADB tools remain typed and approval-gated instead of exposing arbitrary shell commands.
- Android emits typed, correlation-aware telemetry events (`remote.*`, `protocol.*`, `voice.*`, `session.restore.*`) with monotonic sequences, generation fencing, and metadata-only protocol message records, so no connected-to-disconnected transition is unexplained.
- `ZARA-LOCAL-DIAGNOSTICS/2` incident bundle (text + canonical JSON) with a retained primary-failure block, remote/protocol context, voice pipeline stage states with explicit `not_applicable` semantics, and a correlated ordered timeline; pasting it into a bug report or AI chat identifies the failed subsystem, operation, typed code, last-good step, and correlation ids.
- CI now reproduces the reported remote voice → protocol failure → recovery class end to end: a deterministic failure-injecting ZARA/1 fixture drives the real Android client (JVM matrix: malformed frame, version mismatch, out-of-order, close mid-stream, stale generation after reconnect) and the installed APK on the emulator (text + real voice turn, injected failures, typed UI error, Diagnostics v2, reconnect, second turn, recreation fencing), with evidence retained on success and failure.

### Added

- Native Emacs chat can now keep a stable canonical Zara conversation identity, consume strict `turn.accepted`/`assistant.complete` events, inspect/switch conversation state while idle, and cancel the runtime-minted turn through canonical `CancelTurn`; late or malformed events fail closed without provider/model fallback or an Emacs-owned transcript store.
- Desktop can now select the provider-free `pure_symbolic` conversation execution policy before any daemon/model runtime is constructed; symbolic replies use Zara's canonical Prolog dialogue renderer, report exact zero provider/model usage, and fail closed on unsupported context instead of falling back to a model.
- ZARA-SYNC/1 now defines bounded version vectors, stale-delta fencing, content-addressed block manifests, tombstones, and opaque encrypted revisions, with tiny intermediate blocks rejected while allowing a short final tail block.
- Zara server pairing now supports short-lived QR bootstrap and a single-use 16-letter human pairing-code primitive while keeping long-term client/server trust on authenticated CURVE/ZAP; Android pairing material stays client-owned and desktop paired profiles remain owner-private.
- Authenticated ZARA/1 peers can now attach a bounded `ZaraNode` descriptor to the secure hello handshake; Zara binds that metadata to the existing CURVE/ZAP enrollment and exact principal/session, rejects identity/generation mismatches, and never treats advertised device features as authorization grants.
- A running local Zara server now exposes owner-only live control that can lazily create its durable CURVE identity and idempotently activate an authenticated remote ZARA/1 listener without a daemon restart; pairing clients can consume the returned endpoint and public-key metadata.
- The daemon now logs a warning for every denied CURVE/ZAP client authentication, including the presented public key, so unenrolled or mistyped client keys are diagnosable server-side instead of failing silently.
- Added an authenticated browser bridge and packaged Chromium/Firefox extension for reading pages and performing approval-gated browser actions from Zara.
- Portable Zara package profiles can now enable and pin packages independently per app while reusing the same package ABI and each app's existing symbol registry.
- Service plugins can register owner-scoped programmable symbols with deterministic override precedence, introspection, and automatic restoration of previous definitions when a plugin unloads.
- Android now includes a code editor for user-selected workspace roots with revision-fenced voice edits, so late speech results cannot overwrite newer editor changes.
- Android now builds a separate Zara Termux Bridge APK that truthfully reports Termux installation and Run Command permission state without claiming the Linux worker runtime is ready before a real integration probe succeeds.
- Android Org Daily now consumes an explicitly configured workspace-relative daily path template, date pattern, and timezone through the shared Org-home authority; arbitrary user roots stay intact, invalid or missing Daily configuration fails closed, and simply viewing Daily still does not invent or create a file.
- Desktop Org now has named native Qt launch surfaces for the flagship workbench plus focused Editor, Todo, Sync, and Notebook modes. The shared shell opens only an explicitly selected Org root, recursively discovers ordinary `.org` files without inventing a default layout, and uses revision-fenced source saves so edits made concurrently by Emacs, Git, or another Zara process fail stale instead of being overwritten.
- Android's flagship Org shell now exposes Todo, Org-roam, and Daily surfaces over the shared canonical Org repository/projection stack; it supports the shared workspace or an arbitrary SAF-selected directory, keeps ordinary Org files authoritative, and refuses to guess a Daily path, filename pattern, or timezone when canonical Daily configuration is unavailable.
- Android's shared Org parser/storage/index foundation now honors multiple file-declared `#+TODO` / `#+SEQ_TODO` sequences and caller-supplied fallback TODO states, so custom parallel Org workflows parse, cycle within their declared sequence, and index the canonical corpus without inheriting an operator-specific state machine.
- Android Git config templates now recognize the canonical dotfiles projection at `.config/zarathushtra/android` when a manifest omits explicit source paths, while keeping the existing manifest, validation, and data-only Prolog security boundary.
- Android launcher actions now persist launchable apps, typed launch intents, and bounded success/failure observations in Zara's private Prolog workspace; secret memory is fingerprinted instead of copied into model recall.
- Org automation definitions can now compile from canonical Org heading projections into deterministic, inspectable trigger/condition/action symbol references without granting execution authority or assuming a fixed Org root.
- Org automation runs now have inert correlated run envelopes with deterministic replay keys and an explicit stale-definition fence, while execution and authorization remain owned by Zara's canonical typed runtime.
- Org automation run receipts can now be rebuilt deterministically from bounded correlated events with contiguous sequencing, explicit retry backoff, and exactly-one terminal projection semantics without storing raw provider/tool payloads.
- Optional service plugins can now report a canonical "started but unavailable" state when required configuration or credentials are missing; unavailable plugins expose only a bounded reason code in diagnostics, keep no registered tools or capabilities, and no longer fail startup.
- Android chat now keeps durable multi-conversation history with New chat, pin/unpin, rename, move-to-project actions, full turn restoration, and per-chat lifecycle status indicators.
- Human todos can now use ordinary Org files as canonical storage, with configurable roots or gpt-todos checkouts, stable Org IDs, schedule/deadline/repeater metadata, and round-trip preservation of unrelated Org properties and prose.

### Fixed

- Android Auto chat now prefers an authenticated desktop/server session when one is connected instead of silently answering locally first.
- Android emulator CI now proves the installed APK can complete both a real embedded Local Prolog turn and an authenticated CURVE/ZARA/1 text turn against the stock Zara server.
- Android remote connections now retain the client CURVE secret for the lifetime of the authenticated socket and deliver the first ZARA/1 hello after the asynchronous CURVE handshake completes, so an enrolled device connects to a secure Zara server over real networks instead of silently failing.
- Native Emacs `zara-chat` now enables the canonical conversation-control minor mode by default once `zara-conversation` is loaded, so ordinary send keys use stable conversation identity, strict native events, and canonical cancellation instead of the legacy one-shot request path.
- Explicit secure-TCP Zara servers keep their owner-only live security admin socket under the configured security directory, so existing live enroll/revoke commands continue mutating the running registry while the new local-first bootstrap control socket remains runtime-scoped.
- Zara Code APKs now pass cryptographic/package validation, CI installs and launches the editor on an Android emulator, and rolling `android-latest` publication rechecks the stable signing certificate before publishing.
- Python runtime descriptors now reject schema-invalid boolean and enum-shaped scalar values at construction, keeping `ZARA-RUNTIME/1` host state aligned with the shared wire contract before discovery or selection.
- Runtime descriptor protocol text is now bounded consistently by the shared schema and host validators, preventing incompatible overlong protocol identifiers from passing wire validation.
- Android Local AI now rejects new model work as soon as its runtime begins shutting down and drops stale backend callbacks after close, preventing shutdown races from hanging requests or reviving stopped local state.
- Android strict Local Assistant voice now uses only the on-device recognizer and non-network TTS, and cancels and fences stale local recognition, model, and speech work when the Assistant session is hidden, cancelled, restarted, or shut down.
- Android Assistant voice now refuses Remote capture unless enrollment is ready, the connected transport belongs to the current runtime generation, and the authenticated session ID is nonblank; Auto falls back to Local when that remote authority is stale or incomplete.
- Programmable package symbol, kind, and owner identifiers now reject control characters, whitespace, and non-ASCII tokens before registry mutation, keeping the portable namespace deterministic across Python, Prolog, and native app adapters.
- Portable package-profile versions now reject path-shaped, control-character, and non-ASCII tokens before any registry mutation, keeping package pins deterministic across host platforms.
- Android Org reminders and timer templates now respect each file's canonical TODO workflow instead of inheriting Doom done-state assumptions, so custom completed states do not schedule stale reminders or timers.
- Android Org Git sync now treats its configured branch as authoritative and fails closed instead of pulling or pushing a different checked-out branch; incomplete JGit push statuses are no longer reported as successful syncs.
- Android Org Daily now anchors its default continuous stream at the configured logical today, so pre-existing future daily files do not appear ahead of today's real file when scrolling backward through canonical dailies.
- Desktop Org source saves now preserve each existing file's permission mode across atomic replacement, so editing from Zara does not silently turn a shared Emacs/Git Org file into a `0600` temp-file mode.
- Desktop Org edits now restore an existing homogeneous CRLF or CR newline convention after Qt text normalization, so editing from Zara does not rewrite every line ending in an Emacs/Git shared Org file.
- Org todo discovery now recursively scans configured directory roots, so nested ordinary `.org` files remain visible and editable without flattening a user's workspace or Git layout.
- Android code-editor voice operations now fence cursor and selection changes as editor revisions, so a late transcript cannot apply to a different selection than the one active when listening started.
- Android code-editor voice dictation now preserves spoken indentation, removes speech-only spacing around quoted text and Prolog commas, normalizes grouping punctuation without regex crashes, and builds against the current Compose layout API.
- Android code-editor voice actions now handle backward text selections correctly, so replace, wrap, and explain operations use the selected range instead of rejecting or reversing it.
- Android Org TODO state changes now preserve the source file's existing line endings and terminal-newline shape instead of rewriting unrelated formatting in canonical Org files.
- Android release-evidence automation now tolerates the short Compose/UIAutomator semantics race where the release-notes title appears before its Continue button, while still failing if the button never becomes available.
- Android voice transcripts no longer accept late updates after a final transcript, preventing stale stream events from overwriting a completed transcript.
- Android's embedded Trealla bridge now honors the pinned Trealla `pl_query` success contract, restoring local Prolog queries; Local mode also runs a live query readiness probe before reporting READY and emits richer bounded query diagnostics on failure.
- Wear Voice no longer requests direct Internet access; the focused watch voice shell stays network-free and leaves runtime transport to the shared Wear/phone authority path.
- Wear Voice now uses Zara's canonical version name and Android versionCode instead of shipping stale module-local package metadata.
- Plugin capability compositions now re-check a tool's live approval policy immediately before invocation, preventing approval-policy changes after registration from bypassing approval.
- Cancelling a plugin turn now cooperatively signals active composed tool invocations before stale-result fencing, so opted-in plugin work can stop promptly instead of continuing after cancellation.

## 0.2.2-alpha

### Added

- Android now uses a simplified three-menu application shell with tabbed Settings and adaptive navigation.
- Android Projects provide persistent project contexts and project-scoped chat conversations.
- Android Local mode now records bounded, redacted runtime diagnostics that can be copied, shared, or cleared from Diagnostics.
- Release CI now requires exact-source Android and Desktop screenshot evidence plus deeper adversarial regression gates.
- Zara's strict version context separates the currently built version from the active release target and validates immutable release provenance.


- Android Local chat now falls back to the verified on-device model when symbolic/Prolog resolution fails, while explicit Prolog commands still report their own failures.
- Android launcher entries use distinct task identities so opening Automation or Watch Setup cannot reuse another Zara launcher surface's task state.
- Android audio-focus release failures keep the focus lease retryable instead of silently losing ownership.
- Android Assistant qualification and lifecycle handling were replayed onto the current runtime/navigation foundation.
- Android emulator release evidence is more deterministic through explicit host-runtime and SDK provisioning checks.
- Release-note sections render consistently on Desktop and Android without extra blank lines between a subsection heading and its first item.
- Immutable alpha publication now keys off canonical version readiness plus actual GitHub release absence instead of push-event changed-file metadata, so protected-branch promotion merges cannot silently skip APK publication.
- The mutable `android-latest` channel now starts a fresh signed Android/Wear build on every `master` push instead of waiting for the entire repository CI workflow, preserving an exact-SHA APK payload for each successful master build and rolling the direct-download release forward promptly.

### Changed
- The active release line is `0.2.2-alpha`; immutable publication remains gated on exact-head CI, signing, provenance, and version promotion.
- A validated `version.properties` promotion on `master` can publish the matching immutable alpha release, and an existing tag is accepted only when its source SHA and release manifest match the promoted build exactly.
- Mutable `android-latest` remains a rolling test channel and is not treated as an immutable semantic release.
## 0.1.2-alpha
- Previous immutable alpha baseline.
