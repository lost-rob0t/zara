---
name: checkout-update-restart
description: Update this repository's primary checkout to master, hand the stack over from the installed Home Manager services to the dev stack, and restart the dev stack (server + desktop, or desktop only) from the checkout. Use whenever the checkout is updated to new master commits, when a PR merge should go live on the operator's machine, when switching between installed and dev-stack modes, when restarting the dev stack or only the desktop app, or when the user asks to update the checkout and/or restart the stack.
---

# Checkout update → dev-stack restart

The operator runs the Zara dev stack — `zara.server` (listening on `tcp://0.0.0.0:6060`) and the desktop app — directly from this repository's primary checkout at `/home/unseen/Documents/Projects/Zarathushtra`. Whenever the checkout moves to new master commits, the stack must be restarted from the updated tree so the running processes match `master`. Updating without restarting leaves a stale stack; restarting without updating pairs surfaces against the wrong code.

The machine also has an installed mode: Home Manager systemd user units (`zara-server.service`, `zara-pair.service`, `zara-desktop.service`, `zara-wake.service`) built from the dotfiles flake's pinned zara input, usually older master. Installed services and the dev stack must never run simultaneously for the same surface. The tracked `scripts/zara-dev-stack.sh` automates the dev stack: `server` and `desktop` are the everyday idempotent start commands, `restart`/`stop` take an optional surface, and every start runs `zara-dev off` first and refuses to continue while an installed unit is still active. It checks surfaces port- and cwd-based (`ss -tln | grep ":6060 "` plus `/proc/<pid>/cwd`), never by bare pgrep.

## 1. Update the checkout

1. `git fetch origin master`
2. Prefer `git pull --ff-only origin master`. The primary checkout often carries one local commit on top of master (for example `chore(prolog): untrack operator-private KB state`); when it does, ff-only is impossible — use `git rebase --autostash origin/master` instead. Never merge in the primary checkout.
3. Untracked `rage/`, `.prolog/`, and `.opencode/` are local state; never clean or commit them.
4. Record the resulting HEAD and report it.

## 2. Hand over from installed mode

Only when switching installed → dev:

```sh
zara-dev off
systemctl --user is-active zara-server.service
```

`zara-dev off` stops and disables all four units so the dev instance owns sockets, models, and audio; the next `home-manager switch` re-enables them (`zara-dev on` re-enables manually, `zara-dev status` prints enabled/active per unit). Confirm `is-active` reports `inactive` before continuing.

## 3. Stop the previous dev surfaces

NEVER use bare `pkill -f "python -m zara.server"` or `pkill -f "python -m zara.desktop.app"`. Two failure modes, both hit in practice: the pattern matches the invoking shell's own `bash -c` command line and SIGTERMs it (exit 143, launch never ran), and it matches unrelated `zara.server` fixtures from other worktrees, killing another session's gate daemon.

Enumerate candidate PIDs, then kill only PIDs whose `/proc/<pid>/cwd` resolves to the primary checkout. Bracket the `[.]` in patterns passed to pgrep so they cannot self-match:

```sh
for pat in "zara[.]desktop[.]app" "zara[.]server"; do
  for pid in $(pgrep -f "$pat"); do
    [ "$(readlink /proc/$pid/cwd)" = "/home/unseen/Documents/Projects/Zarathushtra" ] && kill "$pid"
  done
done
```

Wait a few seconds and confirm they are gone; escalate to `-9` only if a process ignores SIGTERM.

## 4. Start the dev stack

Launch from the repository root — a `nix develop` started from a non-flake directory dies immediately with "could not find a flake.nix".

Server, with provider secrets sourced first (without them the server starts degraded and every turn fails until a secrets-sourced restart):

```sh
set -a; source ~/.config/zarathushtra/secrets.env; set +a
setsid nohup nix develop -c python -m zara.server --shutdown-timeout 240 \
  --remote-endpoint tcp://0.0.0.0:6060 \
  --security-dir ~/.local/state/zarathushtra/security \
  > /tmp/zara-dev-server.log 2>&1 < /dev/null &
```

Keep those exact flags: the remote endpoint is how clients reach this daemon, and the security directory is the shared owner-local credential store.

Wait for readiness: poll up to ~150 seconds for `ss -tln | grep ":6060 "`. First boot after a checkout update regularly exceeds 30 seconds because nix evaluates the flake; a 30s timeout produced a false "DESKTOP FAILED". Then confirm the owner control socket exists: `/run/user/1000/zarathushtra/zara-control.sock`.

Pair — it reports enrolled devices and writes `~/.config/zarathushtra/secrets-daemon-clients.env`:

```sh
zara-pair
```

Desktop, with the daemon-client secrets the pair step wrote:

```sh
set -a; source ~/.config/zarathushtra/secrets-daemon-clients.env; set +a
setsid nohup nix develop -c zara-desktop > /tmp/zara-dev-desktop.log 2>&1 < /dev/null &
disown
```

Use `setsid` for both surfaces, not plain `nohup`: a `nohup cmd &` child of the agent tool-shell can be reaped when that shell call ends — the desktop died silently twice this way (log contained only the nix banner, no traceback) while a setsid-launched instance survived. The server happened to survive plain nohup; use setsid for both anyway.

Desktop-only restarts are valid when the server is already running the wanted tree: restart only the desktop with the daemon-clients env, keeping the paired session intact. Restarting the whole stack is required only when the checkout moved.

## 5. Verify

1. Both processes exist and each `readlink /proc/<pid>/cwd` is the primary checkout.
2. Server: `ss -tln | grep ":6060 "` plus `/run/user/1000/zarathushtra/zara-control.sock` present. Desktop: window actually mapped.
3. Window check — `wmctrl` is NOT installed on this machine; use xdotool:

```sh
DISPLAY=:0 xdotool search --name Zara getwindowname %@
```

   Expect windows named `Zara` (main) and `Ask Zara`. Raise with `DISPLAY=:0 xdotool windowactivate <WID>`. If the operator still cannot see it, the window exists but qtile may have it on another group — offer to move it.
4. Tail both logs (`/tmp/zara-dev-server.log`, `/tmp/zara-dev-desktop.log`): startup lines only, no tracebacks. The nix develop banner at the top of each log is normal, not a failure.
5. Known pre-existing plugin warnings — report, do not debug: `zara-aidot` fails with `ModuleNotFoundError: No module named 'matter_server'`; `zara-discord` fails with `Improper token has been passed.`
6. Report the PIDs, the HEAD the stack is running from, and the log paths.

## Rules

- The dev stack runs from this checkout — not from a worktree and not from the installed package — unless the operator explicitly asks for that.
- Installed-mode services and the dev stack must not run simultaneously for the same surface; hand over with `zara-dev off` first.
- Restarting both surfaces together is required after a checkout update; a mixed old-server/new-desktop (or the reverse) pairing after the tree moved breaks the ZARA/1 handshake and leaves half the stack stale. Desktop-only is fine after a desktop crash when the server tree is unchanged.
- If the agentworktree policy denies direct mutations of the primary checkout, delegate exactly these steps to a subagent pinned to a `zarathushtra-*` worktree path in the delegation prompt; the operator has authorized checkout updates and stack restarts.
