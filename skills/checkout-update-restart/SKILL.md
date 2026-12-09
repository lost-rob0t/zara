---
name: checkout-update-restart
description: Fast-forward this repository's master checkout and restart the Zara stack (in-process server + desktop app) from it. Use whenever the checkout is updated to new master commits, when a PR merge should go live on the operator's machine, or when the user asks to update the checkout and/or restart the stack.
---

# Checkout update → stack restart

The operator runs the Zara stack — the in-process `zara.server` and the desktop app — directly from this repository's primary checkout at `/home/unseen/Documents/Projects/Zarathushtra`. Whenever the checkout moves to new master commits, the stack must be restarted from the updated tree so the running processes match `master`. Updating without restarting leaves a stale stack; restarting without updating pairs surfaces against the wrong code.

## 1. Update the checkout

1. `git fetch origin master`
2. `git pull --ff-only origin master` — fast-forward only; never rebase or merge in the primary checkout. Untracked files under `rage/` and `.prolog/` are local state; never clean or commit them.
3. Record the new HEAD and report it.

If the update cannot fast-forward (the checkout diverged from master), stop and report instead of forcing.

## 2. Stop the previous stack

Kill the running stack processes from the previous tree:

    pkill -f "python -m zara.server"
    pkill -f "python -m zara.desktop.app"

Wait a few seconds and confirm they are gone; escalate to `-9` only if a process ignores SIGTERM.

## 3. Restart from the updated checkout

From the repository root, **source the provider secrets first** — without them the server starts degraded (`Missing credentials ... OPENAI_API_KEY`) and every turn fails until a secrets-sourced restart:

    set -a; source ~/.config/zarathushtra/secrets.env; set +a

Then, detached, each with its own log:

    nohup nix develop -c python -m zara.server --shutdown-timeout 240 \
      --remote-endpoint tcp://0.0.0.0:6060 \
      --security-dir ~/.local/state/zarathushtra/security \
      > /tmp/opencode/zara-server.log 2>&1 &
    nohup nix develop -c python -m zara.desktop.app \
      > /tmp/opencode/zara-desktop.log 2>&1 &

Keep the exact server flags: the remote endpoint is how desktop clients and remotes reach this daemon, and the security directory is the owner-local credential store both surfaces share. Launch both surfaces from the repository root — a `nix develop` started from a non-flake directory dies immediately with "could not find a flake.nix".

## 4. Verify

1. Both processes exist (`ps aux | grep -E "zara.server|zara.desktop.app" | grep -v grep`) and each `/proc/<pid>/cwd` is the primary checkout.
2. Tail each log: startup lines only, no tracebacks.
3. Report the new PIDs, the HEAD the stack is running from, and the log paths.

## Rules

- Always restart both surfaces together. A mixed old-server/new-desktop (or the reverse) pairing breaks the ZARA/1 handshake and leaves half the stack stale.
- The stack runs from this checkout — not from a worktree and not from the installed package — unless the operator explicitly asks for that.
- If the checkout cannot fast-forward, restarting from the current tree is better than leaving a dead stack, but say so plainly in the report.
- If the agentworktree policy denies direct mutations of the primary checkout, delegate exactly these steps to a subagent and pin a `zarathushtra-*` worktree path in the delegation prompt; the operator has authorized checkout updates and stack restarts.
