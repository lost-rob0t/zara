% Durable procedure: restart the live server + desktop stack from a feature
% worktree so operator-visible surfaces run the branch under test.
%
% Provenance: verified 2026-12-10 on feature/desktop-approval-menu
% (worktree zarathushtra-feature-desktop-approval-menu), operator asked to
% "kill existing desktop/server, restart from the worktree, show me the
% new desktop". The launch recipe mirrors scripts/zara-dev-stack.sh.

dev_stack_components(server, 'python -m zara.server --shutdown-timeout 240 --remote-endpoint tcp://0.0.0.0:6060 --security-dir ~/.local/state/zarathushtra/security').
dev_stack_components(desktop, 'zara-desktop').
dev_stack_secret(server, '~/.config/zarathushtra/secrets.env').
dev_stack_secret(desktop, '~/.config/zarathushtra/secrets-daemon-clients.env').
dev_stack_log(server, '/tmp/zara-dev-server.log').
dev_stack_log(desktop, '/tmp/zara-dev-desktop.log').
dev_stack_readiness(server, 'ss -tln shows :6060 LISTEN').
dev_stack_readiness(desktop, 'pgrep -f "python -m zara.desktop.app" survives with zero Tracebacks in the log').

dev_stack_step(1, kill_running, 'pgrep -af "python -m zara.server|python -m zara.desktop.app", kill those pids, re-check until both are gone (the server can outlive the first kill; re-kill)').
dev_stack_step(2, start_server, 'from the worktree: set -a; source server secret; set +a; nohup nix develop -c python -m zara.server ... > server log 2>&1 &').
dev_stack_step(3, wait_server, 'poll ss -tln for :6060 up to ~90s before starting the desktop').
dev_stack_step(4, start_desktop, 'from the worktree: set -a; source desktop secret; set +a; nohup nix develop -c zara-desktop > desktop log 2>&1 &').
dev_stack_step(5, verify_desktop, 'sleep ~15s, then pgrep for the desktop process and grep -c Traceback in the desktop log; a ClientNotReady traceback during startup is a real desktop bug, not flakiness').
dev_stack_step(6, visual_confirm, 'scrot the live display and inspect with vision (qtile-confirm workflow); the fixture renderer zara/desktop/ui_fixtures.py tool-approval state is the sanctioned synthetic path for approval-card visuals; for a fake display use Xvfb :99 -screen 0 1920x1080x24 with DISPLAY forced to :99 (setdefault loses to an inherited DISPLAY=:0)').

dev_stack_invariant(one_authority, 'never run the installed zara-server.service and the dev server concurrently; the runtime lease and the CURVE clients resolve exactly one daemon').
dev_stack_invariant(worktree_only, 'all commands run inside the feature worktree; the primary checkout is agent-read-only').
dev_stack_symptom(client_not_ready_crash, 'desktop dies at startup with ClientNotReady from RemoteApprovalControl prime during window construction; fixed 2026-12-10 (commit 4f2ee2b69) by swallowing submit failures and retrying priming on status changes').
