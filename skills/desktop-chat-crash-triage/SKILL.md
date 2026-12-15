---
name: desktop-chat-crash-triage
description: Triage a crashed or silently failing desktop chat turn from the durable message store, server log, latency traces, and Zara DB to the exact failing stage and raiser.
metadata:
  zara-schema: "1"
  zara-domain: "debugging"
  zara-selectors: "desktop chat crash assistant failed turn triage zara.db latency context budget"
  zara-priority: "82"
  zara-max-tokens: "900"
  zara-paths: "zara/desktop/conversation zara/runtime/host.py zara/agent/graph.py zara/agent/context.py"
  zara-always-on: "false"
---
# Desktop chat crash triage

Reconstruct a failed chat from durable evidence, in this order.

## 1. Find the failing turn (durable store)

```bash
sqlite3 -readonly ~/.local/share/zarathushtra/zara.db \
  "SELECT sequence, turn_id, role, status, substr(error,1,80), created_at \
   FROM desktop_messages WHERE conversation_id='<id>' ORDER BY sequence"
```

- Rows are grouped by `turn_id`: a turn is user message, tool legs, assistant terminal.
- `assistant | error | assistant failed` = the turn-level failure terminal. The
  text is intentionally generic: failure reasons stay server-side
  (see `t/test_protocol_runtime.py`, "backend secret must stay server-side").
- `tool | error | tool execution failed` = the tool raised; `user | cancelled`
  = user-initiated cancel; `system | error | runtime command failed` = runtime layer.

## 2. Read the server log for the real cause

Server stdout/stderr location depends on launch path:

- repo `nix develop` desktop stack: `/tmp/opencode/zara-server.log`
  (and `/tmp/opencode/zara-desktop.log` for the UI process);
- systemd: `journalctl --user -u zara-server.service`.

Turn-level exceptions are logged with tracebacks since the 2026-12-09 fix
(`RuntimeHost._run_turn` now `logger.exception`s). Absence of a traceback for
older logs means the raiser must be inferred from stage boundaries.

## 3. Pin the failing stage with latency traces

```bash
python3 - <<'EOF'
import json, time
uptime = float(open('/proc/uptime').read().split()[0])
offset = time.time() - uptime   # wall epoch of monotonic 0
# then: wall = time.localtime(offset + event['monotonic_ns']/1e9)
EOF
```

Traces live at `~/.dotfiles/.local/state/zarathushtra/latency.jsonl` (or
`$XDG_STATE_HOME/zarathushtra/latency.jsonl`). Group by `trace_id`. Per leg the
sequence is `llm_request -> llm_first_token -> llm_final_token`.

- Tools complete, next leg records **no** `llm_request` → the raiser is in
  `agent_node` before the request boundary: the `check_provider_context` guard.
- `llm_request` recorded, no `llm_final_token` → provider/stream failure.
- No leg at all → routing/Prolog or turn lifecycle, not the model.

## 4. Known root cause: mid-turn context budget exhaustion (2026-12-09)

`ContextManager.build_messages` packs the turn to `[context].max_tokens` at
turn start; every tool leg appends provider-visible messages
(`_default_token_counter` charged `64 + JSON bytes` per message before issue
#605 — one token per byte, so multi-KB tool payloads multiplied fast; it now
charges `64 + ~4 bytes per token`). The next leg's `check_provider_context`
then raised `ContextBudgetError` and the turn died as "assistant failed".

Recovery now lives in `zara/agent/context.py::trim_provider_context` plus the
`agent_node` catch: per-leg trimming (oldest groups → clipped tool outputs →
transient/skill blocks), never breaking tool pairing, never rewriting history.
Loud failure (`ContextBudgetError` + host traceback log) is the contract when
nothing fits; `t/test_agent_leg_context_recovery.py` pins both paths.

## 5. Mirror checks

- The failing turn's context-owner history is not committed on failure
  (`process_async` cancels the turn lease), so a follow-up turn rebuilding
  with only 3-4 messages is expected, not data loss.
- `zara-server.service` restart-looping with "another zara-server owns the
  lock" is a duplicate-instance condition, not the chat failure itself; find
  the lock owner pid in the log line before blaming the service.
