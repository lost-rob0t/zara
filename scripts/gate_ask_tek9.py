"""Epic #532 gate: ask the tek9 question through the gate daemon's turn loop.

Submits the question as a real daemon turn (the same path the desktop and
android chat surfaces drive) and prints the assistant's answer text so the
citation can be verified.
"""

from __future__ import annotations

import json
import os
import time

os.environ["ZARA_DAEMON_ENDPOINT"] = "tcp://127.0.0.1:5590"
os.environ["ZARA_DAEMON_CURVE_PUBLIC_KEY"] = open("/tmp/opencode/gate_client_public.z85").read().strip()
os.environ["ZARA_DAEMON_CURVE_SECRET_KEY"] = open("/tmp/opencode/gate_client_secret.z85").read().strip()
os.environ["ZARA_DAEMON_CURVE_SERVER_PUBLIC_KEY"] = (
    json.load(open("/tmp/opencode/zara-gate-security/server-curve.json"))["public_key"]
)

from zara.daemon_client import create_daemon_client
from zara.runtime.commands import SubmitTurn

QUESTION = "In one short sentence: on what exact date did I name tek9, and in which chat? Cite the source."


def main() -> None:
    client = create_daemon_client()
    client.start().result(timeout=120)

    subscription = client.subscribe(maxsize=1000)

    receipt = client.submit(SubmitTurn(text=QUESTION)).result(timeout=60)
    turn_id = getattr(receipt, "turn_id", None)
    conversation_id = getattr(receipt, "conversation_id", None)
    print(f"turn accepted: turn_id={turn_id} conversation_id={conversation_id}")

    deadline = time.time() + 600
    answer_parts: list[str] = []
    while time.time() < deadline:
        try:
            envelope = subscription.get(timeout=10)
        except Exception:
            continue
        event = getattr(envelope, "event", envelope)
        etype = getattr(event, "type", None) or (event.get("type") if isinstance(event, dict) else None)
        if hasattr(etype, "value"):
            etype = etype.value
        text = getattr(event, "text", None)
        if text is None and isinstance(event, dict):
            text = event.get("text")
        if str(etype) in ("turn.accepted", "turn.started"):
            print(f"  event: {etype}")
            continue
        if text:
            answer_parts.append(str(text))
            print(f"  +{len(str(text))} chars")
        if etype and ("turn.completed" in str(etype) or "turn.failed" in str(etype)):
            print(f"  event: {etype}")
            break
    answer = "".join(answer_parts)
    print("=== ANSWER ===")
    print(answer if answer else "(no answer text captured)")


if __name__ == "__main__":
    main()
