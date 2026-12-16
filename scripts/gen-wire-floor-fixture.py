#!/usr/bin/env python3
"""Generate the wire-floor fixture from a shipped Android release tag.

The floor codec is the ZARA/1 text decoder of the oldest supported
client release (default v0.5.3). Its strict allowlists — envelope keys,
per-message-type body keys, and the known-type set — are extracted from
the Kotlin source at the tag and pinned as a reviewed JSON fixture. The
wire-floor contract test (t/test_wire_floor.py) replays daemon
emissions through this floor to guarantee old clients never receive
frames they must reject.

Regenerate after a new oldest-supported release ships:

    python scripts/gen-wire-floor-fixture.py --tag v0.5.4

Review the fixture diff before committing: the floor is a product
decision, not a build artifact.
"""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_CODEC = "android/app/src/main/java/ai/zara/app/runtime/ZaraTextCodec.kt"

FUNC_RE = re.compile(r"^    (?:private )?fun ", re.MULTILINE)
ARROW_RE = re.compile(r"^(\s+)((?:\"[a-z][a-z0-9.]*\"(?:\s*,)?\s*)+)->", re.MULTILINE)
LABEL_RE = re.compile(r'"([a-z][a-z0-9.]*)"')
KEY_RE = re.compile(r'"([^"]+)"')
BODY_SET_RE = re.compile(
    r"rejectUnknown\(\s*body\s*,\s*(?:setOf\((?P<keys>[^)]*)\)|emptySet\(\))"
)


def git_show(tag: str, path: str) -> str:
    result = subprocess.run(
        ["git", "show", f"{tag}:{path}"],
        cwd=ROOT,
        check=True,
        capture_output=True,
        text=True,
    )
    return result.stdout


def function_body(source: str, signature: str) -> str:
    """Return the source of the top-level-indent function containing `signature`."""
    start = source.index(signature)
    next_func = FUNC_RE.search(source, start + len(signature))
    end = next_func.start() if next_func else len(source)
    return source[start:end]


def branch_spans(body: str) -> list[tuple[set[str], str]]:
    """Yield (label set, branch source) for each when-branch, including `else`."""
    arrows = []
    for match in ARROW_RE.finditer(body):
        arrows.append((match.start(), set(LABEL_RE.findall(match.group(2)))))
    else_match = re.search(r"^\s+else\s*->", body, re.MULTILINE)
    if else_match is not None:
        arrows.append((else_match.start(), {"(else)"}))
    arrows.sort()
    spans: list[tuple[set[str], str]] = []
    for index, (pos, labels) in enumerate(arrows):
        arrow_end = body.index("->", pos) + 2
        end = arrows[index + 1][0] if index + 1 < len(arrows) else len(body)
        spans.append((labels, body[arrow_end:end]))
    return spans


def keys_from_span(span: str) -> tuple[set[str], bool]:
    keys: set[str] = set()
    observed = False
    for match in BODY_SET_RE.finditer(span):
        observed = True
        captured = match.group("keys")
        if captured is not None:
            keys.update(KEY_RE.findall(captured))
    return keys, observed


def extract_envelope_keys(source: str) -> list[str]:
    match = re.search(
        r"private val envelopeKeys = setOf\((?P<keys>.*?)\)\n", source, re.DOTALL
    )
    if match is None:
        raise SystemExit("envelopeKeys block not found in floor codec")
    keys = KEY_RE.findall(match.group("keys"))
    if not keys:
        raise SystemExit("envelopeKeys block parsed empty")
    return keys


def extract_hello_conditionals(span: str) -> dict[str, list[str]]:
    """hello.ok allowlists differ by negotiated version: >=2 adds turn_event_wait_ms."""
    sets = [
        sorted(set(KEY_RE.findall(match.group(1))))
        for match in re.finditer(r"setOf\((?P<keys>[^)]*)\)", span)
        if "version" in match.group("keys")
    ]
    if not sets:
        raise SystemExit("hello.ok allowlists not found")
    widest = max(sets, key=len)
    narrowest = min(sets, key=len)
    return {"v2_plus": widest, "v1": narrowest}


def extract_messages(source: str) -> dict[str, dict]:
    decode_body = function_body(source, "fun decode(frames")
    messages: dict[str, dict] = {}
    for labels, span in branch_spans(decode_body):
        keys, observed = keys_from_span(span)
        for label in labels:
            if label == "(else)":
                continue
            entry: dict = {"body_keys": sorted(keys) if observed else None}
            if label == "hello.ok":
                entry["conditional"] = extract_hello_conditionals(span)
            messages[label] = entry

    tool_body = None
    for signature in ("private fun decodeToolEvent", "fun decodeToolEvent"):
        if signature in source:
            tool_body = function_body(source, signature)
            break
    if tool_body is not None:
        # The tool.* allowlists live in decodeToolEvent; its else-branch is
        # tool.cancelled (verified against the tagged source).
        for labels, span in branch_spans(tool_body):
            keys, observed = keys_from_span(span)
            if not observed:
                continue
            targets = {"tool.cancelled"} if "(else)" in labels else labels - {"(else)"}
            for label in targets:
                previous = messages.get(label, {})
                existing = previous.get("body_keys")
                merged = keys if existing is None else set(existing) | keys
                messages[label] = {**previous, "body_keys": sorted(merged)}

    if not messages:
        raise SystemExit("no when-branches extracted from floor codec")
    return dict(sorted(messages.items()))


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--tag", default="v0.5.3")
    parser.add_argument("--codec-path", default=DEFAULT_CODEC)
    parser.add_argument(
        "--out",
        default="t/fixtures/wire_floor_v0_5_3.json",
        help="fixture path (keep the frozen floor in t/fixtures/)",
    )
    args = parser.parse_args()

    source = git_show(args.tag, args.codec_path)
    resolved = subprocess.run(
        ["git", "rev-parse", f"{args.tag}^{{commit}}"],
        cwd=ROOT,
        check=True,
        capture_output=True,
        text=True,
    ).stdout.strip()

    fixture = {
        "floor_tag": args.tag,
        "floor_source_sha": resolved,
        "codec_path": args.codec_path,
        "envelope_keys": extract_envelope_keys(source),
        "messages": extract_messages(source),
    }

    out_path = ROOT / args.out
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(fixture, indent=2) + "\n", encoding="utf-8")
    print(f"wrote {out_path} ({len(fixture['messages'])} message types)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
