"""Epic #532 gate: wire-level import E2E against the gate daemon.

Drives the exact import.* wire commands the android client sends
(ZaraImportWire.kt contract) over the authenticated ZARA/1 transport:
upload -> commit (digest gate) -> run (plugin -> memory) -> receipts.
"""

from __future__ import annotations

import hashlib
import json
import os
import sys
import zipfile
from pathlib import Path

os.environ["ZARA_DAEMON_ENDPOINT"] = "tcp://127.0.0.1:5590"
os.environ["ZARA_DAEMON_CURVE_PUBLIC_KEY"] = open("/tmp/opencode/gate_client_public.z85").read().strip()
os.environ["ZARA_DAEMON_CURVE_SECRET_KEY"] = open("/tmp/opencode/gate_client_secret.z85").read().strip()
os.environ["ZARA_DAEMON_CURVE_SERVER_PUBLIC_KEY"] = (
    json.load(open("/tmp/opencode/zara-gate-security/server-curve.json"))["public_key"]
)

from zara.daemon_client import create_daemon_client
from zara.runtime.commands import (
    ImportForget,
    ImportRun,
    ImportUploadBegin,
    ImportUploadChunk,
    ImportUploadCommit,
    ImportUploadCancel,
)

GATE_ZIP = os.environ["ZARA_IMPORT_GATE_ZIP"]
GATE_2024 = os.environ["ZARA_IMPORT_GATE_2024_JSON"]
STAGE = Path("/tmp/opencode/zara-gate-upload")
STAGE.mkdir(parents=True, exist_ok=True)


def wire_import(client, archive: Path, label: str) -> dict:
    size = archive.stat().st_size
    upload_id = f"gate-{label}"
    try:
        receipt = client.submit(
            ImportUploadBegin(upload_id=upload_id, name=archive.name, size_bytes=size)
        ).result(timeout=120)
    except Exception as error:
        print(f"[{label}] BEGIN FAILED: {type(error).__name__}: {error}")
        print(f"[{label}] detail: {getattr(error, 'code', None)!r} {getattr(error, 'body', None)!r} {error.args!r}")
        raise
    chunk_size = getattr(receipt, "chunk_size", 512 * 1024)
    print(f"[{label}] begin accepted; chunk_size={chunk_size}; size={size}")

    digest = hashlib.sha256()
    seq = 0
    with open(archive, "rb") as handle:
        while True:
            chunk = handle.read(chunk_size)
            if not chunk:
                break
            digest.update(chunk)
            seq += 1
            receipt = client.submit(
                ImportUploadChunk(upload_id=upload_id, seq=seq, payload=chunk)
            ).result(timeout=300)
            if seq % 200 == 0:
                print(f"[{label}] chunk {seq}")
    print(f"[{label}] uploaded {seq} chunks; sha256={digest.hexdigest()[:16]}...")

    receipt = client.submit(
        ImportUploadCommit(upload_id=upload_id, sha256=digest.hexdigest())
    ).result(timeout=120)
    verified = getattr(receipt, "sha256_verified", None)
    print(f"[{label}] commit sha256_verified={verified}")
    assert verified is True, "digest gate refused the commit"

    receipt = client.submit(
        ImportRun(
            upload_id=upload_id,
            provider="auto",
            dry_run=False,
            consent=True,
        )
    ).result(timeout=30 * 60)
    body = getattr(receipt, "result", None) or {}
    if isinstance(body, str):
        body = json.loads(body)
    print(f"[{label}] import result: stored={body.get('personal', {}).get('stored') or body.get('stored')}")
    return body


def main() -> None:
    client = create_daemon_client()
    client.start().result(timeout=120)

    stage_2024 = STAGE / "conversations-2024.zip"
    if not stage_2024.exists():
        with zipfile.ZipFile(stage_2024, "w", zipfile.ZIP_DEFLATED) as bundle:
            bundle.write(GATE_2024, arcname="conversations.json")
    result_2024 = wire_import(client, stage_2024, "2024")
    print("2024 RESULT:", json.dumps(result_2024)[:400])

    result_2026 = wire_import(client, Path(GATE_ZIP), "2026")
    print("2026 RESULT:", json.dumps(result_2026)[:400])
    print("WIRE E2E COMPLETE")


if __name__ == "__main__":
    sys.exit(main())
