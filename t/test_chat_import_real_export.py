"""Epic #532 real-export recall gate (skipped without the operator's archives).

Imports the operator's real ChatGPT exports through the merged chat-import
pipeline (ChatGPTProvider -> apply_imported_records) into a throwaway
persistent Chroma store with real ONNX embeddings, then asks the tek9 naming
question and asserts a dated, citable answer.

Run locally only:

    ZARA_IMPORT_GATE_ZIP=<2026 sharded zip> \
    ZARA_IMPORT_GATE_2024_JSON=<2024 conversations.json> \
    nix develop -c python -m pytest -q t/test_chat_import_real_export.py

Never runs in CI: both env vars are required and contain no personal data in
this repository.
"""

from __future__ import annotations

import json
import os
import tempfile
from pathlib import Path

import pytest

ZARA_MEMORY_TARGET = "zara.memory"
REQUIRED_ENV = ("ZARA_IMPORT_GATE_ZIP", "ZARA_IMPORT_GATE_2024_JSON")

pytest.importorskip("chromadb", reason="real-export gate needs chromadb")

pytestmark = [
    pytest.mark.skipif(
        not all(os.environ.get(name) for name in REQUIRED_ENV),
        reason="real-export gate needs ZARA_IMPORT_GATE_ZIP and ZARA_IMPORT_GATE_2024_JSON",
    ),
    pytest.mark.usefixtures("_gate_store"),
]


@pytest.fixture(scope="module")
def _gate_store():
    tmp = tempfile.mkdtemp(prefix="zara-gate-532-")
    os.environ["ZARA_GATE_STORE_DIR"] = tmp
    yield tmp


def _memory_manager(store_dir: Path):
    from zara.memory import MemoryManager

    return MemoryManager(
        collection_name="zara_memory",
        persist_directory=str(store_dir / "chroma"),
    )


def _parse_records(provider, path: str):
    return list(provider.parse(path))


def _import_all(records, source: str, manager):
    return manager.apply_imported_records(
        records,
        source=source,
    )


def test_tek9_naming_recall_with_citation(_gate_store) -> None:
    from zara.chat_import.providers.chatgpt import ChatGPTProvider

    zip_path = os.environ["ZARA_IMPORT_GATE_ZIP"]
    json_2024 = os.environ["ZARA_IMPORT_GATE_2024_JSON"]

    provider = ChatGPTProvider()
    assert provider.detect(zip_path) >= 0.9

    work = Path(_gate_store) / "2024"
    work.mkdir(parents=True, exist_ok=True)
    (work / "conversations.json").write_text(
        Path(json_2024).read_text(encoding="utf-8"), encoding="utf-8"
    )
    assert provider.detect(str(work)) >= 0.5

    records_2026 = _parse_records(provider, zip_path)
    records_2024 = _parse_records(provider, str(work))
    assert records_2026, "2026 export parsed no records"
    assert records_2024, "2024 export parsed no records"

    manager = _memory_manager(Path(_gate_store))
    applied_2026 = _import_all(records_2026, "chatgpt", manager)
    applied_2024 = _import_all(records_2024, "chatgpt", manager)
    assert applied_2026.stored > 4000
    assert applied_2024.stored > 1000

    hits = manager.retrieve(
        "when did I name tek9? the project was named from a project name generator chat",
        k=10,
    )
    assert hits, "tek9 naming recall returned no hits"
    assert hits[0].get("effective_time", "").startswith("2023-10-04"), (
        f"top hit is {hits[0].get('title')!r} @ {hits[0].get('effective_time')!r}, "
        "expected the Project Name Generator naming conversation first"
    )

    naming_hits = [
        h
        for h in hits
        if h.get("source") == "chatgpt"
        and str(h.get("conversation_id", "")).startswith("64d4eaab")
    ]
    assert naming_hits, (
        "no hit cites the Project Name Generator conversation; "
        f"top sources: {[h.get('conversation_id', '')[:8] for h in hits[:5]]}"
    )
    named = naming_hits[0]
    assert (named.get("effective_time") or "").startswith("2023-10-04"), (
        f"naming hit effective_time is {named.get('effective_time')!r}, expected 2023-10-04"
    )
    assert named.get("export_sha"), "naming hit carries no export_sha citation"
    blob = json.dumps(named).lower()
    assert "project name generator" in blob or "tek9" in blob
