"""Boot censor-rewrite of plaintext provider secrets (issue #621 slice 2b).

On config load, plaintext ``provider_secret(family(F), key('...'))``
literals are moved into the secret store (keystore, GPG fallback) and
the config file is atomically rewritten with ``censored('<entry-ref>')``
placeholders. The file keeps working, plaintext never persists, the
rewrite is idempotent, and it survives a read-only config directory.
All tests use injected fake store backends: no real keystore, no gpg.
"""

import logging
import os
import shutil
import subprocess

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from pathlib import Path
from typing import Dict, List, Optional, Tuple

import pytest

from zara.prolog_engine import PrologEngine, PrologStartupError, redact_secret_text
from zara.provider_secrets import (
    KeystoreUnavailable,
    ResolvedSecret,
    resolve_provider_secret,
    resolve_secret_binding,
)
from zara.config_censor import censor_user_provider_secrets

REPO_ROOT = Path(__file__).resolve().parent.parent
CANARY_KEY = "sk-canary-never-leak"


class FakeStoreBackend:
    """lookup/store backend with call recording, mirroring the real
    entry-ref naming convention so rewritten files are realistic."""

    def __init__(
        self,
        name: str,
        entries: Optional[Dict[str, str]] = None,
        fail: bool = False,
    ) -> None:
        self.name = name
        self.entries = dict(entries or {})
        self.fail = fail
        self.store_calls: List[Tuple[str, str]] = []
        self.lookup_calls: List[str] = []

    def lookup(self, family: str) -> Optional[str]:
        self.lookup_calls.append(family)
        if self.fail:
            raise KeystoreUnavailable(f"{self.name} down: {CANARY_KEY}")
        return self.entries.get(family)

    def store(self, family: str, secret: str) -> None:
        self.store_calls.append((family, secret))
        if self.fail:
            raise RuntimeError(f"{self.name} exploded: {CANARY_KEY}")
        self.entries[family] = secret

    def entry_ref(self, family: str) -> str:
        if self.name == "keystore":
            return f"keystore:provider:{family}"
        return f"gpg:provider-{family}"


def write_config(directory: Path, name: str, text: str) -> Path:
    path = directory / name
    path.write_text(text, encoding="utf-8")
    return path


def censor(
    directory: Path,
    *,
    keystore: Optional[FakeStoreBackend] = None,
    gpg: Optional[FakeStoreBackend] = None,
    targets: Tuple[str, ...] = ("config.pl",),
    reload_hook=None,
):
    return censor_user_provider_secrets(
        config_dir=directory,
        targets=targets,
        keystore=keystore if keystore is not None else FakeStoreBackend("keystore"),
        gpg=gpg if gpg is not None else FakeStoreBackend("gpg"),
        reload_hook=reload_hook,
    )


PLAINTEXT_CONFIG = (
    "% operator config\n"
    'project_name("Zara").\n'
    'provider_secret(family(image), key("sk-image-secret")).\n'
    'llm_model("llama3.2").\n'
)


# ---- (a) move + rewrite + end-to-end resolution ----


def test_plaintext_fact_is_moved_and_file_censored(tmp_path) -> None:
    path = write_config(tmp_path, "config.pl", PLAINTEXT_CONFIG)
    keystore = FakeStoreBackend("keystore")

    report = censor(tmp_path, keystore=keystore)

    assert keystore.store_calls == [("image", "sk-image-secret")]
    rewritten = path.read_text(encoding="utf-8")
    assert "sk-image-secret" not in rewritten
    assert (
        "provider_secret(family(image), censored('keystore:provider:image'))."
        in rewritten
    )
    assert 'project_name("Zara").' in rewritten
    assert report.moved == (("image", "keystore:provider:image"),)
    assert report.rewritten_files == (str(path),)


def test_censored_file_resolves_end_to_end_through_engine(
    tmp_path, monkeypatch
) -> None:
    xdg = tmp_path / "xdg"
    config_dir = xdg / "zarathushtra"
    config_dir.mkdir(parents=True)
    monkeypatch.setenv("XDG_CONFIG_HOME", str(xdg))
    # Boot on an empty config first: the boot censor's gate sees no
    # plaintext key facts, so only the faked pass below runs.
    engine = PrologEngine(REPO_ROOT / "main.pl")
    write_config(config_dir, "config.pl", PLAINTEXT_CONFIG)
    keystore = FakeStoreBackend("keystore")
    gpg = FakeStoreBackend("gpg")
    try:
        assert engine.reload_config()
        report = censor_user_provider_secrets(
            config_dir=config_dir,
            keystore=keystore,
            gpg=gpg,
            engine=engine,
            reload_hook=engine.reload_config,
        )
        assert report.moved == (("image", "keystore:provider:image"),)
        assert engine.get_provider_secret("image") == (
            "censored",
            "keystore:provider:image",
        )
        result = resolve_provider_secret("image", engine, keystore=keystore, gpg=gpg)
        assert getattr(result, "secret", None) == "sk-image-secret"
        assert result.source == "keystore"
        assert result.interim is False
    finally:
        engine.query_all("retractall(kb_config:provider_secret(_, _))")


# ---- (b) idempotency ----


def test_second_boot_is_fully_idempotent(tmp_path) -> None:
    path = write_config(tmp_path, "config.pl", PLAINTEXT_CONFIG)
    first = censor(tmp_path)
    assert first.moved

    before = path.read_text(encoding="utf-8")
    stat_before = path.stat()
    keystore = FakeStoreBackend("keystore", entries={"image": "sk-image-secret"})
    gpg = FakeStoreBackend("gpg")

    second = censor(tmp_path, keystore=keystore, gpg=gpg)

    assert second.moved == ()
    assert second.reused == ()
    assert second.rewritten_files == ()
    assert keystore.store_calls == []
    assert gpg.store_calls == []
    assert path.read_text(encoding="utf-8") == before
    assert path.stat().st_mtime_ns == stat_before.st_mtime_ns


# ---- (c) read-only config dir ----


def _assert_read_only_contract(tmp_path, path, report, keystore, caplog) -> None:
    """The full read-only contract, independent of how the failure was
    induced: the store still receives the secret, the rewrite does not
    land, the log is loud and redacted, no partial files exist, and
    resolution keeps working in-memory through the interim path."""
    assert keystore.store_calls == [("image", "sk-image-secret")]
    assert report.rewritten_files == ()
    assert report.moved == (("image", "keystore:provider:image"),)
    assert path.read_text(encoding="utf-8") == PLAINTEXT_CONFIG
    assert caplog.text  # loud
    assert CANARY_KEY not in caplog.text
    assert not list(tmp_path.glob("*.censor-tmp"))
    assert not list(tmp_path.glob("config.pl.*"))
    # In-memory continuation: the plaintext interim path still resolves
    # on this boot (keystore down or not).
    result = resolve_secret_binding(
        "image",
        ("key", "sk-image-secret"),
        keystore=FakeStoreBackend("keystore"),
        gpg=FakeStoreBackend("gpg"),
    )
    assert isinstance(result, ResolvedSecret)
    assert result.source == "config_plaintext"
    assert result.interim is True


def test_read_only_dir_denied_at_the_atomic_write_keeps_working(
    tmp_path, caplog, monkeypatch
) -> None:
    """Read-only contract, simulated at the atomic-write primitive.

    The chmod-based variant below is user-dependent: the CI container
    runs as root and root bypasses directory permission bits, so the
    rename succeeded there and the old test failed on master's battery.
    Denying os.replace exercises the same failure boundary without
    depending on the effective uid.
    """
    path = write_config(tmp_path, "config.pl", PLAINTEXT_CONFIG)
    keystore = FakeStoreBackend("keystore")

    def deny_replace(src, dst, **kwargs):
        raise PermissionError(f"read-only configuration directory: {dst}")

    monkeypatch.setattr(os, "replace", deny_replace)
    with caplog.at_level(logging.WARNING, logger="zara.config_censor"):
        report = censor(tmp_path, keystore=keystore)
    _assert_read_only_contract(tmp_path, path, report, keystore, caplog)


@pytest.mark.skipif(
    os.geteuid() == 0,
    reason=(
        "root bypasses directory permission bits (CAP_DAC_OVERRIDE); "
        "test_read_only_dir_denied_at_the_atomic_write_keeps_working "
        "covers this contract on CI"
    ),
)
def test_read_only_config_dir_chmod_keeps_working(tmp_path, caplog) -> None:
    """Same contract via a real read-only directory; only meaningful
    for non-root processes."""
    path = write_config(tmp_path, "config.pl", PLAINTEXT_CONFIG)
    keystore = FakeStoreBackend("keystore")
    os.chmod(tmp_path, 0o500)
    try:
        with caplog.at_level(logging.WARNING, logger="zara.config_censor"):
            report = censor(tmp_path, keystore=keystore)
    finally:
        os.chmod(tmp_path, 0o700)
    _assert_read_only_contract(tmp_path, path, report, keystore, caplog)


# ---- (d) malformed facts: redacted diagnostic, runtime continues ----


def test_malformed_fact_is_redacted_and_runtime_continues(tmp_path, caplog) -> None:
    config = (
        'provider_secret(family(123), key("' + CANARY_KEY + '")).\n'
        'provider_secret(family(search), key("sk-search-secret")).\n'
    )
    path = write_config(tmp_path, "config.pl", config)
    keystore = FakeStoreBackend("keystore")

    with caplog.at_level(logging.WARNING, logger="zara.config_censor"):
        report = censor(tmp_path, keystore=keystore)

    assert keystore.store_calls == [("search", "sk-search-secret")]
    assert report.moved == (("search", "keystore:provider:search"),)
    rewritten = path.read_text(encoding="utf-8")
    assert 'family(123)' in rewritten  # untouched, never guessed at
    assert "censored('keystore:provider:search')" in rewritten
    assert CANARY_KEY not in caplog.text
    assert "sk-search-secret" not in caplog.text
    assert caplog.text  # the skip is logged, redacted


# ---- (e) minimal diff: only affected facts touched ----


def test_minimal_diff_only_affected_lines_change(tmp_path) -> None:
    config = (
        "% header comment\n"
        'project_name("Zara").\n'
        'provider_secret(family(image), key("sk-image-secret")).\n'
        'provider_secret(family(search), key("sk-search-secret")).\n'
        'llm_model("llama3.2").\n'
        "% footer comment\n"
    )
    path = write_config(tmp_path, "config.pl", config)
    original_lines = config.splitlines(keepends=True)

    censor(tmp_path)

    rewritten = path.read_text(encoding="utf-8")
    new_lines = rewritten.splitlines(keepends=True)
    assert len(new_lines) == len(original_lines)
    changed = [
        (i, old, new)
        for i, (old, new) in enumerate(zip(original_lines, new_lines))
        if old != new
    ]
    assert [i for i, _old, _new in changed] == [2, 3]
    assert new_lines[2] == (
        "provider_secret(family(image), censored('keystore:provider:image')).\n"
    )
    assert new_lines[3] == (
        "provider_secret(family(search), censored('keystore:provider:search')).\n"
    )
    # Everything else is byte-identical.
    for i, old in enumerate(original_lines):
        if i not in (2, 3):
            assert new_lines[i] == old


# ---- (f) mixed key + env facts ----


def test_env_fact_is_untouched_and_key_fact_censored(tmp_path) -> None:
    config = (
        "provider_secret(family(tts), env('TTS_API_KEY')).\n"
        'provider_secret(family(stt), key("sk-stt-secret")).\n'
    )
    path = write_config(tmp_path, "config.pl", config)
    keystore = FakeStoreBackend("keystore")

    report = censor(tmp_path, keystore=keystore)

    rewritten = path.read_text(encoding="utf-8")
    assert rewritten.splitlines(keepends=True)[0] == (
        "provider_secret(family(tts), env('TTS_API_KEY')).\n"
    )
    assert "censored('keystore:provider:stt')" in rewritten
    assert report.moved == (("stt", "keystore:provider:stt"),)
    assert keystore.store_calls == [("stt", "sk-stt-secret")]


# ---- store semantics ----


def test_existing_keystore_entry_is_reused_not_overwritten(tmp_path, caplog) -> None:
    write_config(tmp_path, "config.pl", PLAINTEXT_CONFIG)
    keystore = FakeStoreBackend("keystore", entries={"image": "sk-ui-set"})

    with caplog.at_level(logging.WARNING, logger="zara.config_censor"):
        report = censor(tmp_path, keystore=keystore)

    assert keystore.store_calls == []
    assert report.reused == (("image", "keystore:provider:image"),)
    rewritten = (tmp_path / "config.pl").read_text(encoding="utf-8")
    assert "censored('keystore:provider:image')" in rewritten
    assert "sk-image-secret" not in rewritten
    # R10 F3: the reuse path silently discards the operator's fresh
    # plaintext value in favor of the stored entry — a data-loss shape
    # that must be surfaced at WARNING (family + entry ref, no values).
    reuse_warnings = [
        record
        for record in caplog.records
        if record.levelno == logging.WARNING and "image" in record.getMessage()
    ]
    assert reuse_warnings, "the discarded plaintext fact must be logged at WARNING"
    assert "keystore:provider:image" in reuse_warnings[0].getMessage()
    assert "sk-ui-set" not in caplog.text


def test_gpg_fallback_when_keystore_unavailable(tmp_path) -> None:
    write_config(tmp_path, "config.pl", PLAINTEXT_CONFIG)
    keystore = FakeStoreBackend("keystore", fail=True)
    gpg = FakeStoreBackend("gpg")

    report = censor(tmp_path, keystore=keystore, gpg=gpg)

    assert gpg.store_calls == [("image", "sk-image-secret")]
    assert report.moved == (("image", "gpg:provider-image"),)
    rewritten = (tmp_path / "config.pl").read_text(encoding="utf-8")
    assert "censored('gpg:provider-image')" in rewritten


def test_both_stores_failing_keeps_plaintext_loudly(tmp_path, caplog) -> None:
    path = write_config(tmp_path, "config.pl", PLAINTEXT_CONFIG)
    keystore = FakeStoreBackend("keystore", fail=True)
    gpg = FakeStoreBackend("gpg", fail=True)

    with caplog.at_level(logging.WARNING, logger="zara.config_censor"):
        report = censor(tmp_path, keystore=keystore, gpg=gpg)

    assert report.moved == ()
    assert report.store_failed == ("image",)
    assert path.read_text(encoding="utf-8") == PLAINTEXT_CONFIG
    assert caplog.text
    assert CANARY_KEY not in caplog.text


def test_duplicate_family_last_fact_wins_and_all_lines_censored(tmp_path) -> None:
    base = write_config(tmp_path, "config.pl", 'provider_secret(family(llm), key("sk-old")).\n')
    local = write_config(
        tmp_path, "config.local.pl", 'provider_secret(family(llm), key("sk-new")).\n'
    )
    keystore = FakeStoreBackend("keystore")

    report = censor(tmp_path, keystore=keystore, targets=("config.pl", "config.local.pl"))

    assert keystore.store_calls == [("llm", "sk-new")]
    assert report.moved == (("llm", "keystore:provider:llm"),)
    assert "sk-old" not in base.read_text(encoding="utf-8")
    assert "sk-new" not in local.read_text(encoding="utf-8")
    assert "censored('keystore:provider:llm')" in base.read_text(encoding="utf-8")
    assert "censored('keystore:provider:llm')" in local.read_text(encoding="utf-8")


def test_kb_config_qualified_fact_is_censored(tmp_path) -> None:
    path = write_config(
        tmp_path,
        "config.pl",
        "kb_config:provider_secret(family(llm), key('sk-llm-secret')).\n",
    )
    censor(tmp_path)
    rewritten = path.read_text(encoding="utf-8")
    assert rewritten == (
        "kb_config:provider_secret(family(llm), "
        "censored('keystore:provider:llm')).\n"
    )


def test_multiline_fact_is_skipped_with_redacted_log(tmp_path, caplog) -> None:
    config = (
        "provider_secret(family(image),\n"
        '    key("' + CANARY_KEY + '")).\n'
        'provider_secret(family(search), key("sk-search-secret")).\n'
    )
    path = write_config(tmp_path, "config.pl", config)

    with caplog.at_level(logging.WARNING, logger="zara.config_censor"):
        report = censor(tmp_path)

    rewritten = path.read_text(encoding="utf-8")
    assert CANARY_KEY in rewritten  # left in place, never half-rewritten
    assert "censored('keystore:provider:search')" in rewritten
    assert report.moved == (("search", "keystore:provider:search"),)
    assert CANARY_KEY not in caplog.text
    assert caplog.text


def test_censored_and_env_files_produce_empty_report(tmp_path, caplog) -> None:
    write_config(
        tmp_path,
        "config.pl",
        "provider_secret(family(image), censored('keystore:provider:image')).\n"
        "provider_secret(family(tts), env('TTS_API_KEY')).\n",
    )
    keystore = FakeStoreBackend("keystore")

    with caplog.at_level(logging.INFO, logger="zara.config_censor"):
        report = censor(tmp_path, keystore=keystore)

    assert report.moved == ()
    assert report.rewritten_files == ()
    assert keystore.store_calls == []
    assert keystore.lookup_calls == []
    assert "provider_secret" not in caplog.text or CANARY_KEY not in caplog.text


def test_report_never_carries_secret_material(tmp_path) -> None:
    write_config(tmp_path, "config.pl", PLAINTEXT_CONFIG)
    report = censor(tmp_path)
    rendered = repr(report)
    assert CANARY_KEY not in rendered
    assert "sk-image-secret" not in rendered


def test_no_config_file_at_all_is_a_no_op(tmp_path) -> None:
    keystore = FakeStoreBackend("keystore")
    report = censor(tmp_path, keystore=keystore)
    assert report.moved == ()
    assert keystore.store_calls == []
    assert keystore.lookup_calls == []


# ---- boot wiring + exception hygiene ----


@pytest.fixture
def isolated_engine(tmp_path, monkeypatch) -> PrologEngine:
    xdg = tmp_path / "xdg"
    (xdg / "zarathushtra").mkdir(parents=True)
    monkeypatch.setenv("XDG_CONFIG_HOME", str(xdg))
    engine = PrologEngine(REPO_ROOT / "main.pl")
    yield engine
    engine.query_all("retractall(kb_config:provider_secret(_, _))")


def test_boot_fires_the_censor_hook(monkeypatch) -> None:
    calls: List[dict] = []
    monkeypatch.setattr(
        "zara.prolog_engine.censor_user_provider_secrets",
        lambda **kwargs: calls.append(kwargs) or None,
    )
    engine = PrologEngine(REPO_ROOT / "main.pl")
    try:
        assert len(calls) == 1
        assert calls[0]["engine"] is engine
    finally:
        engine.query_all("retractall(kb_config:provider_secret(_, _))")


def test_boot_censor_failure_never_breaks_boot(monkeypatch) -> None:
    def boom(**kwargs):
        raise RuntimeError("censor exploded")

    monkeypatch.setattr(
        "zara.prolog_engine.censor_user_provider_secrets", boom
    )
    engine = PrologEngine(REPO_ROOT / "main.pl")
    try:
        assert engine.query_once("config_loader:user_config_path(_)") is not None
    finally:
        engine.query_all("retractall(kb_config:provider_secret(_, _))")


def test_engine_gate_skips_censor_without_plaintext_facts(
    isolated_engine: PrologEngine, tmp_path
) -> None:
    keystore = FakeStoreBackend("keystore")
    gpg = FakeStoreBackend("gpg")
    report = censor_user_provider_secrets(
        config_dir=tmp_path / "nowhere",
        keystore=keystore,
        gpg=gpg,
        engine=isolated_engine,
    )
    assert report.moved == ()
    assert keystore.store_calls == []
    assert keystore.lookup_calls == []


def test_redact_secret_text_masks_key_literals() -> None:
    text = (
        "error(domain_error(zarathushtra_user_config_fact, "
        "provider_secret(family(image), key('" + CANARY_KEY + "')), "
        "context('/tmp/config.pl', 'unsupported')))"
    )
    redacted = redact_secret_text(text)
    assert CANARY_KEY not in redacted
    assert "key(<redacted>)" in redacted
    assert "family(image)" in redacted


def test_consult_failure_redacts_key_literals(
    isolated_engine: PrologEngine, monkeypatch
) -> None:
    def boom(_path):
        raise Exception(
            "domain_error: provider_secret(family(image), key('" + CANARY_KEY + "'))"
        )

    monkeypatch.setattr(isolated_engine.prolog, "consult", boom)
    with pytest.raises(PrologStartupError) as excinfo:
        isolated_engine.consult(REPO_ROOT / "main.pl")
    assert CANARY_KEY not in str(excinfo.value)


# ---- R10 F1: the quote-free literal must be redacted at the loader's
# ---- throw site, before SWI renders the term to stderr ----


def test_swi_stderr_does_not_leak_malformed_secret_fact(tmp_path) -> None:
    if shutil.which("swipl") is None:
        pytest.skip("swipl not available")
    config_dir = tmp_path / "zarathushtra"
    config_dir.mkdir(parents=True)
    giant = "plainlowercanary" * 300
    (config_dir / "config.pl").write_text(
        f"provider_secret(family(search), key({giant})).\n", encoding="utf-8"
    )
    result = subprocess.run(
        [
            "swipl",
            "-q",
            "-s",
            "modules/config_loader.pl",
            "-g",
            "config_loader:reload_user_config",
        ],
        cwd=str(REPO_ROOT),
        env={**os.environ, "XDG_CONFIG_HOME": str(tmp_path)},
        capture_output=True,
        text=True,
        timeout=120,
    )
    output = result.stdout + result.stderr
    assert giant not in output
    assert "<redacted>" in output


def test_engine_boot_with_malformed_secret_fact_leaks_nothing(
    tmp_path, monkeypatch
) -> None:
    xdg = tmp_path / "xdg"
    config_dir = xdg / "zarathushtra"
    config_dir.mkdir(parents=True)
    monkeypatch.setenv("XDG_CONFIG_HOME", str(xdg))
    giant = "plainlowercanary" * 300
    (config_dir / "config.pl").write_text(
        f"provider_secret(family(search), key({giant})).\n", encoding="utf-8"
    )
    with pytest.raises(PrologStartupError) as excinfo:
        PrologEngine(REPO_ROOT / "main.pl")
    assert giant not in str(excinfo.value)
