"""Generic provider secret resolution through one seam.

Forgejo #621 slice 2: the provider_secret/2 fact surface (key fact wins
over env fact), the target source chain keystore -> GPG -> env var ->
config plaintext (interim), fail-closed fall-through on backend errors,
and missing-key diagnostics that never carry secret material.
"""

import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from pathlib import Path
from typing import List, Optional

import pytest

from zara.prolog_engine import PrologEngine, _prolog_atom
from zara.provider_secrets import (
    EnvVarSource,
    GpgBackend,
    GpgDecryptionError,
    KeystoreBackend,
    KeystoreUnavailable,
    MissingSecret,
    ResolvedSecret,
    resolve_provider_secret,
    resolve_secret_binding,
)

REPO_ROOT = Path(__file__).resolve().parent.parent
CONFIG_PL = REPO_ROOT / "kb" / "config.pl"


def engine() -> PrologEngine:
    return PrologEngine(REPO_ROOT / "main.pl")


RESET_GOAL = (
    "retractall(kb_config:provider_secret(_, _)), "
    "retractall(kb_config:provider(_, _))"
)


def reset_provider_secrets(eng: PrologEngine) -> None:
    # PySWIP is one process-wide runtime: asserted clauses persist across
    # engine instances. Retract the secret facts, then re-consult the
    # packaged defaults (which contain no provider_secret clauses on
    # purpose) for a deterministic base state.
    eng.query_all(RESET_GOAL)
    eng.consult(CONFIG_PL)


@pytest.fixture
def registry() -> PrologEngine:
    eng = engine()
    reset_provider_secrets(eng)
    yield eng
    reset_provider_secrets(eng)


class FakeSource:
    """Minimal resolution source with call recording for order assertions."""

    def __init__(
        self,
        name: str,
        result: Optional[str] = None,
        error: Optional[BaseException] = None,
        calls: Optional[List[str]] = None,
    ) -> None:
        self.name = name
        self.result = result
        self.error = error
        self.calls = calls if calls is not None else []

    def lookup(self, family: str) -> Optional[str]:
        self.calls.append(self.name)
        if self.error is not None:
            raise self.error
        return self.result


CANARY_KEY = "sk-canary-never-leak"
CANARY_ENV_VALUE = "sk-env-canary-never-leak"


# ---- chain precedence (pure resolution, injected fakes assert order) ----


def test_keystore_hit_short_circuits_the_chain() -> None:
    calls: List[str] = []
    keystore = FakeSource("keystore", result="sk-store", calls=calls)
    gpg = FakeSource("gpg", result="sk-gpg", calls=calls)
    result = resolve_secret_binding(
        "image", ("env", "IMAGE_API_KEY"), keystore=keystore, gpg=gpg
    )
    assert calls == ["keystore"]
    assert isinstance(result, ResolvedSecret)
    assert result.source == "keystore"
    assert result.secret == "sk-store"
    assert result.interim is False


def test_gpg_beats_env_var_when_keystore_misses() -> None:
    calls: List[str] = []
    keystore = FakeSource("keystore", calls=calls)
    gpg = FakeSource("gpg", result="sk-gpg", calls=calls)
    result = resolve_secret_binding(
        "image",
        ("env", "IMAGE_API_KEY"),
        keystore=keystore,
        gpg=gpg,
        environ={"IMAGE_API_KEY": CANARY_ENV_VALUE},
    )
    assert calls == ["keystore", "gpg"]
    assert isinstance(result, ResolvedSecret)
    assert result.source == "gpg"
    assert result.secret == "sk-gpg"


def test_env_var_beats_plaintext_for_env_binding() -> None:
    calls: List[str] = []
    keystore = FakeSource("keystore", calls=calls)
    gpg = FakeSource("gpg", calls=calls)
    env = FakeSource("env", result=CANARY_ENV_VALUE, calls=calls)
    result = resolve_secret_binding(
        "image",
        ("env", "IMAGE_API_KEY"),
        keystore=keystore,
        gpg=gpg,
        env_source=env,
    )
    assert calls == ["keystore", "gpg", "env"]
    assert isinstance(result, ResolvedSecret)
    assert result.source == "env"
    assert result.secret == CANARY_ENV_VALUE
    assert result.interim is False


def test_plaintext_is_the_interim_last_resort_for_key_binding() -> None:
    calls: List[str] = []
    keystore = FakeSource("keystore", calls=calls)
    gpg = FakeSource("gpg", calls=calls)
    plaintext = FakeSource("config_plaintext", result=CANARY_KEY, calls=calls)
    result = resolve_secret_binding(
        "image",
        ("key", CANARY_KEY),
        keystore=keystore,
        gpg=gpg,
        plaintext_source=plaintext,
    )
    assert calls == ["keystore", "gpg", "config_plaintext"]
    assert isinstance(result, ResolvedSecret)
    assert result.source == "config_plaintext"
    assert result.secret == CANARY_KEY
    assert result.interim is True
    assert [attempt.outcome for attempt in result.attempts] == [
        "miss",
        "miss",
        "hit",
    ]


def test_key_binding_never_consults_env_sources() -> None:
    # The env fact is shadowed by the key fact in Prolog; the chain for a
    # key binding must not consult any env var either.
    calls: List[str] = []
    keystore = FakeSource("keystore", calls=calls)
    gpg = FakeSource("gpg", calls=calls)
    env = FakeSource("env", calls=calls)
    plaintext = FakeSource("config_plaintext", result=CANARY_KEY, calls=calls)
    result = resolve_secret_binding(
        "image",
        ("key", CANARY_KEY),
        keystore=keystore,
        gpg=gpg,
        env_source=env,
        plaintext_source=plaintext,
    )
    assert "env" not in calls
    assert calls == ["keystore", "gpg", "config_plaintext"]
    assert isinstance(result, ResolvedSecret)
    assert result.source == "config_plaintext"
    assert result.secret == CANARY_KEY


# ---- missing-key diagnostics ----


def test_all_sources_missing_yields_structured_diagnostic() -> None:
    calls: List[str] = []
    result = resolve_secret_binding(
        "image",
        ("env", "ZARA_NO_SUCH_VAR"),
        keystore=FakeSource("keystore", calls=calls),
        gpg=FakeSource("gpg", calls=calls),
        environ={},
    )
    assert isinstance(result, MissingSecret)
    assert result.family == "image"
    assert result.binding == "env"
    assert [attempt.source for attempt in result.attempts] == [
        "keystore",
        "gpg",
        "env",
    ]
    assert all(attempt.outcome == "miss" for attempt in result.attempts)


def test_missing_fact_diagnostic_only_tries_family_scoped_stores() -> None:
    calls: List[str] = []
    result = resolve_secret_binding(
        "nosuchfamily",
        None,
        keystore=FakeSource("keystore", calls=calls),
        gpg=FakeSource("gpg", calls=calls),
    )
    assert isinstance(result, MissingSecret)
    assert result.binding is None
    assert [attempt.source for attempt in result.attempts] == ["keystore", "gpg"]


def test_diagnostics_never_contain_secret_material() -> None:
    rendered = repr(
        resolve_secret_binding(
            "image",
            ("key", CANARY_KEY),
            keystore=FakeSource("keystore"),
            gpg=FakeSource("gpg"),
            environ={"IMAGE_API_KEY": CANARY_ENV_VALUE},
        )
    )
    assert CANARY_KEY not in rendered
    assert CANARY_ENV_VALUE not in rendered


def test_resolved_secret_repr_masks_the_value() -> None:
    result = resolve_secret_binding(
        "image", ("key", CANARY_KEY), keystore=FakeSource("keystore")
    )
    assert isinstance(result, ResolvedSecret)
    assert result.secret == CANARY_KEY
    assert CANARY_KEY not in repr(result)
    assert CANARY_KEY not in str(result)


# ---- fail-closed on backend errors ----


def test_raising_keystore_falls_through_to_next_source() -> None:
    calls: List[str] = []
    boom = RuntimeError(f"keystore exploded: {CANARY_KEY}")
    result = resolve_secret_binding(
        "image",
        ("env", "IMAGE_API_KEY"),
        keystore=FakeSource("keystore", error=boom, calls=calls),
        gpg=FakeSource("gpg", result="sk-gpg", calls=calls),
        environ={"IMAGE_API_KEY": CANARY_ENV_VALUE},
    )
    assert calls == ["keystore", "gpg"]
    assert isinstance(result, ResolvedSecret)
    assert result.source == "gpg"
    keystore_attempt = result.attempts[0]
    assert keystore_attempt.outcome == "error"
    assert keystore_attempt.detail == "RuntimeError"
    # The exception message carried secret-shaped material; it must not
    # surface anywhere in the resolution result.
    assert CANARY_KEY not in repr(result)


def test_gpg_error_falls_through_to_env_var() -> None:
    calls: List[str] = []
    result = resolve_secret_binding(
        "image",
        ("env", "IMAGE_API_KEY"),
        keystore=FakeSource("keystore", calls=calls),
        gpg=FakeSource("gpg", error=GpgDecryptionError("gpg exit 2"), calls=calls),
        env_source=FakeSource("env", result=CANARY_ENV_VALUE, calls=calls),
    )
    assert calls == ["keystore", "gpg", "env"]
    assert isinstance(result, ResolvedSecret)
    assert result.source == "env"
    assert result.attempts[1].outcome == "error"


def test_all_backends_erroring_still_yields_structured_diagnostic() -> None:
    # With no binding fact at all, only the family-scoped stores are
    # consulted; both erroring still yields a structured diagnostic.
    result = resolve_secret_binding(
        "nosuchfamily",
        None,
        keystore=FakeSource("keystore", error=RuntimeError("down")),
        gpg=FakeSource("gpg", error=GpgDecryptionError("gpg exit 2")),
    )
    assert isinstance(result, MissingSecret)
    assert result.binding is None
    assert [(a.source, a.outcome) for a in result.attempts] == [
        ("keystore", "error"),
        ("gpg", "error"),
    ]


def test_plaintext_follows_erroring_backends() -> None:
    calls: List[str] = []
    result = resolve_secret_binding(
        "image",
        ("key", CANARY_KEY),
        keystore=FakeSource("keystore", error=RuntimeError("down"), calls=calls),
        gpg=FakeSource("gpg", error=GpgDecryptionError("gpg exit 2"), calls=calls),
        plaintext_source=FakeSource("config_plaintext", result=CANARY_KEY, calls=calls),
    )
    assert calls == ["keystore", "gpg", "config_plaintext"]
    assert isinstance(result, ResolvedSecret)
    assert [attempt.outcome for attempt in result.attempts] == [
        "error",
        "error",
        "hit",
    ]
    assert result.source == "config_plaintext"


def test_unavailable_keystore_is_reported_and_skipped() -> None:
    result = resolve_secret_binding(
        "image",
        ("env", "IMAGE_API_KEY"),
        keystore=FakeSource("keystore", error=KeystoreUnavailable("keyring not installed")),
        gpg=FakeSource("gpg"),
        environ={"IMAGE_API_KEY": CANARY_ENV_VALUE},
    )
    assert isinstance(result, ResolvedSecret)
    assert result.attempts[0].outcome == "unavailable"
    assert result.attempts[0].detail == "keyring not installed"
    assert result.source == "env"


# ---- interim plaintext + empty-value guards ----


def test_empty_keystore_password_counts_as_miss() -> None:
    result = resolve_secret_binding(
        "image",
        ("env", "IMAGE_API_KEY"),
        keystore=FakeSource("keystore", result=""),
        gpg=FakeSource("gpg", result="sk-gpg"),
    )
    assert isinstance(result, ResolvedSecret)
    assert result.source == "gpg"


def test_empty_env_var_value_counts_as_miss() -> None:
    result = resolve_secret_binding(
        "image",
        ("env", "IMAGE_API_KEY"),
        keystore=FakeSource("keystore"),
        gpg=FakeSource("gpg"),
        environ={"IMAGE_API_KEY": ""},
    )
    assert isinstance(result, MissingSecret)
    assert result.attempts[-1].source == "env"


# ---- GPG backend edges (fake runner; gpg CLI never executed) ----


def test_gpg_missing_entry_file_is_a_miss(tmp_path) -> None:
    def must_not_run(argv):
        raise AssertionError("gpg must not be invoked when no entry exists")

    backend = GpgBackend(secrets_dir=tmp_path, runner=must_not_run)
    assert backend.lookup("image") is None


def test_gpg_decrypt_failure_is_an_error_without_stderr_leak(tmp_path) -> None:
    entry = tmp_path / "provider-image.asc"
    entry.write_text("-----BEGIN PGP MESSAGE-----\nnot-really\n")
    stderr_canary = f"gpg says: {CANARY_KEY}"

    def failing_runner(argv):
        return 2, b"", stderr_canary.encode()

    backend = GpgBackend(secrets_dir=tmp_path, runner=failing_runner)
    result = resolve_secret_binding(
        "image", ("key", "unused-fact"), keystore=FakeSource("keystore"), gpg=backend
    )
    assert isinstance(result, ResolvedSecret)
    assert result.source == "config_plaintext"
    gpg_attempt = result.attempts[1]
    assert gpg_attempt.outcome == "error"
    assert gpg_attempt.detail == "GpgDecryptionError"
    assert CANARY_KEY not in repr(result)


def test_gpg_decrypt_success_strips_trailing_newline(tmp_path) -> None:
    entry = tmp_path / "provider-image.asc"
    entry.write_text("ciphertext")

    def runner(argv):
        assert argv[0] == "gpg"
        assert "--decrypt" in argv
        assert str(entry) in argv
        return 0, b"sk-gpg-value\n", b""

    backend = GpgBackend(secrets_dir=tmp_path, runner=runner)
    assert backend.lookup("image") == "sk-gpg-value"


def test_gpg_entry_path_follows_the_data_dir_convention(tmp_path) -> None:
    backend = GpgBackend(secrets_dir=tmp_path)
    assert backend.entry_path("image") == tmp_path / "provider-image.asc"


# ---- keystore backend lazy import guard (no real keyring installed) ----


def test_keystore_backend_is_unavailable_without_keyring(monkeypatch) -> None:
    import sys

    monkeypatch.setitem(sys.modules, "keyring", None)
    backend = KeystoreBackend()
    with pytest.raises(KeystoreUnavailable):
        backend.lookup("image")
    result = resolve_secret_binding(
        "image",
        ("env", "IMAGE_API_KEY"),
        keystore=backend,
        gpg=FakeSource("gpg"),
        environ={"IMAGE_API_KEY": CANARY_ENV_VALUE},
    )
    assert isinstance(result, ResolvedSecret)
    assert result.attempts[0].outcome == "unavailable"


def test_keystore_backend_uses_the_entry_naming_convention(monkeypatch) -> None:
    import sys
    import types

    seen = {}

    def fake_get_password(service, account):
        seen["service"] = service
        seen["account"] = account
        return "sk-ring"

    monkeypatch.setitem(
        sys.modules, "keyring", types.SimpleNamespace(get_password=fake_get_password)
    )
    backend = KeystoreBackend()
    assert backend.lookup("image") == "sk-ring"
    assert seen == {"service": "zarathushtra", "account": "provider:image"}


def test_keystore_backend_empty_password_counts_as_miss(monkeypatch) -> None:
    import sys
    import types

    monkeypatch.setitem(
        sys.modules,
        "keyring",
        types.SimpleNamespace(get_password=lambda service, account: ""),
    )
    result = resolve_secret_binding(
        "image",
        ("key", CANARY_KEY),
        keystore=KeystoreBackend(),
        gpg=FakeSource("gpg"),
    )
    assert isinstance(result, ResolvedSecret)
    assert result.attempts[0].outcome == "miss"
    assert result.source == "config_plaintext"


# ---- env source edges ----


def test_env_var_source_defaults_to_os_environ(monkeypatch) -> None:
    monkeypatch.setenv("ZARA_PROVIDER_SECRETS_TEST", "sk-from-os-env")
    source = EnvVarSource("ZARA_PROVIDER_SECRETS_TEST")
    assert source.lookup("image") == "sk-from-os-env"


def test_env_var_source_missing_var_is_a_miss() -> None:
    source = EnvVarSource("ZARA_NO_SUCH_VAR", environ={})
    assert source.lookup("image") is None


# ---- PrologEngine consumption + end-to-end resolution ----


def test_get_provider_secret_decodes_key_binding(registry: PrologEngine) -> None:
    registry.query_all(
        "assertz(kb_config:provider_secret(family(image), key('sk-fact-image')))"
    )
    assert registry.get_provider_secret("image") == ("key", "sk-fact-image")


def test_get_provider_secret_decodes_env_binding(registry: PrologEngine) -> None:
    registry.query_all(
        "assertz(kb_config:provider_secret(family(image), env('IMAGE_API_KEY')))"
    )
    assert registry.get_provider_secret("image") == ("env", "IMAGE_API_KEY")


def test_key_fact_beats_env_fact_through_engine(registry: PrologEngine) -> None:
    registry.query_all(
        "assertz(kb_config:provider_secret(family(image), env('IMAGE_API_KEY'))), "
        "assertz(kb_config:provider_secret(family(image), key('sk-fact-image')))"
    )
    assert registry.get_provider_secret("image") == ("key", "sk-fact-image")


def test_get_provider_secret_missing_family_returns_none(
    registry: PrologEngine,
) -> None:
    assert registry.get_provider_secret("nosuchfamily") is None


def test_resolve_provider_secret_plaintext_interim_end_to_end(
    registry: PrologEngine,
) -> None:
    registry.query_all(
        "assertz(kb_config:provider_secret(family(image), key('sk-fact-image')))"
    )
    result = resolve_provider_secret(
        "image",
        registry,
        keystore=FakeSource("keystore"),
        gpg=FakeSource("gpg"),
    )
    assert isinstance(result, ResolvedSecret)
    assert result.source == "config_plaintext"
    assert result.interim is True
    assert result.secret == "sk-fact-image"


def test_resolve_provider_secret_env_binding_reads_named_var(
    registry: PrologEngine,
) -> None:
    registry.query_all(
        "assertz(kb_config:provider_secret(family(image), env('ZARA_TEST_IMAGE_KEY')))"
    )
    result = resolve_provider_secret(
        "image",
        registry,
        keystore=FakeSource("keystore"),
        gpg=FakeSource("gpg"),
        environ={"ZARA_TEST_IMAGE_KEY": CANARY_ENV_VALUE},
    )
    assert isinstance(result, ResolvedSecret)
    assert result.source == "env"
    assert result.secret == CANARY_ENV_VALUE


def test_resolve_provider_secret_keystore_beats_plaintext_fact(
    registry: PrologEngine,
) -> None:
    registry.query_all(
        "assertz(kb_config:provider_secret(family(image), key('sk-fact-image')))"
    )
    result = resolve_provider_secret(
        "image",
        registry,
        keystore=FakeSource("keystore", result="sk-store"),
        gpg=FakeSource("gpg"),
    )
    assert isinstance(result, ResolvedSecret)
    assert result.source == "keystore"
    assert result.secret == "sk-store"


def test_resolve_provider_secret_diagnostic_names_family_and_sources(
    registry: PrologEngine,
) -> None:
    result = resolve_provider_secret(
        "nosuchfamily",
        registry,
        keystore=FakeSource("keystore"),
        gpg=FakeSource("gpg"),
    )
    assert isinstance(result, MissingSecret)
    assert result.family == "nosuchfamily"
    rendered = repr(result)
    assert "nosuchfamily" in rendered
    assert "keystore" in rendered
    assert "gpg" in rendered


def test_missing_diagnostic_carries_shape_never_value(
    registry: PrologEngine,
) -> None:
    registry.query_all(
        "assertz(kb_config:provider_secret(family(image), env('ZARA_TEST_IMAGE_KEY')))"
    )
    result = resolve_provider_secret(
        "image",
        registry,
        keystore=FakeSource("keystore"),
        gpg=FakeSource("gpg"),
        environ={},
    )
    assert isinstance(result, MissingSecret)
    assert result.binding == "env"
    rendered = repr(result)
    # The diagnostic names the family and the sources tried; it carries
    # the binding shape but never the env var name nor any value.
    assert "ZARA_TEST_IMAGE_KEY" not in rendered
    assert CANARY_ENV_VALUE not in rendered


def test_resolve_provider_secret_default_chain_still_resolves_interim(
    registry: PrologEngine,
) -> None:
    # Default backends: keyring is absent on the pinned env (unavailable),
    # the GPG entry file does not exist (miss), so the plaintext fact
    # satisfies the family. This exercises the real default construction
    # path without touching a real keystore or running gpg.
    registry.query_all(
        "assertz(kb_config:provider_secret(family(image), key('sk-fact-image')))"
    )
    result = resolve_provider_secret("image", registry)
    assert isinstance(result, ResolvedSecret)
    assert result.source == "config_plaintext"
    assert result.interim is True
    outcomes = {attempt.source: attempt.outcome for attempt in result.attempts}
    assert outcomes["keystore"] == "unavailable"
    assert outcomes["gpg"] == "miss"
