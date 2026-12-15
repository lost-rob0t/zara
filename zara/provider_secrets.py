"""Generic provider secret resolution (issue #621 slice 2).

One seam every provider family reads secrets through. The Prolog fact
surface (``kb/config.pl``, ``provider_secret/2``) binds a family to
either a key literal or an environment variable name; the winning
binding (key fact wins over env fact, enforced in
``modules/provider_registry.pl``) is resolved through the target source
chain::

    OS keystore -> GPG-encrypted entry -> env var -> config plaintext (interim)

The keystore backend is host-detected through the ``keyring`` facade
(Secret Service on Linux, Keychain on macOS, Windows Credential Locker).
It is a lazy import: when the dependency is absent the backend reports
itself unavailable and resolution falls through. Adding
``python3Packages.keyring`` to the flake ``pythonLibs`` set activates it
with no code change. Keystore entries use service ``zarathushtra`` and
account ``provider:<family>``.

GPG entries live at ``<XDG_DATA_HOME>/zarathushtra/secrets/provider-<family>.asc``
(fallback ``~/.local/share/...``) and decrypt through the ``gpg`` CLI.

The plaintext source reads the literal from the config fact and is
interim only: the boot censor-rewrite (slice 2b) moves those literals
into the keystore and replaces them with censored placeholders.

Secret material never enters diagnostics, logs, or reprs. Resolution
results carry the secret in a repr-masked field for adapters, and
failures name the family plus the sources tried — never values, never
environment variable contents, never gpg stderr.
"""

import logging
import os
import subprocess
from dataclasses import dataclass, field
from pathlib import Path
from typing import (
    TYPE_CHECKING,
    Callable,
    List,
    Mapping,
    Optional,
    Tuple,
    Union,
)

if TYPE_CHECKING:
    from zara.prolog_engine import PrologEngine

logger = logging.getLogger(__name__)

SECRET_SERVICE_NAME = "zarathushtra"
CONFIG_PLAINTEXT_SOURCE = "config_plaintext"

GpgRunner = Callable[[List[str]], Tuple[int, bytes, bytes]]


class KeystoreUnavailable(Exception):
    """The OS keystore cannot be consulted on this host."""


class GpgDecryptionError(Exception):
    """A GPG-encrypted entry exists but could not be decrypted."""


@dataclass(frozen=True)
class SourceAttempt:
    """One source consultation in the resolution chain.

    ``detail`` carries only exception class names or static strings —
    never secret material.
    """

    source: str
    outcome: str
    detail: Optional[str] = None


@dataclass(frozen=True)
class ResolvedSecret:
    """A satisfied family binding; ``secret`` is masked in reprs."""

    family: str
    secret: str = field(repr=False)
    source: str
    interim: bool
    attempts: Tuple[SourceAttempt, ...]


@dataclass(frozen=True)
class MissingSecret:
    """Structured missing-key diagnostic for one family."""

    family: str
    binding: Optional[str]
    attempts: Tuple[SourceAttempt, ...]


SecretResolution = Union[ResolvedSecret, MissingSecret]


class SecretSource:
    """A consulted source in the chain: lookup returns None on a miss."""

    name: str = "source"

    def lookup(self, family: str) -> Optional[str]:
        raise NotImplementedError


class KeystoreBackend(SecretSource):
    """Host-detected OS keystore via the keyring facade (lazy import)."""

    name = "keystore"

    def __init__(self, service: str = SECRET_SERVICE_NAME) -> None:
        self.service = service

    def entry_account(self, family: str) -> str:
        return f"provider:{family}"

    def lookup(self, family: str) -> Optional[str]:
        keyring = self._import_keyring()
        password = keyring.get_password(self.service, self.entry_account(family))
        return password or None

    def _import_keyring(self):
        try:
            import keyring
        except ImportError as exc:
            raise KeystoreUnavailable("keyring python package not installed") from exc
        return keyring


class GpgBackend(SecretSource):
    """GPG-encrypted per-family entry decrypted with the gpg CLI."""

    name = "gpg"

    def __init__(
        self,
        secrets_dir: Optional[os.PathLike] = None,
        gpg_bin: str = "gpg",
        runner: Optional[GpgRunner] = None,
    ) -> None:
        self.secrets_dir = (
            Path(secrets_dir) if secrets_dir is not None else default_secrets_dir()
        )
        self.gpg_bin = gpg_bin
        self._runner: GpgRunner = runner if runner is not None else _run_gpg

    def entry_path(self, family: str) -> Path:
        return self.secrets_dir / f"provider-{family}.asc"

    def lookup(self, family: str) -> Optional[str]:
        entry = self.entry_path(family)
        if not entry.is_file():
            return None
        argv = [self.gpg_bin, "--batch", "--quiet", "--decrypt", str(entry)]
        returncode, stdout, _stderr = self._runner(argv)
        if returncode != 0:
            raise GpgDecryptionError(f"gpg decrypt failed with exit {returncode}")
        try:
            secret = stdout.decode("utf-8")
        except UnicodeDecodeError as exc:
            raise GpgDecryptionError("gpg entry is not valid utf-8") from exc
        return secret.rstrip("\n") or None


class EnvVarSource(SecretSource):
    """The environment variable named by an env binding."""

    name = "env"

    def __init__(
        self,
        var_name: str,
        environ: Optional[Mapping[str, str]] = None,
    ) -> None:
        self.var_name = var_name
        self._environ: Mapping[str, str] = (
            os.environ if environ is None else environ
        )

    def lookup(self, family: str) -> Optional[str]:
        value = self._environ.get(self.var_name)
        return value or None


class PlaintextSource(SecretSource):
    """The literal in a key binding. Interim until the censor-rewrite."""

    name = CONFIG_PLAINTEXT_SOURCE

    def __init__(self, literal: str) -> None:
        self.literal = literal

    def lookup(self, family: str) -> Optional[str]:
        return self.literal or None


def default_secrets_dir() -> Path:
    data_home = os.environ.get("XDG_DATA_HOME") or str(
        Path.home() / ".local" / "share"
    )
    return Path(data_home) / "zarathushtra" / "secrets"


def _run_gpg(argv: List[str]) -> Tuple[int, bytes, bytes]:
    completed = subprocess.run(argv, capture_output=True, check=False, timeout=15)
    return completed.returncode, completed.stdout, completed.stderr


def resolve_secret_binding(
    family: str,
    binding: Optional[Tuple[str, str]],
    *,
    environ: Optional[Mapping[str, str]] = None,
    keystore: Optional[SecretSource] = None,
    gpg: Optional[SecretSource] = None,
    env_source: Optional[SecretSource] = None,
    plaintext_source: Optional[SecretSource] = None,
) -> SecretResolution:
    """Resolve one family binding through the target source chain.

    ``binding`` is ``("key", literal)`` or ``("env", var_name)`` as
    produced by ``PrologEngine.get_provider_secret``, or None when the
    family has no fact. Keystore and GPG are family-scoped stores and
    are consulted for every family so UI-written entries (slice 3-4)
    resolve without a config fact. Every chain slot is injectable so
    tests can drive the full order with fakes. An empty value from any
    source counts as a miss; backend errors are recorded and resolution
    falls through.
    """
    sources: List[SecretSource] = [
        keystore if keystore is not None else KeystoreBackend(),
        gpg if gpg is not None else GpgBackend(),
    ]
    if binding is not None:
        shape, value = binding
        if shape == "env":
            sources.append(
                env_source if env_source is not None else EnvVarSource(value, environ)
            )
        elif shape == "key":
            sources.append(
                plaintext_source
                if plaintext_source is not None
                else PlaintextSource(value)
            )
        else:
            raise ValueError(f"unknown provider secret binding shape: {shape}")

    attempts: List[SourceAttempt] = []
    for source in sources:
        try:
            secret = source.lookup(family)
        except KeystoreUnavailable as exc:
            attempts.append(SourceAttempt(source.name, "unavailable", str(exc)))
            continue
        except Exception as exc:
            attempts.append(SourceAttempt(source.name, "error", type(exc).__name__))
            continue
        if not secret:
            attempts.append(SourceAttempt(source.name, "miss"))
            continue
        attempts.append(SourceAttempt(source.name, "hit"))
        result = ResolvedSecret(
            family=family,
            secret=secret,
            source=source.name,
            interim=source.name == CONFIG_PLAINTEXT_SOURCE,
            attempts=tuple(attempts),
        )
        logger.info(
            "[ProviderSecrets] resolved family=%s source=%s", family, source.name
        )
        return result

    missing = MissingSecret(
        family=family,
        binding=binding[0] if binding is not None else None,
        attempts=tuple(attempts),
    )
    outcomes = " ".join(
        f"{attempt.source}={attempt.outcome}" for attempt in missing.attempts
    )
    logger.warning(
        "[ProviderSecrets] missing secret family=%s binding=%s sources=%s",
        family,
        missing.binding,
        outcomes,
    )
    return missing


def resolve_provider_secret(
    family: str,
    engine: "PrologEngine",
    **overrides,
) -> SecretResolution:
    """Resolve a family's secret through PrologEngine and the store chain."""
    binding = engine.get_provider_secret(family)
    return resolve_secret_binding(family, binding, **overrides)
