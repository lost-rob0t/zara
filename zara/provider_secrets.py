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
interim only: the boot censor-rewrite (slice 2b, ``zara/config_censor``)
moves those literals into the keystore and replaces them in the file
with ``censored('<entry-ref>')`` placeholder bindings. A censored
binding consults the family-scoped stores only — the reference itself is
configuration, never secret material.

Secret material never enters diagnostics, logs, or reprs. Resolution
results carry the secret in a repr-masked field for adapters, and
failures name the family plus the sources tried — never values, never
environment variable contents, never gpg stderr.
"""

import logging
import os
import re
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
CENSORED_BINDING = "censored"

GpgRunner = Callable[[List[str]], Tuple[int, bytes, bytes]]
GpgEncryptRunner = Callable[[List[str], bytes], Tuple[int, bytes, bytes]]

# Same charset rule as the Prolog loader's provider_family/1: lowercase
# first letter, then alnum/underscore, 1-32 chars. Enforced where entry
# names are built so a hostile family can never shape a keystore account
# or a filesystem path (defense-in-depth; the loader validates first).
_FAMILY_PATTERN = re.compile(r"^[a-z][a-z0-9_]{0,31}$")


class KeystoreUnavailable(Exception):
    """The OS keystore cannot be consulted on this host."""


class GpgDecryptionError(Exception):
    """A GPG-encrypted entry exists but could not be decrypted."""


class GpgEncryptionError(Exception):
    """A secret could not be encrypted into a GPG entry."""


def validated_family(family: str) -> str:
    """Reject families outside the loader's charset at the Python seam.

    The message is static: exception texts flow into diagnostics and a
    hostile family string must never be echoed back out.
    """
    if not isinstance(family, str) or not _FAMILY_PATTERN.match(family):
        raise ValueError("invalid provider secret family")
    return family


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
        return f"provider:{validated_family(family)}"

    def entry_ref(self, family: str) -> str:
        return f"keystore:{self.entry_account(family)}"

    def lookup(self, family: str) -> Optional[str]:
        keyring = self._import_keyring()
        password = keyring.get_password(self.service, self.entry_account(family))
        return password or None

    def store(self, family: str, secret: str) -> None:
        keyring = self._import_keyring()
        keyring.set_password(self.service, self.entry_account(family), secret)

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
        encrypt_runner: Optional[GpgEncryptRunner] = None,
    ) -> None:
        self.secrets_dir = (
            Path(secrets_dir) if secrets_dir is not None else default_secrets_dir()
        )
        self.gpg_bin = gpg_bin
        self._runner: GpgRunner = runner if runner is not None else _run_gpg
        self._encrypt_runner: GpgEncryptRunner = (
            encrypt_runner if encrypt_runner is not None else _run_gpg_encrypt
        )

    def entry_path(self, family: str) -> Path:
        return self.secrets_dir / f"provider-{validated_family(family)}.asc"

    def entry_ref(self, family: str) -> str:
        return f"gpg:provider-{validated_family(family)}"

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

    def store(self, family: str, secret: str) -> None:
        entry = self.entry_path(family)
        # The directory holds encrypted entries: 0700 regardless of
        # umask. The mkdir mode argument is masked by umask and does not
        # apply to parents=True intermediates, so chmod the leaf
        # explicitly after creation (R10 finding F2).
        self.secrets_dir.mkdir(parents=True, exist_ok=True, mode=0o700)
        os.chmod(self.secrets_dir, 0o700)
        argv = [
            self.gpg_bin,
            "--batch",
            "--quiet",
            "--yes",
            "--default-recipient-self",
            "--output",
            str(entry),
            "--encrypt",
        ]
        returncode, _stdout, _stderr = self._encrypt_runner(argv, secret.encode("utf-8"))
        if returncode != 0:
            raise GpgEncryptionError(f"gpg encrypt failed with exit {returncode}")
        os.chmod(entry, 0o600)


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


def _run_gpg_encrypt(
    argv: List[str], input_bytes: bytes
) -> Tuple[int, bytes, bytes]:
    completed = subprocess.run(
        argv, input=input_bytes, capture_output=True, check=False, timeout=15
    )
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

    ``binding`` is ``("key", literal)``, ``("env", var_name)`` or
    ``("censored", entry_ref)`` as produced by
    ``PrologEngine.get_provider_secret`` (``censored`` is the boot
    censor-rewrite's placeholder shape: the value is a store entry
    reference, never secret material), or None when the family has no
    fact. Keystore and GPG are family-scoped stores and are consulted
    for every family so UI-written entries (slice 3-4) resolve without a
    config fact. Every chain slot is injectable so tests can drive the
    full order with fakes. An empty value from any source counts as a
    miss; backend errors are recorded and resolution falls through. A
    censored binding consults only the family-scoped stores — no env
    slot (the placeholder keeps the key precedence of the fact it
    replaced) and no plaintext slot (a reference must never be usable
    as secret material).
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
        elif shape != CENSORED_BINDING:
            # Static message: caller-supplied shapes must not be
            # interpolated into exception text.
            raise ValueError("unknown provider secret binding shape")

    attempts: List[SourceAttempt] = []
    for source in sources:
        try:
            secret = source.lookup(family)
        except KeystoreUnavailable as exc:
            # Class name only, symmetric with the generic error path: a
            # future raiser embedding backend context must not flow
            # into diagnostics (R7 finding, absorbed into slice 2b).
            attempts.append(
                SourceAttempt(source.name, "unavailable", type(exc).__name__)
            )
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
