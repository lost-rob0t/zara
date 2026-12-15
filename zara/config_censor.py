"""Boot censor-rewrite of plaintext provider secrets (issue #621 slice 2b).

On boot the user config files may still carry interim plaintext
``provider_secret(family(F), key('...'))`` literals. This module moves
the winning literal per family into the secret store (OS keystore via
the keyring facade, GPG-encrypted entry as the documented fallback) and
rewrites the config file atomically with censored placeholders::

    provider_secret(family(image), censored('keystore:provider:image')).

The rewritten file stays valid Prolog and keeps working: resolution
consults the family-scoped stores first, so the placeholder resolves to
the stored secret. Only the affected fact lines change; comments,
formatting, and line endings are preserved byte-for-byte.

Guarantees:

- Idempotent: a file with no plaintext key facts produces no store
  calls and no writes (second boot is a no-op).
- Atomic: temp file in the same directory, fsync, ``os.replace``,
  original mode preserved. A read-only config directory is survived:
  loud warning, in-memory interim resolution keeps working, the rewrite
  retries next boot, no partial file.
- No data loss: when neither store accepts the value, the fact is left
  plaintext and resolution continues through the interim path.
- Hygiene: secret values never enter logs, reports, or exception
  messages. Malformed facts are skipped with a redacted warning (path
  and line number only) and the runtime continues with the other facts.

Known limitation: facts spanning multiple lines, facts using escape
sequences inside the literal, or otherwise unmatchable fact shapes are
not mechanically rewritten (loud redacted log; the plaintext interim
path keeps working). The canonical operator config writes one fact per
line.
"""

import logging
import os
import re
import stat
import tempfile
from dataclasses import dataclass
from pathlib import Path
from typing import (
    Callable,
    Dict,
    List,
    Optional,
    Sequence,
    Tuple,
)

from zara.provider_secrets import GpgBackend, KeystoreBackend, SecretSource

logger = logging.getLogger(__name__)

DEFAULT_TARGETS = ("config.pl", "config.local.pl")

_QUOTED = r"\"(?:[^\"\\]|\\.)*\"|'(?:[^'\\]|\\.)*'"
_FAMILY = r"[a-z][a-z0-9_]{0,31}"
_FACT_HEAD = (
    r"^(?P<head>\s*(?:kb_config\s*:\s*)?provider_secret\(\s*family\(\s*"
    rf"(?P<family>{_FAMILY})\s*\)\s*,\s*)"
    r"(?P<binding>key|censored|env)\(\s*"
    rf"(?P<value>{_QUOTED})\s*\)\s*\)"
    r"(?P<tail>\s*\.\s*(?:%.*)?$)"
)
_PLAINTEXT_KEY_FACT = re.compile(_FACT_HEAD.replace("key|censored|env", "key"))
_CENSORED_FACT = re.compile(_FACT_HEAD.replace("key|censored|env", "censored"))
_ENV_FACT = re.compile(_FACT_HEAD.replace("key|censored|env", "env"))


@dataclass(frozen=True)
class SkippedFact:
    """A provider_secret fact the rewrite could not touch. Location
    only — never the line content."""

    file: str
    line: int
    reason: str


@dataclass(frozen=True)
class CensorReport:
    """Outcome of one boot censor-rewrite pass. Carries families, entry
    references, and locations — never secret values."""

    moved: Tuple[Tuple[str, str], ...] = ()
    reused: Tuple[Tuple[str, str], ...] = ()
    rewritten_files: Tuple[str, ...] = ()
    store_failed: Tuple[str, ...] = ()
    skipped: Tuple[SkippedFact, ...] = ()


def default_user_config_dir() -> Path:
    """Same convention as config_loader.pl's user_config_dir/1."""
    xdg = os.environ.get("XDG_CONFIG_HOME")
    base = Path(xdg) if xdg else Path.home() / ".config"
    return base / "zarathushtra"


def censor_user_provider_secrets(
    config_dir: Optional[os.PathLike] = None,
    *,
    targets: Optional[Sequence[str]] = None,
    keystore: Optional[SecretSource] = None,
    gpg: Optional[SecretSource] = None,
    engine=None,
    reload_hook: Optional[Callable[[], object]] = None,
) -> CensorReport:
    """Move plaintext provider secrets into the store and censor the files.

    ``engine`` (the booting ``PrologEngine``) gates the pass: without a
    plaintext ``key`` fact in memory there is nothing to migrate and the
    scan is skipped entirely. ``reload_hook`` refreshes the in-memory
    config after a successful rewrite so this boot's resolution matches
    the rewritten file. Store backends are injectable; tests never touch
    a real keystore or gpg.
    """
    if engine is not None and not _has_plaintext_key_facts(engine):
        return CensorReport()

    directory = (
        Path(config_dir) if config_dir is not None else default_user_config_dir()
    )
    names = tuple(targets) if targets is not None else DEFAULT_TARGETS
    keystore = keystore if keystore is not None else KeystoreBackend()
    gpg = gpg if gpg is not None else GpgBackend()

    facts: List[_Fact] = []
    skipped: List[SkippedFact] = []
    files: Dict[Path, List[str]] = {}
    for name in names:
        path = directory / name
        if not path.is_file():
            continue
        lines = path.read_text(encoding="utf-8").splitlines(keepends=True)
        files[path] = lines
        for index, line in enumerate(lines, start=1):
            body, _ending = _split_line_ending(line)
            if body.lstrip().startswith("%"):
                continue
            match = _PLAINTEXT_KEY_FACT.match(body)
            if match:
                facts.append(
                    _Fact(
                        path=path,
                        line=index,
                        family=match.group("family"),
                        head=match.group("head"),
                        value=match.group("value"),
                        tail=match.group("tail"),
                    )
                )
                continue
            if _CENSORED_FACT.match(body) or _ENV_FACT.match(body):
                continue
            if "provider_secret(" in body:
                skipped.append(
                    SkippedFact(
                        str(path), index, "unrewritable provider_secret fact shape"
                    )
                )

    for skip in skipped:
        logger.warning(
            "[ConfigCensor] skipping %s line %d: %s; the fact stays as "
            "written and keeps resolving through the interim path",
            skip.file,
            skip.line,
            skip.reason,
        )

    if not facts:
        return CensorReport(skipped=tuple(skipped))

    order: List[str] = []
    winner: Dict[str, _Fact] = {}
    for fact in facts:
        if fact.family not in winner:
            order.append(fact.family)
        winner[fact.family] = fact

    refs: Dict[str, str] = {}
    moved: List[Tuple[str, str]] = []
    reused: List[Tuple[str, str]] = []
    store_failed: List[str] = []
    for family in order:
        fact = winner[family]
        literal = _fact_literal(fact.value)
        if literal is None:
            skipped.append(
                SkippedFact(
                    str(fact.path),
                    fact.line,
                    "provider_secret literal with escape sequences",
                )
            )
            continue
        ref, outcome = _place_in_store(family, literal, keystore, gpg)
        if ref is None:
            store_failed.append(family)
            continue
        if outcome == "moved":
            moved.append((family, ref))
        else:
            reused.append((family, ref))
        refs[family] = ref

    rewritten_files: List[str] = []
    by_file: Dict[Path, List[_Fact]] = {}
    for fact in facts:
        if fact.family in refs:
            by_file.setdefault(fact.path, []).append(fact)
    for path, edits in by_file.items():
        lines = files[path]
        for fact in edits:
            _, ending = _split_line_ending(lines[fact.line - 1])
            lines[fact.line - 1] = (
                f"{fact.head}censored('{refs[fact.family]}')){fact.tail}" + ending
            )
        try:
            _atomic_write(path, "".join(lines))
        except OSError as error:
            logger.warning(
                "[ConfigCensor] config file %s could not be rewritten (%s); the "
                "secret stays available in memory only and the rewrite retries "
                "next boot",
                path,
                type(error).__name__,
            )
            continue
        rewritten_files.append(str(path))
        logger.info(
            "[ConfigCensor] censored %d provider secret(s) in %s", len(edits), path
        )

    if rewritten_files and reload_hook is not None:
        try:
            reload_hook()
        except Exception as error:
            logger.warning(
                "[ConfigCensor] post-rewrite config reload failed: %s",
                type(error).__name__,
            )

    if store_failed:
        logger.warning(
            "[ConfigCensor] plaintext kept for family(ies) %s; resolution "
            "continues through the interim path and the move retries next boot",
            ", ".join(store_failed),
        )

    return CensorReport(
        moved=tuple(moved),
        reused=tuple(reused),
        rewritten_files=tuple(rewritten_files),
        store_failed=tuple(store_failed),
        skipped=tuple(skipped),
    )


@dataclass(frozen=True)
class _Fact:
    path: Path
    line: int
    family: str
    head: str
    value: str
    tail: str


def _split_line_ending(line: str) -> Tuple[str, str]:
    body = line.rstrip("\r\n")
    return body, line[len(body):]


def _fact_literal(value: str) -> Optional[str]:
    """Extract the secret literal from a quoted Prolog text.

    Escape sequences are not interpreted: a mangled store value would be
    worse than leaving the interim plaintext in place, so a literal with
    backslashes is reported unrewritable instead.
    """
    inner = value[1:-1]
    if "\\" in inner:
        return None
    return inner


def _has_plaintext_key_facts(engine) -> bool:
    try:
        return (
            engine.query_once("kb_config:provider_secret(family(_), key(_))")
            is not None
        )
    except Exception:
        # When in doubt, attempt the pass: censoring is fail-safe.
        return True


def _place_in_store(
    family: str, literal: str, keystore: SecretSource, gpg: SecretSource
) -> Tuple[Optional[str], str]:
    """Consult the family-scoped stores, then store the winner.

    An existing entry is reused without overwrite (a slice 3-4 UI-written
    key must survive a late censor-rewrite). Returns (entry_ref, outcome)
    with outcome in {moved, reused, failed}.
    """
    notes: List[str] = []
    for backend in (keystore, gpg):
        try:
            existing = backend.lookup(family)
        except Exception as error:
            notes.append(f"{backend.name}:{type(error).__name__}")
            continue
        if existing:
            ref = backend.entry_ref(family)
            # The stored entry wins, which silently discards the
            # operator's fresh plaintext value — a data-loss shape the
            # operator must see (R10 finding F3). Name the family and
            # the entry reference, never the values. Provenance
            # surfacing in the key UI stays slice 3-4 work.
            logger.warning(
                "[ConfigCensor] family=%s already has a %s entry (%s); the "
                "plaintext fact's value is discarded in favor of the stored "
                "entry — if this key was changed recently, update the stored "
                "entry (key UI) or the config fact will keep losing it",
                family,
                backend.name,
                ref,
            )
            return ref, "reused"
    for backend in (keystore, gpg):
        try:
            backend.store(family, literal)
        except Exception as error:
            notes.append(f"{backend.name}:{type(error).__name__}")
            continue
        ref = backend.entry_ref(family)
        logger.info("[ConfigCensor] moved family=%s -> %s", family, ref)
        return ref, "moved"
    logger.warning(
        "[ConfigCensor] family=%s could not be stored (%s); keeping the "
        "plaintext interim path and retrying next boot",
        family,
        " ".join(notes) or "no backends",
    )
    return None, "failed"


def _atomic_write(path: Path, text: str) -> None:
    """Temp file in the target directory + fsync + rename, preserving
    the original mode. Never leaves a partial file behind."""
    mode = stat.S_IMODE(path.stat().st_mode)
    fd, tmp_name = tempfile.mkstemp(
        dir=str(path.parent), prefix=path.name + ".", suffix=".censor-tmp"
    )
    tmp_path = Path(tmp_name)
    try:
        with os.fdopen(fd, "w", encoding="utf-8", newline="") as handle:
            handle.write(text)
            handle.flush()
            os.fsync(handle.fileno())
        os.chmod(tmp_name, mode)
        os.replace(tmp_name, path)
    except BaseException:
        try:
            tmp_path.unlink()
        except OSError:
            pass
        raise
