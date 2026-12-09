"""Prolog-native runtime skill registry (ZARA-SKILL/1).

Discovers skill definitions from project-local and global roots, consults
them into the shared SWI-Prolog runtime, and projects the flat contract rows
into typed descriptors. Skill logic never lives in Python: this module is the
thin marshalling layer between the skill tool protocol and
``skill_registry:skill_invoke_row/6``. The same skill files register through
multifile facts (the ``rlm_tool_loader:tool_pack/2`` idiom), so they consult
unchanged into the prolog-rlm sidecar when the ZARA-RUNTIME/1 runner binding
moves there in a later migration step.

Authoring formats (one skill per name, highest-precedence root wins):

- native: ``<root>/<name>.pl`` or ``<root>/<name>/skill.pl`` — full Prolog,
  declaring ``:- module(zara_skill_<name>, [])`` and the multifile facts.
- markdown: ``<root>/<name>/SKILL.md`` with `````prolog`` fences or a sibling
  ``skill.pl`` (loaded in :mod:`zara.agent.tools.skill_tools` wiring).
- org mode (the default zara format): ``<root>/<name>.org`` whose
  ``#+begin_src prolog`` blocks are tangled to ``skill.pl`` and consulted.

Root order is precedence: project ``<repo>/.zara/skills``, then the XDG
global ``~/.config/zarathushtra/skills``, then configured extras.
"""

from __future__ import annotations

import json
import logging
import os
import re
import tempfile
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Dict, Mapping, Optional, Sequence

logger = logging.getLogger(__name__)

_SKILL_NAME_RE = re.compile(r"^[a-z][a-z0-9_]*$")
_ARG_KEY_RE = re.compile(r"^[A-Za-z_][A-Za-z0-9_]*$")
_MODULE_DIRECTIVE_RE = re.compile(r"^\s*:-\s*module\b[^\n]*\n?", re.MULTILINE)
_MD_FENCE_RE = re.compile(
    r"^[ \t]*```prolog[^\n]*\n(.*?)^[ \t]*```", re.MULTILINE | re.DOTALL
)
_ORG_BLOCK_RE = re.compile(
    r"^[ \t]*#\+begin_src[ \t]+prolog([^\n]*)\n(.*?)^[ \t]*#\+end_src",
    re.MULTILINE | re.DOTALL | re.IGNORECASE,
)
_ORG_TITLE_RE = re.compile(r"^[ \t]*#\+TITLE:[ \t]*(.+?)[ \t]*$", re.MULTILINE | re.IGNORECASE)
_ORG_DESC_RE = re.compile(
    r"^[ \t]*#\+DESCRIPTION:[ \t]*(.+?)[ \t]*$", re.MULTILINE | re.IGNORECASE
)
_FRONTMATTER_RE = re.compile(r"\A---[ \t]*\n(.*?)\n---[ \t]*(?:\n|\Z)", re.DOTALL)
_FRONTMATTER_KEY_RE = re.compile(r"^([A-Za-z_-]+):[ \t]*(.*?)$", re.MULTILINE)
_CATALOG_ROW_LIMIT = 256


def _compiled_dir() -> Path:
    """Process-wide compiled-skill directory.

    One deterministic compiled path per skill name keeps SWI reconsult
    semantics exact: the same skill name always consults the same file, so
    edits and precedence changes replace clauses instead of tripping the
    module-redefinition guard.
    """

    base = Path(tempfile.gettempdir()) / f"zara-skills-{os.getuid()}"
    base.mkdir(parents=True, exist_ok=True)
    return base


class SkillConfigError(RuntimeError):
    """A skill definition on disk is invalid or cannot be loaded."""


class SkillInvokeError(RuntimeError):
    """A skill invocation failed inside the Prolog contract."""

    def __init__(self, code: str, message: str) -> None:
        super().__init__(f"{code}: {message}")
        self.code = code
        self.message = message


@dataclass(frozen=True)
class SkillArg:
    name: str
    type: str
    required: bool
    description: str


@dataclass(frozen=True)
class SkillDescriptor:
    name: str
    description: str
    side_effect: str
    args: tuple[SkillArg, ...]
    source: Path
    scope: str


@dataclass(frozen=True)
class _SkillSource:
    name: str
    format: str  # native | markdown | org
    path: Path
    scope: str
    meta: Dict[str, str]


def resolve_skill_roots(
    repo_root: Path,
    extra_roots: Sequence[str] = (),
) -> list[Path]:
    """Resolve existing skill roots: project, user XDG, then extras.

    Missing or symlinked candidates are dropped instead of failing startup.
    """

    candidates = [Path(repo_root) / ".zara" / "skills"]
    xdg_config = os.getenv("XDG_CONFIG_HOME")
    config_home = Path(xdg_config).expanduser() if xdg_config else Path.home() / ".config"
    candidates.append(config_home / "zarathushtra" / "skills")
    candidates.extend(Path(os.path.expanduser(str(root))) for root in extra_roots)

    roots: list[Path] = []
    seen = set()
    for candidate in candidates:
        if candidate.is_symlink():
            continue
        try:
            resolved = candidate.resolve(strict=True)
        except OSError:
            continue
        if not resolved.is_dir() or resolved in seen:
            continue
        seen.add(resolved)
        roots.append(resolved)
    return roots


class PrologSkillRegistry:
    """Consults ZARA-SKILL/1 files and projects the contract into Python."""

    def __init__(
        self,
        engine: Any,
        roots: Sequence[Path | str],
        *,
        repo_root: Optional[Path] = None,
        config_home: Optional[Path] = None,
    ) -> None:
        if engine is None:
            raise ValueError("PrologSkillRegistry requires a prolog engine")
        self._engine = engine
        self.roots = tuple(Path(root) for root in roots)
        self._repo_root = repo_root
        self._config_home = config_home
        self._sources: Dict[str, _SkillSource] = {}
        self._descriptors: Dict[str, SkillDescriptor] = {}

    def discover(self) -> list[SkillDescriptor]:
        """Clear dynamic skill state, consult every winning skill, re-project.

        Raises :class:`SkillConfigError` naming the offending file when a
        skill cannot load or its descriptor fails contract validation.
        """

        self._engine.query_once("skill_registry:clear_skills")
        candidates: Dict[str, _SkillSource] = {}
        shadowed: list[_SkillSource] = []
        for index, root in enumerate(self.roots):
            scope = self._scope_for(index, root)
            for source in _skill_sources(root, scope):
                existing = candidates.get(source.name)
                if existing is not None:
                    if existing.path != source.path:
                        shadowed.append(source)
                    continue
                candidates[source.name] = source
        for source in shadowed:
            logger.info(
                "skill %r from %s is shadowed by a higher-precedence skill",
                source.name,
                source.path,
            )
        for source in candidates.values():
            compiled = self._compile(source)
            try:
                self._engine.consult(compiled)
            except Exception as error:
                raise SkillConfigError(
                    f"cannot load skill {source.name!r} from {source.path}: {error}"
                ) from error
        self._sources = candidates
        self._validate_discovered(candidates)
        self._descriptors = {d.name: d for d in self._project_catalog()}
        self._validate_authored_metadata(candidates, self._descriptors)
        # Prolog-RLM interop: project the fresh catalog into the rlm tool
        # pack when the bridge is active; dormant engines ignore this.
        self._engine.query_once(
            "catch(skill_rlm_bridge:sync_from_skill_registry, _, true)"
        )
        return list(self._descriptors.values())

    def reload(self) -> list[SkillDescriptor]:
        """Re-discover from disk (consult replaces dynamic multifile state)."""

        return self.discover()

    def catalog(self) -> list[SkillDescriptor]:
        """Current descriptors from the Prolog contract, sorted by name.

        A fresh registry that was never discovered reads its roots from
        disk first, so catalog-only callers still observe the configured
        skill roots (the tool registry discovers explicitly and keeps
        using its already-loaded descriptors).
        """

        if not self._descriptors and self.roots:
            return self.discover()
        if not self._descriptors:
            self._descriptors = {d.name: d for d in self._project_catalog()}
        return list(self._descriptors.values())

    def invoke(self, name: str, args: Mapping[str, Any]) -> str:
        """Run one skill through ``skill_invoke_row/6`` and return its text."""

        if not isinstance(args, Mapping):
            raise ValueError("skill arguments must be a dict")
        row = self._engine.query_once(
            f"skill_registry:skill_invoke_row({_atom(name)}, "
            f"{_dict_term(args)}, StatusKind, Text, ErrorCode, ErrorMessage)"
        )
        if row is None:
            raise SkillInvokeError(
                "skill_failed", "skill invocation produced no result"
            )
        status = _text(row["StatusKind"])
        if status == "ok":
            return _text(row["Text"])
        raise SkillInvokeError(_text(row["ErrorCode"]), _text(row["ErrorMessage"]))

    # --- internals ---------------------------------------------------------

    def _compile(self, source: _SkillSource) -> Path:
        """Materialize one skill as a module file in the compiled directory.

        Skills are authored without a module declaration; the registry owns
        module identity so consulting is idempotent per skill name. Native
        files are stripped and re-wrapped the same way markdown fences and
        org tangles are, so every format takes one canonical compiled path.
        """

        try:
            raw = source.path.read_text(encoding="utf-8")
        except OSError as error:
            raise SkillConfigError(
                f"cannot read skill {source.name!r} from {source.path}: {error}"
            ) from error
        if source.format == "markdown":
            body = _extract_prolog_fences(raw, source.path)
        elif source.format == "org":
            body = _tangle_org_prolog(raw, source.path)
        else:
            body = raw
        body = _MODULE_DIRECTIVE_RE.sub("", body, count=1)
        compiled = _compiled_dir() / f"{source.name}.pl"
        rendered = f":- module(zara_skill_{source.name}, []).\n{body}"
        if not compiled.exists() or compiled.read_text(encoding="utf-8") != rendered:
            staging = compiled.with_suffix(".pl.tmp")
            staging.write_text(rendered, encoding="utf-8")
            os.replace(staging, compiled)
        return compiled

    def _scope_for(self, index: int, root: Path) -> str:
        if self._repo_root is not None:
            project = self._repo_root / ".zara" / "skills"
            if _same_path(root, project):
                return "project"
        if self._config_home is not None:
            if _same_path(root, self._config_home / "zarathushtra" / "skills"):
                return "global"
        if self._repo_root is None and self._config_home is None:
            if index == 0:
                return "project"
            if index == 1:
                return "global"
        return "extra"

    def _validate_discovered(
        self, candidates: Mapping[str, _SkillSource]
    ) -> None:
        registered = {row["Name"] for row in self._registered_rows()}
        for name, source in candidates.items():
            if name not in registered:
                problems = self._engine.query_all(
                    f"skill_registry:skill_problem({_atom(name)}, Problem)"
                )
                detail = "; ".join(
                    sorted(_text(row["Problem"]) for row in problems)
                )
                raise SkillConfigError(
                    f"skill {name!r} from {source.path} has an invalid descriptor"
                    + (f": {detail}" if detail else "")
                )

    def _validate_authored_metadata(
        self,
        candidates: Mapping[str, _SkillSource],
        descriptors: Mapping[str, SkillDescriptor],
    ) -> None:
        """Authored keywords/frontmatter must not drift from the code."""

        for name, source in candidates.items():
            descriptor = descriptors.get(name)
            if descriptor is None:
                continue
            authored_name = source.meta.get("name")
            if authored_name is not None and authored_name != name:
                raise SkillConfigError(
                    f"skill {source.path} declares name {authored_name!r} "
                    f"but the skill directory/name is {name!r}"
                )
            authored_description = source.meta.get("description")
            if (
                authored_description is not None
                and authored_description != descriptor.description
            ):
                raise SkillConfigError(
                    f"skill {source.path} declares description "
                    f"{authored_description!r} but its implementation "
                    f"registers {descriptor.description!r}"
                )

    def _registered_rows(self) -> list[Dict[str, Any]]:
        return self._engine.query_all(
            "skill_registry:skill_catalog_row(Name, Description, "
            "SideEffect, ArgCount)",
            max_solutions=_CATALOG_ROW_LIMIT,
        )

    def _project_catalog(self) -> list[SkillDescriptor]:
        descriptors: list[SkillDescriptor] = []
        args_by_skill: Dict[str, list[SkillArg]] = {}
        for row in self._engine.query_all(
            "skill_registry:skill_arg_row(Name, Index, ArgName, ArgType, "
            "Required, Description)",
            max_solutions=1024,
        ):
            args_by_skill.setdefault(_text(row["Name"]), []).append(
                SkillArg(
                    name=_text(row["ArgName"]),
                    type=_text(row["ArgType"]),
                    required=_text(row["Required"]) == "true",
                    description=_text(row["Description"]),
                )
            )
        for row in self._registered_rows():
            name = _text(row["Name"])
            source = self._sources.get(name)
            descriptors.append(
                SkillDescriptor(
                    name=name,
                    description=_text(row["Description"]),
                    side_effect=_text(row["SideEffect"]),
                    args=tuple(args_by_skill.get(name, ())),
                    source=source.path if source else Path(""),
                    scope=source.scope if source else "extra",
                )
            )
        return descriptors


def _skill_sources(root: Path, scope: str) -> list[_SkillSource]:
    """Enumerate authored skill sources in one root, precedence applied.

    Within a skill directory the tangled/native ``skill.pl`` artifact wins
    over re-tangling an org source (the emacs org-babel workflow produces it
    first). An org source and markdown fences both defining logic is an
    error; implementation-free markdown or org is not a runtime skill and is
    ignored here.
    """

    if not root.is_dir():
        return []
    sources: list[_SkillSource] = []
    for child in sorted(root.iterdir()):
        if child.is_file() and child.suffix == ".pl":
            sources.append(
                _SkillSource(child.stem, "native", child, scope, {})
            )
            continue
        if child.is_file() and child.suffix == ".org":
            source = _org_source(child.stem, child, scope)
            if source is not None:
                sources.append(source)
            continue
        if child.is_dir():
            skill_pl = child / "skill.pl"
            skill_org = child / "skill.org"
            skill_md = child / "SKILL.md"
            org_source = (
                _org_source(child.name, skill_org, scope)
                if skill_org.is_file()
                else None
            )
            md_source = (
                _markdown_source(child.name, skill_md, scope)
                if skill_md.is_file()
                else None
            )
            if org_source is not None and md_source is not None:
                raise SkillConfigError(
                    f"ambiguous skill implementation for {child.name!r}: "
                    f"{skill_org} and {skill_md} both define logic"
                )
            if skill_pl.is_file():
                if md_source is not None:
                    raise SkillConfigError(
                        f"ambiguous skill implementation for {child.name!r}: "
                        f"{skill_md} fences and {skill_pl} both define logic"
                    )
                # The tangled artifact (or hand-written native skill) wins
                # over re-tangling the org source beside it.
                sources.append(
                    _SkillSource(child.name, "native", skill_pl, scope, {})
                )
                continue
            if org_source is not None:
                sources.append(org_source)
            elif md_source is not None:
                sources.append(md_source)
            # else: prompt-context-only or empty — not a runtime skill
    names: Dict[str, list[_SkillSource]] = {}
    for source in sources:
        names.setdefault(source.name, []).append(source)
    resolved: list[_SkillSource] = []
    for name, group in names.items():
        natives = [s for s in group if s.format == "native"]
        orgs = [s for s in group if s.format == "org"]
        mds = [s for s in group if s.format == "markdown"]
        if len(natives) > 1 or len(orgs) > 1:
            raise SkillConfigError(
                f"ambiguous skill implementation for {name!r}: "
                + ", ".join(str(s.path) for s in group)
            )
        if mds and (natives or orgs):
            raise SkillConfigError(
                f"ambiguous skill implementation for {name!r}: "
                + ", ".join(str(s.path) for s in group)
            )
        if natives:
            resolved.append(natives[0])
        elif orgs:
            resolved.append(orgs[0])
        else:
            resolved.append(mds[0])
    _validate_skill_names(resolved)
    return resolved


def _org_source(name: str, path: Path, scope: str) -> Optional[_SkillSource]:
    try:
        raw = path.read_text(encoding="utf-8")
    except OSError as error:
        raise SkillConfigError(
            f"cannot read skill source {name!r} from {path}: {error}"
        ) from error
    body = _tangle_org_prolog(raw, path)
    if not body:
        return None
    meta: Dict[str, str] = {}
    title = _ORG_TITLE_RE.search(raw)
    if title:
        meta["name"] = title.group(1)
    description = _ORG_DESC_RE.search(raw)
    if description:
        meta["description"] = description.group(1)
    return _SkillSource(name, "org", path, scope, meta)


def _markdown_source(
    name: str, path: Path, scope: str
) -> Optional[_SkillSource]:
    try:
        raw = path.read_text(encoding="utf-8")
    except OSError as error:
        raise SkillConfigError(
            f"cannot read skill source {name!r} from {path}: {error}"
        ) from error
    body = _extract_prolog_fences(raw, path)
    if not body:
        return None
    meta = _frontmatter_meta(raw)
    return _SkillSource(name, "markdown", path, scope, meta)


def _tangle_org_prolog(raw: str, path: Path) -> str:
    """Tangle ``#+begin_src prolog`` blocks; ``:tangle no`` blocks excluded."""

    parts: list[str] = []
    for match in _ORG_BLOCK_RE.finditer(raw):
        header = match.group(1)
        if ":tangle" in header and re.search(
            r":tangle[ \t]+no\b", header, re.IGNORECASE
        ):
            continue
        parts.append(match.group(2))
    return "\n".join(parts)


def _extract_prolog_fences(raw: str, path: Path) -> str:
    """Concatenate ```prolog fence bodies from markdown skill text."""

    parts = [match.group(1) for match in _MD_FENCE_RE.finditer(raw)]
    return "\n".join(parts)


def _frontmatter_meta(raw: str) -> Dict[str, str]:
    match = _FRONTMATTER_RE.match(raw)
    if match is None:
        return {}
    meta: Dict[str, str] = {}
    for key, value in _FRONTMATTER_KEY_RE.findall(match.group(1)):
        if key in ("name", "description"):
            meta[key] = value.strip()
    return meta


def _validate_skill_names(sources: Sequence[_SkillSource]) -> None:
    for source in sources:
        if not _SKILL_NAME_RE.fullmatch(source.name):
            raise SkillConfigError(
                f"invalid skill name {source.name!r} for {source.path}; "
                "names must be lowercase snake_case"
            )


def _same_path(left: Path, right: Path) -> bool:
    try:
        return left.resolve() == right.resolve()
    except OSError:
        return False


def _atom(value: str) -> str:
    escaped = (
        value.replace("\\", "\\\\")
        .replace("'", "\\'")
        .replace("\n", "\\n")
        .replace("\r", "\\r")
        .replace("\t", "\\t")
    )
    return f"'{escaped}'"


def _dict_term(args: Mapping[str, Any]) -> str:
    """Encode a JSON-shaped mapping as a tagged SWI dict term.

    Keys must be plain identifier atoms and values are JSON-encoded, so the
    goal string cannot escape the argument surface.
    """

    pairs = []
    for key, value in args.items():
        if not isinstance(key, str) or not _ARG_KEY_RE.fullmatch(key):
            raise ValueError(f"invalid skill argument key: {key!r}")
        pairs.append(f"{key}:{_value_term(value)}")
    return "_{" + ",".join(pairs) + "}"


def _value_term(value: Any) -> str:
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, str):
        return json.dumps(value, ensure_ascii=False)
    if isinstance(value, int):
        return str(value)
    if isinstance(value, float):
        import math

        if not math.isfinite(value):
            raise ValueError("non-finite numbers are not Prolog terms")
        return repr(value)
    if isinstance(value, (list, tuple)):
        return "[" + ",".join(_value_term(item) for item in value) + "]"
    raise ValueError(f"unsupported skill argument type: {type(value).__name__}")


def _text(value: Any) -> str:
    if isinstance(value, str):
        return value
    if isinstance(value, bytes):
        return value.decode("utf-8", "replace")
    text = getattr(value, "value", None)
    if isinstance(text, str):
        return text
    return str(value)
