"""Prolog-native runtime skill registry tests (ZARA-SKILL/1, native format)."""

from __future__ import annotations

import pathlib

import pytest

from zara.prolog_engine import PrologEngine
from zara.prolog_skills import (
    PrologSkillRegistry,
    SkillConfigError,
    SkillInvokeError,
    resolve_skill_roots,
)

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent

_ENGINE = None


def get_engine() -> PrologEngine:
    global _ENGINE
    if _ENGINE is not None:
        return _ENGINE
    engine = PrologEngine()
    engine.consult(REPO_ROOT / "modules" / "skill_registry.pl")
    _ENGINE = engine
    return _ENGINE


ECHO_SKILL = """
:- module(zara_skill_echo, []).
:- multifile skill_registry:skill/2.
:- multifile skill_registry:skill_run/3.

skill_registry:skill(echo, skill([
    description("Echo the supplied text back."),
    side_effect(pure),
    arg(text, string, [required(true), description("Text to echo.")]),
    arg(prefix, string, [required(false), description("Optional prefix.")])
])).

skill_registry:skill_run(echo, Args, Echoed) :-
    get_dict(text, Args, Text),
    (   get_dict(prefix, Args, Prefix)
    ->  format(string(Echoed), "~s~s", [Prefix, Text])
    ;   Echoed = Text
    ).
"""

GLOBAL_ECHO_SKILL = """
:- module(zara_skill_echo, []).
:- multifile skill_registry:skill/2.
:- multifile skill_registry:skill_run/3.

skill_registry:skill(echo, skill([
    description("Global fallback echo."),
    side_effect(pure),
    arg(text, string, [required(true), description("Text to echo.")])
])).

skill_registry:skill_run(echo, Args, Echoed) :-
    get_dict(text, Args, Echoed).
"""

MIXED_ARGS_SKILL = """
:- module(zara_skill_probe, []).
:- multifile skill_registry:skill/2.
:- multifile skill_registry:skill_run/3.

skill_registry:skill(probe, skill([
    description("Marshal every supported argument type."),
    side_effect(read),
    arg(text, string, [required(true), description("A string.")]),
    arg(count, integer, [required(false), description("An integer.")]),
    arg(ratio, number, [required(false), description("A float.")]),
    arg(flag, boolean, [required(false), description("A boolean.")]),
    arg(tags, string, [required(false), description("A second string.")])
])).

skill_registry:skill_run(probe, Args, Rendered) :-
    get_dict(text, Args, Text),
    (   get_dict(count, Args, Count) -> true ; Count = missing ),
    (   get_dict(ratio, Args, Ratio) -> true ; Ratio = missing ),
    (   get_dict(flag, Args, Flag) -> true ; Flag = missing ),
    (   get_dict(tags, Args, Tags) -> true ; Tags = missing ),
    format(string(Rendered), "~w|~w|~w|~w|~w", [Text, Count, Ratio, Flag, Tags]).
"""


def write_skill(root: pathlib.Path, name: str, body: str) -> pathlib.Path:
    skill_dir = root / name
    skill_dir.mkdir(parents=True, exist_ok=True)
    path = skill_dir / "skill.pl"
    path.write_text(body, encoding="utf-8")
    return path


def make_registry(tmp_path: pathlib.Path, **skills: str) -> PrologSkillRegistry:
    root = tmp_path / "project" / ".zara" / "skills"
    root.mkdir(parents=True)
    for name, body in skills.items():
        write_skill(root, name, body)
    return PrologSkillRegistry(get_engine(), [root])


# --- root resolution -------------------------------------------------------------


def test_resolve_skill_roots_mirrors_expert_pattern(tmp_path, monkeypatch):
    project = tmp_path / "repo"
    project_root = project / ".zara" / "skills"
    project_root.mkdir(parents=True)
    xdg = tmp_path / "xdg" / "zarathushtra" / "skills"
    xdg.mkdir(parents=True)
    extra = tmp_path / "extra"
    extra.mkdir()
    missing = tmp_path / "missing"

    monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path / "xdg"))
    roots = resolve_skill_roots(project, [str(extra), str(missing)])

    assert roots == [project_root.resolve(), xdg.resolve(), extra.resolve()]


def test_resolve_skill_roots_drops_symlinked_roots(tmp_path, monkeypatch):
    import os

    project = tmp_path / "repo"
    linked = tmp_path / "linked"
    linked.mkdir()
    (project / ".zara").mkdir(parents=True)
    os.symlink(linked, project / ".zara" / "skills")

    monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path / "nope"))
    assert resolve_skill_roots(project, []) == []


# --- discovery --------------------------------------------------------------------


def test_discover_native_skills(tmp_path):
    registry = make_registry(tmp_path, echo=ECHO_SKILL)
    descriptors = registry.discover()

    assert [d.name for d in descriptors] == ["echo"]
    echo = descriptors[0]
    assert echo.description == "Echo the supplied text back."
    assert echo.side_effect == "pure"
    assert echo.scope == "project"
    assert [(a.name, a.type, a.required) for a in echo.args] == [
        ("text", "string", True),
        ("prefix", "string", False),
    ]


def test_discover_flat_skill_files(tmp_path):
    registry = make_registry(tmp_path)
    root = registry.roots[0]
    (root / "flat_one.pl").write_text(
        """
:- module(zara_skill_flat_one, []).
:- multifile skill_registry:skill/2.
:- multifile skill_registry:skill_run/3.

skill_registry:skill(flat_one, skill([description("Flat skill.")])).
skill_registry:skill_run(flat_one, _Args, "flat").
""",
        encoding="utf-8",
    )
    descriptors = registry.discover()
    assert [d.name for d in descriptors] == ["flat_one"]


def test_discover_rejects_invalid_skill_name(tmp_path):
    registry = make_registry(tmp_path)
    root = registry.roots[0]
    (root / "Not-A-Skill.pl").write_text(
        ":- module(zara_skill_bad, []).\n", encoding="utf-8"
    )
    with pytest.raises(SkillConfigError, match="Not-A-Skill"):
        registry.discover()


def test_discover_rejects_name_mismatch(tmp_path):
    registry = make_registry(
        tmp_path,
        echo=ECHO_SKILL.replace("skill(echo,", "skill(weather,"),
    )
    with pytest.raises(SkillConfigError, match="echo"):
        registry.discover()


def test_discover_wraps_prolog_load_errors_with_the_path(tmp_path):
    registry = make_registry(tmp_path)
    write_skill(
        registry.roots[0],
        "broken",
        ":- module(zara_skill_broken, []).\nsyntax_error_here((",
    )
    with pytest.raises(SkillConfigError, match="broken"):
        registry.discover()


def test_project_skills_shadow_global(tmp_path):
    project_root = tmp_path / "project" / ".zara" / "skills"
    global_root = tmp_path / "global"
    write_skill(project_root, "echo", ECHO_SKILL)
    write_skill(global_root, "echo", GLOBAL_ECHO_SKILL)

    registry = PrologSkillRegistry(
        get_engine(), [project_root, global_root]
    )
    descriptors = registry.discover()

    assert [d.name for d in descriptors] == ["echo"]
    assert descriptors[0].description == "Echo the supplied text back."
    assert descriptors[0].scope == "project"


def test_invalid_descriptor_fails_discovery(tmp_path):
    registry = make_registry(
        tmp_path,
        bad=ECHO_SKILL.replace("skill(echo,", "skill(bad,").replace(
            "description(\"Echo the supplied text back.\")", "description(42)"
        ),
    )
    with pytest.raises(SkillConfigError, match="bad"):
        registry.discover()


# --- catalog + invocation ----------------------------------------------------------


def test_invoke_echoes_string_args(tmp_path):
    registry = make_registry(tmp_path, echo=ECHO_SKILL)
    registry.discover()

    assert registry.invoke("echo", {"text": "hi"}) == "hi"
    assert registry.invoke("echo", {"text": "hi", "prefix": "~ "}) == "~ hi"


def test_invoke_requires_known_skill(tmp_path):
    registry = make_registry(tmp_path, echo=ECHO_SKILL)
    registry.discover()

    with pytest.raises(SkillInvokeError) as error:
        registry.invoke("nosuch", {})
    assert error.value.code == "unknown_skill"


def test_invoke_maps_argument_errors(tmp_path):
    registry = make_registry(tmp_path, echo=ECHO_SKILL)
    registry.discover()

    with pytest.raises(SkillInvokeError) as missing:
        registry.invoke("echo", {})
    assert missing.value.code == "missing_arg"

    with pytest.raises(SkillInvokeError) as wrong_type:
        registry.invoke("echo", {"text": 7})
    assert wrong_type.value.code == "invalid_type"

    with pytest.raises(SkillInvokeError) as unknown:
        registry.invoke("echo", {"text": "hi", "nope": 1})
    assert unknown.value.code == "unknown_arg"

    with pytest.raises(ValueError, match="must be a dict"):
        registry.invoke("echo", "not-a-dict")


def test_invoke_marshals_supported_types(tmp_path):
    registry = make_registry(tmp_path, probe=MIXED_ARGS_SKILL)
    registry.discover()

    rendered = registry.invoke(
        "probe",
        {
            "text": "hi",
            "count": 3,
            "ratio": 1.5,
            "flag": True,
            "tags": "zara",
        },
    )
    # format/3 ~w renders strings quoted (write/1 semantics); the pin is that
    # each JSON type survives the marshalling into the dict term.
    assert rendered == "hi|3|1.5|true|zara"


def test_invoke_rejects_unserializable_keys(tmp_path):
    registry = make_registry(tmp_path, echo=ECHO_SKILL)
    registry.discover()

    with pytest.raises(ValueError, match="argument key"):
        registry.invoke("echo", {"text; drop": "hi"})


def test_invoke_surfaces_oversized_results(tmp_path):
    oversized = """
:- module(zara_skill_big, []).
:- multifile skill_registry:skill/2.
:- multifile skill_registry:skill_run/3.

skill_registry:skill(big, skill([
    description("Returns an oversized result."),
    arg(text, string, [required(true), description("Ignored.")])
])).

skill_registry:skill_run(big, _Args, Echoed) :-
    length(Big, 262145),
    maplist(=(0'x), Big),
    atom_codes(BigAtom, Big),
    atom_string(BigAtom, Echoed).
"""
    registry = make_registry(tmp_path, big=oversized)
    registry.discover()
    with pytest.raises(SkillInvokeError) as error:
        registry.invoke("big", {"text": "hi"})
    assert error.value.code == "invalid_result"


def test_reload_picks_up_edits(tmp_path):
    registry = make_registry(tmp_path, echo=ECHO_SKILL)
    registry.discover()
    path = write_skill(registry.roots[0], "echo", GLOBAL_ECHO_SKILL)

    registry.reload()

    descriptors = registry.catalog()
    assert [d.name for d in descriptors] == ["echo"]
    assert descriptors[0].description == "Global fallback echo."
    assert path.exists()


def test_registry_requires_engine():
    with pytest.raises(ValueError, match="engine"):
        PrologSkillRegistry(None, [])
