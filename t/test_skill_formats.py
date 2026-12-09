"""Markdown and org-mode ZARA-SKILL/1 authoring format tests.

Markdown: ``<name>/SKILL.md`` whose ```prolog fences are the implementation,
or a sibling ``skill.pl`` (the tangled artifact). Org mode is the default
zara format: ``<name>.org`` / ``<name>/skill.org`` whose ``#+begin_src
prolog`` blocks are tangled at load; a tangled ``skill.pl`` beside the
source wins (the emacs org-babel workflow produces it first).
"""

from __future__ import annotations

import pathlib

import pytest

from zara.prolog_skills import PrologSkillRegistry, SkillConfigError

from test_prolog_skills import ECHO_SKILL, get_engine

ECHO_MD = """---
name: echo
description: Echo the supplied text back.
---

# Echo skill

Echoes text, optionally with a prefix.

```prolog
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
```
"""

ECHO_ORG = """#+TITLE: echo
#+DESCRIPTION: Echo the supplied text back.

Echo skill in the default zara literate format. The prolog source below is
tangled to skill.pl by the loader (or by emacs org-babel before load).

* Implementation

#+begin_src prolog :tangle skill.pl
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
#+end_src
"""

PLAIN_MD = """---
name: context-only
description: Prompt-context skill without an implementation.
---

Instructions only. The runtime skill registry ignores this file.
"""


def make_registry(tmp_path: pathlib.Path) -> PrologSkillRegistry:
    root = tmp_path / "skills"
    root.mkdir(parents=True, exist_ok=True)
    registry = PrologSkillRegistry(get_engine(), [root])
    return registry


def write_dir_skill(root: pathlib.Path, name: str, filename: str, body: str):
    skill_dir = root / name
    skill_dir.mkdir(parents=True, exist_ok=True)
    path = skill_dir / filename
    path.write_text(body, encoding="utf-8")
    return path


# --- markdown format ---------------------------------------------------------------


def test_markdown_fences_are_the_implementation(tmp_path):
    registry = make_registry(tmp_path)
    write_dir_skill(registry.roots[0], "echo", "SKILL.md", ECHO_MD)

    descriptors = registry.discover()

    assert [d.name for d in descriptors] == ["echo"]
    assert registry.invoke("echo", {"text": "hi", "prefix": "~ "}) == "~ hi"


def test_markdown_sibling_skill_pl_is_used_without_fences(tmp_path):
    registry = make_registry(tmp_path)
    write_dir_skill(registry.roots[0], "echo", "SKILL.md", PLAIN_MD)
    write_dir_skill(registry.roots[0], "echo", "skill.pl", ECHO_SKILL)

    descriptors = registry.discover()

    assert [d.name for d in descriptors] == ["echo"]


def test_markdown_fences_with_sibling_skill_pl_is_ambiguous(tmp_path):
    registry = make_registry(tmp_path)
    write_dir_skill(registry.roots[0], "echo", "SKILL.md", ECHO_MD)
    write_dir_skill(registry.roots[0], "echo", "skill.pl", ECHO_SKILL)

    with pytest.raises(SkillConfigError, match="ambiguous"):
        registry.discover()


def test_implementation_free_markdown_is_ignored(tmp_path):
    registry = make_registry(tmp_path)
    write_dir_skill(registry.roots[0], "context-only", "SKILL.md", PLAIN_MD)

    assert registry.discover() == []


def test_markdown_frontmatter_name_mismatch_fails(tmp_path):
    registry = make_registry(tmp_path)
    body = ECHO_MD.replace("name: echo", "name: weather")
    write_dir_skill(registry.roots[0], "echo", "SKILL.md", body)

    with pytest.raises(SkillConfigError, match="name"):
        registry.discover()


def test_markdown_frontmatter_description_mismatch_fails(tmp_path):
    registry = make_registry(tmp_path)
    body = ECHO_MD.replace(
        "description: Echo the supplied text back.",
        "description: Something else entirely.",
    )
    write_dir_skill(registry.roots[0], "echo", "SKILL.md", body)

    with pytest.raises(SkillConfigError, match="description"):
        registry.discover()


# --- org format (default zara format) ------------------------------------------------


def test_org_src_blocks_are_tangled(tmp_path):
    registry = make_registry(tmp_path)
    (registry.roots[0] / "echo.org").write_text(ECHO_ORG, encoding="utf-8")

    descriptors = registry.discover()

    assert [d.name for d in descriptors] == ["echo"]
    assert descriptors[0].description == "Echo the supplied text back."
    assert registry.invoke("echo", {"text": "hi"}) == "hi"


def test_org_skill_directory_form(tmp_path):
    registry = make_registry(tmp_path)
    write_dir_skill(registry.roots[0], "echo", "skill.org", ECHO_ORG)

    descriptors = registry.discover()

    assert [d.name for d in descriptors] == ["echo"]


def test_tangled_artifact_wins_over_org_source(tmp_path):
    registry = make_registry(tmp_path)
    write_dir_skill(registry.roots[0], "echo", "skill.org", ECHO_ORG)
    write_dir_skill(registry.roots[0], "echo", "skill.pl", ECHO_SKILL)

    descriptors = registry.discover()

    assert [d.name for d in descriptors] == ["echo"]
    assert descriptors[0].source.name == "skill.pl"


def test_org_without_prolog_blocks_is_documentation_beside_a_native_skill(tmp_path):
    """Org files never have to carry prolog src blocks: a notes-only org
    beside a skill.pl is pure documentation; the artifact is the skill."""

    registry = make_registry(tmp_path)
    write_dir_skill(
        registry.roots[0],
        "echo",
        "skill.org",
        "#+TITLE: echo\n#+DESCRIPTION: Echo the supplied text back.\n\n"
        "Design notes only. No source blocks.\n",
    )
    write_dir_skill(registry.roots[0], "echo", "skill.pl", ECHO_SKILL)

    descriptors = registry.discover()

    assert [d.name for d in descriptors] == ["echo"]
    assert descriptors[0].source.name == "skill.pl"
    assert registry.invoke("echo", {"text": "hi"}) == "hi"


def test_flat_notes_org_beside_flat_pl(tmp_path):
    registry = make_registry(tmp_path)
    (registry.roots[0] / "echo.org").write_text(
        "#+TITLE: echo\n\nNotes only, no source blocks.\n", encoding="utf-8"
    )
    (registry.roots[0] / "echo.pl").write_text(ECHO_SKILL, encoding="utf-8")

    descriptors = registry.discover()

    assert [d.name for d in descriptors] == ["echo"]
    assert descriptors[0].source.name == "echo.pl"


def test_org_tangle_no_block_is_excluded(tmp_path):
    registry = make_registry(tmp_path)
    body = ECHO_ORG.replace(
        "#+begin_src prolog :tangle skill.pl",
        "#+begin_src prolog :tangle no",
    )
    (registry.roots[0] / "echo.org").write_text(body, encoding="utf-8")

    assert registry.discover() == []


def test_org_without_prolog_blocks_is_ignored(tmp_path):
    registry = make_registry(tmp_path)
    (registry.roots[0] / "notes.org").write_text(
        "#+TITLE: notes\n\nJust notes.\n", encoding="utf-8"
    )

    assert registry.discover() == []


def test_org_title_mismatch_fails(tmp_path):
    registry = make_registry(tmp_path)
    body = ECHO_ORG.replace("#+TITLE: echo", "#+TITLE: weather")
    (registry.roots[0] / "echo.org").write_text(body, encoding="utf-8")

    with pytest.raises(SkillConfigError, match="declares name"):
        registry.discover()


def test_org_description_mismatch_fails(tmp_path):
    registry = make_registry(tmp_path)
    body = ECHO_ORG.replace(
        "#+DESCRIPTION: Echo the supplied text back.",
        "#+DESCRIPTION: Drifted text.",
    )
    (registry.roots[0] / "echo.org").write_text(body, encoding="utf-8")

    with pytest.raises(SkillConfigError, match="declares description"):
        registry.discover()


def test_org_and_markdown_implementations_are_ambiguous(tmp_path):
    registry = make_registry(tmp_path)
    write_dir_skill(registry.roots[0], "echo", "skill.org", ECHO_ORG)
    write_dir_skill(registry.roots[0], "echo", "SKILL.md", ECHO_MD)

    with pytest.raises(SkillConfigError, match="ambiguous"):
        registry.discover()


# --- bundled example -----------------------------------------------------------------


def test_bundled_example_org_skill_loads_and_runs():
    bundled = REPO_ROOT_EXAMPLE = (
        pathlib.Path(__file__).resolve().parents[1] / "skills" / "runtime"
    )
    registry = PrologSkillRegistry(get_engine(), [bundled])
    registry.discover()

    names = [d.name for d in registry.catalog()]
    assert "word_count" in names

    result = registry.invoke(
        "word_count", {"text": "one two three\nfour five"}
    )
    assert result == "words: 5 lines: 2"
