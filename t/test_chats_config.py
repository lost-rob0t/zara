"""Config surface for the file-backed chat export ([chats], issue #486)."""

from __future__ import annotations

from pathlib import Path

import pytest

from zara.config import DEFAULT_CONFIG_TOML, ConfigError, ZaraConfig


CHATS_TEMPLATE_BLOCK = '''enabled = false
# mode = "org+json"   # org+json | org | json   (only when enabled)
# scope = "project"   # project | global | both  (only when enabled)'''


def _config_with(tmp_path: Path, body: str) -> ZaraConfig:
    replacement = body if body else CHATS_TEMPLATE_BLOCK
    base = DEFAULT_CONFIG_TOML.replace(CHATS_TEMPLATE_BLOCK, replacement, 1)
    config_path = tmp_path / "config.toml"
    config_path.write_text(base)
    return ZaraConfig(str(config_path))


def test_default_config_ships_the_chats_section_disabled(tmp_path):
    config = _config_with(tmp_path, "")

    assert "[chats]" in DEFAULT_CONFIG_TOML
    assert config.get_chats_config() == {
        "enabled": False,
        "mode": "org+json",
        "scope": "project",
    }


def test_chats_values_are_preserved(tmp_path):
    config = _config_with(tmp_path, 'enabled = true\nmode = "org"\nscope = "both"\n')

    assert config.get_chats_config() == {
        "enabled": True,
        "mode": "org",
        "scope": "both",
    }


@pytest.mark.parametrize(
    "setting",
    [
        'mode = "yaml"',
        'scope = "cloud"',
        "mode = 1",
        "enabled = \"yes\"",
    ],
)
def test_invalid_chats_settings_are_rejected(tmp_path, setting):
    with pytest.raises(ConfigError, match="chats"):
        _config_with(tmp_path, f"{setting}\n")


def test_invalid_chats_mode_and_scope_are_rejected_even_while_disabled(tmp_path):
    with pytest.raises(ConfigError, match="chats"):
        _config_with(tmp_path, 'enabled = false\nmode = "yaml"\nscope = "cloud"\n')


def test_chats_section_must_be_a_table(tmp_path):
    base = DEFAULT_CONFIG_TOML.replace("[desktop]", "chats = 3\n\n[desktop]", 1)
    config_path = tmp_path / "config.toml"
    config_path.write_text(base)
    with pytest.raises(ConfigError, match="chats"):
        ZaraConfig(str(config_path))
