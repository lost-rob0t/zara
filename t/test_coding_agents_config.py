import pytest

from zara.config import DEFAULT_CONFIG_TOML, ConfigError, ZaraConfig


def write_config(tmp_path, body):
    config_path = tmp_path / "config.toml"
    config_path.write_text(body)
    return config_path


def test_coding_agents_defaults_are_gated_off(tmp_path):
    config_path = write_config(tmp_path, "[coding_agents]\n")
    config = ZaraConfig(str(config_path))
    assert config.get_coding_agents_config() == {
        "enabled": False,
        "default_harness": "opencode",
        "max_sessions": 4,
        "command_timeout_seconds": 1200.0,
        "max_output_chars": 20000,
        "projects": {},
        "harnesses": {},
    }


def test_coding_agents_values_are_preserved(tmp_path):
    config_path = write_config(
        tmp_path,
        "[coding_agents]\n"
        "enabled = true\n"
        'default_harness = "claude"\n'
        "max_sessions = 2\n"
        "command_timeout_seconds = 300.5\n"
        "max_output_chars = 4096\n"
        "\n[coding_agents.projects]\n"
        'zarathushtra = "~/Documents/Projects/Zarathushtra"\n'
        "\n[coding_agents.harnesses.aider]\n"
        'interactive = ["aider"]\n'
        'headless_prefix = ["aider", "--message"]\n'
        'new_session_args = ["--load", "{session}"]\n'
        'resume_args = ["--load", "{session}"]\n',
    )
    config = ZaraConfig(str(config_path))
    coding = config.get_coding_agents_config()
    assert coding["enabled"] is True
    assert coding["default_harness"] == "claude"
    assert coding["max_sessions"] == 2
    assert coding["command_timeout_seconds"] == 300.5
    assert coding["max_output_chars"] == 4096
    assert coding["projects"] == {
        "zarathushtra": "~/Documents/Projects/Zarathushtra"
    }
    assert coding["harnesses"]["aider"]["headless_prefix"] == [
        "aider",
        "--message",
    ]


@pytest.mark.parametrize(
    "setting",
    [
        "enabled = 1",
        'enabled = "yes"',
        "default_harness = 5",
        "max_sessions = true",
        "max_sessions = 0",
        "max_sessions = 17",
        "max_sessions = 1.5",
        "command_timeout_seconds = true",
        "command_timeout_seconds = 0",
        "command_timeout_seconds = -1.0",
        "command_timeout_seconds = nan",
        "command_timeout_seconds = inf",
        "max_output_chars = false",
        "max_output_chars = 0",
        "max_output_chars = 200001",
        'max_output_chars = "big"',
    ],
)
def test_coding_agents_scalars_are_validated(tmp_path, setting):
    config_path = write_config(tmp_path, f"[coding_agents]\n{setting}\n")
    with pytest.raises(ConfigError, match="coding_agents"):
        ZaraConfig(str(config_path))


def test_coding_agents_projects_must_be_string_table(tmp_path):
    config_path = write_config(
        tmp_path, "[coding_agents]\n[coding_agents.projects]\napp = 3\n"
    )
    with pytest.raises(ConfigError, match="projects"):
        ZaraConfig(str(config_path))


def test_coding_agents_harnesses_must_be_tables_of_tables(tmp_path):
    config_path = write_config(
        tmp_path, "[coding_agents]\n[coding_agents.harnesses]\nmine = 7\n"
    )
    with pytest.raises(ConfigError, match="harnesses"):
        ZaraConfig(str(config_path))


def test_coding_agents_section_must_be_a_table(tmp_path):
    config_path = write_config(tmp_path, 'coding_agents = "on"\n')
    with pytest.raises(ConfigError, match="coding_agents"):
        ZaraConfig(str(config_path))


def test_shipped_default_toml_keeps_coding_agents_disabled():
    import tomllib

    parsed = tomllib.loads(DEFAULT_CONFIG_TOML)
    assert parsed["coding_agents"]["enabled"] is False
    assert parsed["coding_agents"]["default_harness"] == "opencode"
