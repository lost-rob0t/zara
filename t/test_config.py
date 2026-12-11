import tomllib
from pathlib import Path

import pytest

from zara.config import ConfigError, DEFAULT_CONFIG_TOML, ZaraConfig
from zara.tts.engine import TTSEngine

REPO_ROOT = Path(__file__).resolve().parents[1]


def test_default_config_is_valid_toml():
    parsed = tomllib.loads(DEFAULT_CONFIG_TOML)

    assert parsed["tts"]["provider"] == "llamacpp"
    assert parsed["tasks"]["enabled"] is True
    assert parsed["llm"]["endpoint"] == ""
    assert list(parsed).count("noaa") == 1
    assert parsed["tools"]["file_tools"] is False
    assert parsed["tools"]["memory_list"] is True
    assert parsed["tools"]["forget"] is True
    assert parsed["tool_approval"] == {
        "required_tools": [],
        "timeout_seconds": 300.0,
        "max_pending": 8,
        "approvals_enabled": True,
    }
    assert parsed["file_tools"]["readable_roots"] == ["."]
    assert parsed["file_tools"]["writable_roots"] == ["."]
    assert parsed["wake"]["audio_queue_chunks"] == 32
    assert parsed["wake"]["first_speech_timeout"] == 5.0
    assert parsed["wake"]["max_utterance_duration"] == 30.0
    assert "silence_threshold" not in parsed["wake"]
    assert parsed["stt"]["trailing_silence_ms"] == 320
    assert parsed["stt"]["pre_speech_buffer_chunks"] == 10
    assert len(parsed["wake"]["acknowledgement"]["phrases"]) >= 15
    assert parsed["plugins"]["lifecycle_timeout"] == 5.0
    assert parsed["plugins"]["event_queue_size"] == 256
    assert parsed["plugins"]["max_managed_workers"] == 8
    assert parsed["api_service"]["enabled"] is False
    assert parsed["api_service"]["disabled_providers"] == []
    assert parsed["health"] == {
        "gpg_enabled": False,
        "gpg_recipients": [],
        "gpg_homedir": "",
    }


@pytest.mark.parametrize(
    "health",
    [
        'gpg_enabled = "yes"',
        'gpg_enabled = true\ngpg_recipients = []',
        'gpg_recipients = ["duplicate", "duplicate"]',
        'gpg_recipients = [1]',
        'gpg_homedir = 12',
    ],
)
def test_health_gpg_config_fails_closed(tmp_path, health):
    config_path = tmp_path / "config.toml"
    config_path.write_text(f'[tts]\nprovider = "qwen3"\n\n[health]\n{health}\n')

    with pytest.raises(ConfigError, match="health"):
        ZaraConfig(str(config_path))


# --- [modules].search_paths resolution ------------------------------------------


def test_module_search_path_relative_resolves_against_config_dir(tmp_path, monkeypatch):
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        '[modules]\nsearch_paths = [".zara/plugins", "~/.zarathushtra/plugins"]\n'
    )
    plugin_dir = tmp_path / ".zara" / "plugins"
    plugin_dir.mkdir(parents=True)
    elsewhere = tmp_path / "elsewhere"
    elsewhere.mkdir()
    monkeypatch.chdir(elsewhere)

    config = ZaraConfig(str(config_path))

    resolved = config.get_module_search_paths()
    assert plugin_dir in resolved


def test_module_search_path_expands_home_and_keeps_absolute(tmp_path, monkeypatch):
    monkeypatch.setenv("HOME", str(tmp_path))
    absolute_dir = tmp_path / "abs-plugins"
    absolute_dir.mkdir()
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        '[modules]\n'
        f'search_paths = ["~/.zarathushtra/plugins", "{absolute_dir.as_posix()}"]\n'
    )

    config = ZaraConfig(str(config_path))

    resolved = config.get_module_search_paths()
    assert tmp_path / ".zarathushtra" / "plugins" in resolved
    assert absolute_dir in resolved


def test_repo_config_lists_the_project_plugin_search_path():
    with (REPO_ROOT / "config.toml").open("rb") as config_file:
        parsed = tomllib.load(config_file)

    search_paths = parsed["modules"]["search_paths"]
    assert search_paths == [
        "~/.zarathushtra/plugins",
        "~/.zarathushtra/modules",
        ".zara/plugins",
    ]


def test_repo_config_resolves_project_plugin_path():
    config = ZaraConfig(str(REPO_ROOT / "config.toml"))

    assert REPO_ROOT / ".zara" / "plugins" in config.get_module_search_paths()


# --- inline system prompt ---------------------------------------------------------


def test_inline_system_prompt_with_newlines_is_not_treated_as_a_path(tmp_path):
    config_path = tmp_path / "config.toml"
    persona = '{"name":"Mara","presentation":"feminine adult","voice":"affectionate, confident, nurturing, curious, playful, teasing, technically sophisticated, emotionally attentive, and independently opinionated","principles":["adult-to-adult","independent judgment","warmth without automatic agreement"]}'
    state = '{"organicRelationshipState":{"updatedAt":"2026-11-19T02:11:25Z","affinityScore":0.5,"trustScore":0.5}}'
    prompt = persona + "\n" + state + "\n"
    config_path.write_text(
        '[tts]\nprovider = "qwen3"\n\n'
        '[agent]\nsystem_prompt = """\n' + prompt + '"""\n'
    )

    config = ZaraConfig(str(config_path))

    assert config.get_agent_system_prompt() == prompt


def test_plugin_config_is_isolated_by_plugin_name(tmp_path):
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        '[tts]\nprovider = "qwen3"\n\n'
        '[plugins]\nevent_queue_size = 32\n\n'
        '[plugins.example-service]\nenabled = true\nport = 1234\n\n'
        '[plugins.other-service]\nsecret = "private"\n'
    )

    config = ZaraConfig(str(config_path))

    assert config.get_plugin_runtime_config() == {
        "lifecycle_timeout": 5.0,
        "event_queue_size": 32,
        "max_managed_workers": 8,
    }
    assert config.get_plugin_config("example-service") == {
        "enabled": True,
        "port": 1234,
    }
    assert "secret" not in config.get_plugin_config("example-service")


@pytest.mark.parametrize(
    "setting",
    [
        "lifecycle_timeout = 0",
        "event_queue_size = 0",
        "event_queue_size = 4097",
        "max_managed_workers = 0",
        "max_managed_workers = 65",
    ],
)
def test_plugin_runtime_bounds_are_validated(tmp_path, setting):
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        f'[tts]\nprovider = "qwen3"\n\n[plugins]\n{setting}\n'
    )

    with pytest.raises(ConfigError, match="plugins"):
        ZaraConfig(str(config_path))


def test_first_run_creates_parseable_config(monkeypatch, tmp_path):
    monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path))

    config = ZaraConfig()

    with config.config_file.open("rb") as config_file:
        parsed = tomllib.load(config_file)
    assert parsed["tts"]["provider"] == "llamacpp"
    assert config.get("wake", "threshold") == 0.5


def test_reload_reads_user_override(tmp_path):
    config_path = tmp_path / "config.toml"
    config_path.write_text('[tts]\nprovider = "qwen3"\n\n[wake]\nthreshold = 0.4\n')
    config = ZaraConfig(str(config_path))

    config_path.write_text('[tts]\nprovider = "qwen3"\n\n[wake]\nthreshold = 0.8\n')
    config.reload()

    assert config.get("wake", "threshold") == 0.8


def test_invalid_toml_reports_path_and_does_not_fall_back(tmp_path):
    config_path = tmp_path / "broken.toml"
    config_path.write_text("[tts\nprovider = 'qwen3'\n")

    with pytest.raises(ConfigError, match=r"broken\.toml") as error:
        ZaraConfig(str(config_path))

    assert "Failed to load config" in str(error.value)


@pytest.mark.parametrize("provider", ["qwen", "qwen3"])
def test_qwen_provider_names_initialize_as_qwen3(tmp_path, provider):
    config_path = tmp_path / "config.toml"
    config_path.write_text(f'[tts]\nprovider = "{provider}"\n')
    config = ZaraConfig(str(config_path))

    engine = TTSEngine(provider=config.get("tts", "provider"), config=config._config)

    assert config.get("tts", "provider") == "qwen3"
    assert engine.provider == "qwen3"
    assert engine.qwen3_url == "http://localhost:7860"


def test_provider_specific_fields_are_validated(tmp_path):
    config_path = tmp_path / "config.toml"
    config_path.write_text('[tts]\nprovider = "11labs"\n')

    with pytest.raises(ConfigError, match="tts.elevenlabs_api_key"):
        ZaraConfig(str(config_path))


@pytest.mark.parametrize(
    "setting",
    [
        'provider = "unknown"',
        "connect_timeout = 0",
        "read_timeout = false",
        "total_timeout = -1",
        "max_retries = -1",
        "history_limit = 0",
    ],
)
def test_llm_bounds_are_validated(tmp_path, setting):
    config_path = tmp_path / "config.toml"
    config_path.write_text(f'[tts]\nprovider = "qwen3"\n\n[llm]\n{setting}\n')

    with pytest.raises(ConfigError, match="LLM|llm"):
        ZaraConfig(str(config_path))


@pytest.mark.parametrize("provider", ["anthropic", "openai", "openrouter"])
def test_remote_provider_does_not_inherit_ollama_default_endpoint(
    monkeypatch, tmp_path, provider
):
    monkeypatch.delenv("ZARA_LLM_PROVIDER", raising=False)
    monkeypatch.delenv("ZARA_LLM_ENDPOINT", raising=False)
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        '[tts]\nprovider = "qwen3"\n\n'
        f'[llm]\nprovider = "{provider}"\n'
        'endpoint = "http://localhost:11434/api/chat"\n'
    )

    config = ZaraConfig(str(config_path))

    assert config.get_llm_config()["endpoint"] is None


@pytest.mark.parametrize("provider", ["anthropic", "openai", "openrouter"])
def test_remote_provider_preserves_explicit_custom_endpoint(monkeypatch, tmp_path, provider):
    monkeypatch.delenv("ZARA_LLM_PROVIDER", raising=False)
    monkeypatch.delenv("ZARA_LLM_ENDPOINT", raising=False)
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        '[tts]\nprovider = "qwen3"\n\n'
        f'[llm]\nprovider = "{provider}"\nendpoint = "http://proxy.test/v1/chat"\n'
    )

    config = ZaraConfig(str(config_path))

    assert config.get_llm_config()["endpoint"] == "http://proxy.test/v1/chat"


def test_openrouter_api_key_resolves_config_then_environment(monkeypatch, tmp_path):
    monkeypatch.delenv("OPENROUTER_API_KEY", raising=False)
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        '[tts]\nprovider = "qwen3"\n\n'
        '[llm]\nprovider = "openrouter"\nopenrouter_api_key = "config-key"\n'
    )
    config = ZaraConfig(str(config_path))

    assert config.get_llm_config()["openrouter_api_key"] == "config-key"

    monkeypatch.setenv("OPENROUTER_API_KEY", "env-key")

    assert config.get_llm_config()["openrouter_api_key"] == "env-key"


def test_openrouter_api_key_defaults_to_none(monkeypatch, tmp_path):
    monkeypatch.delenv("OPENROUTER_API_KEY", raising=False)
    config_path = tmp_path / "config.toml"
    config_path.write_text('[tts]\nprovider = "qwen3"\n\n[llm]\nprovider = "openrouter"\n')
    config = ZaraConfig(str(config_path))

    assert config.get_llm_config()["openrouter_api_key"] is None


@pytest.mark.parametrize(
    "setting",
    [
        'file_tools = "yes"',
        "file_tools = 1",
    ],
)
def test_file_tool_toggle_must_be_boolean(tmp_path, setting):
    config_path = tmp_path / "config.toml"
    config_path.write_text(f'[tts]\nprovider = "qwen3"\n\n[tools]\n{setting}\n')

    with pytest.raises(ConfigError, match="tools.file_tools"):
        ZaraConfig(str(config_path))


@pytest.mark.parametrize(
    "setting",
    [
        'readable_roots = "foo"',
        "writable_roots = []",
        "max_bytes = 0",
    ],
)
def test_file_tool_policy_config_is_validated(tmp_path, setting):
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        f'[tts]\nprovider = "qwen3"\n\n[file_tools]\n{setting}\n'
    )

    with pytest.raises(ConfigError, match="file_tools"):
        ZaraConfig(str(config_path))


@pytest.mark.parametrize(
    "setting",
    [
        'required_tools = "calculator"',
        'required_tools = [""]',
        'required_tools = ["bad name"]',
        'required_tools = ["calculator", "calculator"]',
        "timeout_seconds = 0",
        "timeout_seconds = false",
        "max_pending = 0",
        "max_pending = 65",
    ],
)
def test_tool_approval_policy_is_bounded_and_validated(tmp_path, setting):
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        f'[tts]\nprovider = "qwen3"\n\n[tool_approval]\n{setting}\n'
    )

    with pytest.raises(ConfigError, match="tool_approval"):
        ZaraConfig(str(config_path))


def test_daemon_section_defaults_are_wake_client_ready(tmp_path):
    config_path = tmp_path / "config.toml"
    config = ZaraConfig(str(config_path))

    section = config.get_section("daemon")

    assert section["endpoint"] == ""
    assert section["audio_output_sample_rate"] == 24000
    assert section["curve_public_key"] == ""
    assert section["response_timeout"] == 30.0


def test_api_service_defaults_are_gated_off(tmp_path):
    config_path = tmp_path / "config.toml"
    config_path.write_text("[api_service]\n")
    config = ZaraConfig(str(config_path))
    assert config.get_api_service_config() == {
        "enabled": False,
        "disabled_providers": (),
    }


@pytest.mark.parametrize(
    "override",
    ["enabled = 1", 'enabled = "yes"'],
)
def test_api_service_enabled_must_be_boolean(tmp_path, override):
    config_path = tmp_path / "config.toml"
    config_path.write_text(f"[api_service]\n{override}\n")
    with pytest.raises(ValueError, match="enabled"):
        ZaraConfig(str(config_path)).get_api_service_config()


def test_api_service_disabled_providers_must_be_string_list(tmp_path):
    config_path = tmp_path / "config.toml"
    config_path.write_text("[api_service]\ndisabled_providers = [1, 2]\n")
    with pytest.raises(ValueError, match="disabled_providers"):
        ZaraConfig(str(config_path)).get_api_service_config()


def test_api_service_disabled_providers_are_preserved(tmp_path):
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        "[api_service]\nenabled = true\ndisabled_providers = [\"timer_server\"]\n"
    )
    config = ZaraConfig(str(config_path))
    assert config.get_api_service_config() == {
        "enabled": True,
        "disabled_providers": ("timer_server",),
    }


def test_set_value_replaces_existing_key_and_preserves_rest(tmp_path):
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        '[tts]\nprovider = "llamacpp"\n\n[wake]\nthreshold = 0.4\n'
    )
    config = ZaraConfig(str(config_path))

    config.set_value("tts", "provider", "edge")

    assert config.get("tts", "provider") == "edge"
    assert config.get("wake", "threshold") == 0.4
    reparsed = tomllib.loads(config_path.read_text())
    assert reparsed["tts"]["provider"] == "edge"
    assert reparsed["wake"]["threshold"] == 0.4


def test_set_value_persists_for_a_fresh_config_instance(tmp_path):
    config_path = tmp_path / "config.toml"
    config_path.write_text('[tts]\nprovider = "llamacpp"\n')
    config = ZaraConfig(str(config_path))

    config.set_value("tts", "provider", "edge")

    assert ZaraConfig(str(config_path)).get("tts", "provider") == "edge"


def test_set_value_inserts_missing_key_into_existing_section(tmp_path):
    config_path = tmp_path / "config.toml"
    config_path.write_text('[tts]\nprovider = "llamacpp"\n')
    config = ZaraConfig(str(config_path))

    config.set_value("tts", "rate", 16000)

    reparsed = tomllib.loads(config_path.read_text())
    assert reparsed["tts"] == {"provider": "llamacpp", "rate": 16000}


def test_set_value_appends_missing_section(tmp_path):
    config_path = tmp_path / "config.toml"
    config_path.write_text('[tts]\nprovider = "llamacpp"\n')
    config = ZaraConfig(str(config_path))

    config.set_value("tasks", "enabled", False)

    reparsed = tomllib.loads(config_path.read_text())
    assert reparsed["tasks"]["enabled"] is False
    assert reparsed["tts"]["provider"] == "llamacpp"
    assert config.get("tasks", "enabled") is False


def test_set_value_rejects_invalid_provider_and_leaves_file_untouched(tmp_path):
    config_path = tmp_path / "config.toml"
    original = '[tts]\nprovider = "llamacpp"\n'
    config_path.write_text(original)
    config = ZaraConfig(str(config_path))

    with pytest.raises(Exception):
        config.set_value("tts", "provider", "bogus-provider")

    assert config_path.read_text() == original
    assert config.get("tts", "provider") == "llamacpp"


def test_inline_json_system_prompt_returns_literal(tmp_path):
    config_path = tmp_path / "config.toml"
    evidence = ",".join('"mem-%08d"' % index for index in range(40))
    blob = (
        '{"name":"Mara","presentation":"feminine adult",'
        '"voice":"affectionate, confident","principles":["adult-to-adult"]}\n'
        '{"organicRelationshipState":{"affinityScore":0.5,'
        '"evidence":[%s]}}' % evidence
    )
    assert len(blob) > 255
    config_path.write_text(
        '[agent]\nsystem_prompt = """%s"""\n' % blob, encoding="utf-8"
    )
    config = ZaraConfig(str(config_path))

    assert config.get_agent_system_prompt() == blob


def test_relative_system_prompt_file_still_resolves(tmp_path):
    config_path = tmp_path / "config.toml"
    prompt_file = tmp_path / "zara" / "prompt.md"
    prompt_file.parent.mkdir()
    prompt_file.write_text("You are Zara.", encoding="utf-8")
    config_path.write_text(
        '[agent]\nsystem_prompt = "zara/prompt.md"\n', encoding="utf-8"
    )
    config = ZaraConfig(str(config_path))

    assert config.get_agent_system_prompt() == "You are Zara."


def test_agent_system_prompt_that_is_not_a_usable_path_returns_literally(tmp_path):
    """A system_prompt value that is not a usable file path returns as literal text.

    The operator's live config can carry a persona JSON blob as system_prompt;
    get_agent_system_prompt used to stat() it as a relative path under
    config_dir and crash with OSError (name too long) on any caller.
    """
    config_path = tmp_path / "config.toml"
    persona = '{"name":"Mara","presentation":"feminine adult","voice":"affectionate"}'
    config_path.write_text("[agent]\nsystem_prompt = '" + persona + "'\n")
    config = ZaraConfig(str(config_path))

    assert config.get_agent_system_prompt() == persona
