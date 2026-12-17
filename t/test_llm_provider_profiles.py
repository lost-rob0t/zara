"""Provider profiles: multiple named [[llm.profiles]] definitions (spp1).

A profile carries provider kind, model, endpoint, and API key. The flat
``[llm]`` keys remain the implicit default profile; resolution precedence is
profile > legacy flat keys > provider defaults, and API keys fall back to the
environment exactly as before.
"""

from __future__ import annotations

import tomllib
from pathlib import Path

import pytest

from zara.config import DEFAULT_CONFIG_TOML, ConfigError, ZaraConfig
from zara.llm import (
    PROVIDER_DEFAULT_ENDPOINTS,
    PROVIDER_DEFAULT_MODELS,
    SUPPORTED_LLM_PROVIDERS,
)
from zara.llm_providers import (
    DEFAULT_PROFILE_NAME,
    ProviderProfileError,
    list_llm_profiles,
    resolve_llm_profile,
    validate_llm_profiles,
)


def _legacy_section() -> dict:
    return {
        "provider": "openai",
        "model": "gpt-4o-mini",
        "endpoint": "",
        "anthropic_api_key": "legacy-anthropic",
        "openai_api_key": "legacy-openai",
        "openrouter_api_key": "legacy-openrouter",
        "connect_timeout": 5.0,
        "read_timeout": 20.0,
        "total_timeout": 30.0,
        "max_retries": 2,
        "history_limit": 20,
    }


# --- legacy behavior unchanged ----------------------------------------------------


def test_no_profiles_legacy_resolution_unchanged():
    section = _legacy_section()

    profiles = list_llm_profiles(section)

    assert [profile["name"] for profile in profiles] == [DEFAULT_PROFILE_NAME]
    assert profiles[0]["provider"] == "openai"
    assert profiles[0]["model"] == "gpt-4o-mini"

    resolved = resolve_llm_profile(section, DEFAULT_PROFILE_NAME)
    assert resolved["provider"] == "openai"
    assert resolved["model"] == "gpt-4o-mini"
    assert resolved["anthropic_api_key"] == "legacy-anthropic"
    assert resolved["openai_api_key"] == "legacy-openai"
    assert resolved["openrouter_api_key"] == "legacy-openrouter"


def test_empty_section_defaults_to_ollama_defaults():
    resolved = resolve_llm_profile({}, None)

    assert resolved["provider"] == "ollama"
    assert resolved["model"] == PROVIDER_DEFAULT_MODELS["ollama"]
    assert resolved["endpoint"] == PROVIDER_DEFAULT_ENDPOINTS["ollama"]


# --- profile listing ---------------------------------------------------------------


def test_list_profiles_returns_definitions():
    section = _legacy_section()
    section["profiles"] = [
        {
            "name": "work",
            "provider": "anthropic",
            "model": "claude-sonnet-4-20250514",
            "endpoint": "https://proxy.example/v1/messages",
            "api_key": "work-key",
        },
        {"name": "free", "provider": "openrouter"},
    ]

    profiles = list_llm_profiles(section)

    names = [profile["name"] for profile in profiles]
    assert names == [DEFAULT_PROFILE_NAME, "work", "free"]
    work = profiles[1]
    assert work["provider"] == "anthropic"
    assert work["model"] == "claude-sonnet-4-20250514"
    assert work["endpoint"] == "https://proxy.example/v1/messages"
    assert work["api_key"] == "work-key"
    assert profiles[2]["model"] == ""
    assert profiles[2]["endpoint"] == ""


# --- resolution precedence ---------------------------------------------------------


def test_profile_values_override_legacy_defaults():
    section = _legacy_section()
    section["profiles"] = [
        {
            "name": "work",
            "provider": "anthropic",
            "model": "claude-opus-4-20250514",
            "api_key": "work-key",
        },
    ]

    resolved = resolve_llm_profile(section, "work")

    assert resolved["provider"] == "anthropic"
    assert resolved["model"] == "claude-opus-4-20250514"
    assert resolved["endpoint"] == PROVIDER_DEFAULT_ENDPOINTS["anthropic"]
    assert resolved["anthropic_api_key"] == "work-key"


def test_profile_omitted_fields_inherit_legacy_flat_keys():
    section = _legacy_section()
    section["profiles"] = [{"name": "openai-alias", "provider": "openai"}]

    resolved = resolve_llm_profile(section, "openai-alias")

    assert resolved["provider"] == "openai"
    assert resolved["model"] == "gpt-4o-mini"
    assert resolved["openai_api_key"] == "legacy-openai"
    assert resolved["connect_timeout"] == 5.0
    assert resolved["max_retries"] == 2
    assert resolved["history_limit"] == 20


def test_profile_without_any_model_falls_back_to_provider_default():
    section = {"profiles": [{"name": "local", "provider": "ollama"}]}

    resolved = resolve_llm_profile(section, "local")

    assert resolved["model"] == PROVIDER_DEFAULT_MODELS["ollama"]
    assert resolved["endpoint"] == PROVIDER_DEFAULT_ENDPOINTS["ollama"]


def test_endpoint_passthrough():
    section = {
        "profiles": [
            {
                "name": "proxy",
                "provider": "openrouter",
                "endpoint": "https://gw.internal/openrouter/v1",
            },
        ],
    }

    resolved = resolve_llm_profile(section, "proxy")

    assert resolved["endpoint"] == "https://gw.internal/openrouter/v1"


# --- API keys ----------------------------------------------------------------------


def test_uniform_api_key_maps_to_provider_key(monkeypatch):
    monkeypatch.delenv("ANTHROPIC_API_KEY", raising=False)
    section = {
        "profiles": [{"name": "anthropic", "provider": "anthropic", "api_key": "k2"}],
    }

    resolved = resolve_llm_profile(section, "anthropic")

    assert resolved["anthropic_api_key"] == "k2"
    assert resolved["openai_api_key"] is None


def test_env_var_fallback_still_works(monkeypatch):
    monkeypatch.setenv("ANTHROPIC_API_KEY", "env-anthropic")
    section = {"profiles": [{"name": "anthropic", "provider": "anthropic"}]}

    resolved = resolve_llm_profile(section, "anthropic")

    assert resolved["anthropic_api_key"] == "env-anthropic"


def test_missing_key_stays_none_for_env_fallback(monkeypatch):
    monkeypatch.delenv("OPENAI_API_KEY", raising=False)
    section = {"profiles": [{"name": "openai", "provider": "openai"}]}

    resolved = resolve_llm_profile(section, "openai")

    assert resolved["openai_api_key"] is None


def test_uniform_api_key_wins_over_legacy_provider_key():
    section = {
        "openai_api_key": "legacy-openai",
        "profiles": [{"name": "openai", "provider": "openai", "api_key": "profile-key"}],
    }

    resolved = resolve_llm_profile(section, "openai")

    assert resolved["openai_api_key"] == "profile-key"


# --- validation ---------------------------------------------------------------------


def test_duplicate_profile_names_rejected():
    section = {
        "profiles": [
            {"name": "dup", "provider": "openai"},
            {"name": "dup", "provider": "anthropic"},
        ],
    }

    with pytest.raises(ProviderProfileError, match="dup"):
        validate_llm_profiles(section)


def test_unknown_provider_rejected():
    section = {"profiles": [{"name": "bad", "provider": "gemini"}]}

    with pytest.raises(ProviderProfileError, match="gemini"):
        validate_llm_profiles(section)


def test_empty_name_rejected():
    section = {"profiles": [{"name": "", "provider": "openai"}]}

    with pytest.raises(ProviderProfileError, match="name"):
        validate_llm_profiles(section)


def test_missing_name_rejected():
    section = {"profiles": [{"provider": "openai"}]}

    with pytest.raises(ProviderProfileError, match="name"):
        validate_llm_profiles(section)


def test_non_string_profile_rejected():
    section = {"profiles": ["openai"]}

    with pytest.raises(ProviderProfileError):
        validate_llm_profiles(section)


def test_profiles_not_a_list_rejected():
    section = {"profiles": {"name": "solo", "provider": "openai"}}

    with pytest.raises(ProviderProfileError):
        validate_llm_profiles(section)


def test_default_profile_name_is_reserved():
    section = {
        "profiles": [{"name": DEFAULT_PROFILE_NAME, "provider": "openai"}],
    }

    with pytest.raises(ProviderProfileError, match="default"):
        validate_llm_profiles(section)


def test_unknown_profile_resolution_fails_explicitly():
    with pytest.raises(ProviderProfileError, match="nope"):
        resolve_llm_profile(_legacy_section(), "nope")


# --- config integration -------------------------------------------------------------


def test_default_config_template_documents_profiles():
    parsed = tomllib.loads(DEFAULT_CONFIG_TOML)

    assert "profiles" not in parsed.get("llm", {})
    assert "[[llm.profiles]]" in DEFAULT_CONFIG_TOML


def test_config_with_profiles_loads_and_resolves(tmp_path: Path):
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        '[tts]\nprovider = "qwen3"\n\n'
        "[llm]\n"
        'provider = "ollama"\n'
        "\n"
        "[[llm.profiles]]\n"
        'name = "work"\n'
        'provider = "anthropic"\n'
        'model = "claude-opus-4-20250514"\n'
        'api_key = "work-key"\n'
    )

    config = ZaraConfig(str(config_path))

    resolved = config.get_llm_profile_config("work")
    assert resolved["provider"] == "anthropic"
    assert resolved["model"] == "claude-opus-4-20250514"
    assert resolved["anthropic_api_key"] == "work-key"
    assert [profile["name"] for profile in config.list_llm_profiles()] == [
        DEFAULT_PROFILE_NAME,
        "work",
    ]


def test_config_rejects_invalid_profiles(tmp_path: Path):
    config_path = tmp_path / "config.toml"
    config_path.write_text(
        '[tts]\nprovider = "qwen3"\n\n'
        "[[llm.profiles]]\n"
        'name = "dup"\n'
        'provider = "anthropic"\n'
        "\n"
        "[[llm.profiles]]\n"
        'name = "dup"\n'
        'provider = "openai"\n'
    )

    with pytest.raises(ConfigError, match="dup"):
        ZaraConfig(str(config_path))


def test_every_supported_provider_is_resolvable():
    for provider in SUPPORTED_LLM_PROVIDERS:
        section = {"profiles": [{"name": provider, "provider": provider}]}
        resolved = resolve_llm_profile(section, provider)
        assert resolved["provider"] == provider
        assert resolved["model"]
        assert resolved["endpoint"]
