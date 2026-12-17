"""LLM provider profiles: named provider definitions under ``[[llm.profiles]]``.

Each profile carries a provider kind, optional model, endpoint, and API key.
The flat ``[llm]`` keys keep working and act as the implicit default profile;
resolution precedence is profile > legacy flat keys > provider defaults, and
API keys fall back to the environment exactly as before profiles existed.
"""

from __future__ import annotations

import os
from typing import Any, Dict, List, Optional

from .llm import (
    PROVIDER_DEFAULT_ENDPOINTS,
    PROVIDER_DEFAULT_MODELS,
    PROVIDER_KEY_ENV,
    SUPPORTED_LLM_PROVIDERS,
)

DEFAULT_PROFILE_NAME = "default"

_PROFILE_STRING_FIELDS = ("model", "endpoint", "api_key")


class ProviderProfileError(RuntimeError):
    """A provider profile definition cannot be used; message is user-facing."""


def validate_llm_profiles(llm_config: Dict[str, Any]) -> None:
    """Validate ``[[llm.profiles]]`` definitions, failing closed with reasons."""
    profiles = llm_config.get("profiles", [])
    if profiles in (None, []):
        return
    if not isinstance(profiles, list):
        raise ProviderProfileError(
            "llm.profiles must be an array of tables: [[llm.profiles]]"
        )
    seen: set[str] = set()
    for index, profile in enumerate(profiles):
        if not isinstance(profile, dict):
            raise ProviderProfileError(
                f"llm.profiles[{index}] must be a table with name and provider"
            )
        name = profile.get("name")
        if not isinstance(name, str) or not name.strip():
            raise ProviderProfileError(
                f"llm.profiles[{index}].name is required and must be a non-empty string"
            )
        if name == DEFAULT_PROFILE_NAME:
            raise ProviderProfileError(
                f"llm profile name {DEFAULT_PROFILE_NAME!r} is reserved for the "
                "flat [llm] settings"
            )
        if name in seen:
            raise ProviderProfileError(
                f"duplicate llm profile name {name!r}; profile names must be unique"
            )
        seen.add(name)
        provider = profile.get("provider")
        if provider not in SUPPORTED_LLM_PROVIDERS:
            raise ProviderProfileError(
                f"llm.profiles[{name!r}].provider {provider!r} is not supported; "
                "choose one of: " + ", ".join(SUPPORTED_LLM_PROVIDERS)
            )
        for field in _PROFILE_STRING_FIELDS:
            value = profile.get(field)
            if value is not None and not isinstance(value, str):
                raise ProviderProfileError(
                    f"llm.profiles[{name!r}].{field} must be a string"
                )


def list_llm_profiles(llm_config: Dict[str, Any]) -> List[Dict[str, Any]]:
    """Return the implicit default profile followed by every named profile."""
    validate_llm_profiles(llm_config)
    profiles: List[Dict[str, Any]] = [_default_profile(llm_config)]
    for profile in llm_config.get("profiles", []) or []:
        profiles.append(
            {
                "name": profile["name"],
                "provider": profile["provider"],
                "model": profile.get("model") or "",
                "endpoint": profile.get("endpoint") or "",
                "api_key": profile.get("api_key") or "",
            }
        )
    return profiles


def resolve_llm_profile(
    llm_config: Dict[str, Any],
    name: Optional[str],
) -> Dict[str, Any]:
    """Resolve one profile to a fully-populated llm config dict.

    ``None`` or the default name resolves the legacy flat ``[llm]`` keys.
    Environment variables backfill API keys that neither the profile nor the
    legacy section defines, so client-side env fallback keeps working.
    """
    validate_llm_profiles(llm_config)
    if name is None or name == DEFAULT_PROFILE_NAME:
        provider = llm_config.get("provider", "ollama")
        model = llm_config.get("model") or None
        endpoint = llm_config.get("endpoint") or None
    else:
        profile = _named_profile(llm_config, name)
        provider = profile["provider"]
        model = profile.get("model") or None
        endpoint = profile.get("endpoint") or None

    resolved = {
        "provider": provider,
        "model": model or PROVIDER_DEFAULT_MODELS.get(provider),
        "endpoint": endpoint or PROVIDER_DEFAULT_ENDPOINTS.get(provider),
        "connect_timeout": float(llm_config.get("connect_timeout", 5.0)),
        "read_timeout": float(llm_config.get("read_timeout", 20.0)),
        "total_timeout": float(llm_config.get("total_timeout", 30.0)),
        "max_retries": int(llm_config.get("max_retries", 2)),
        "history_limit": int(llm_config.get("history_limit", 20)),
    }
    for provider, env_name in PROVIDER_KEY_ENV.items():
        resolved[f"{provider}_api_key"] = _resolve_key(
            llm_config, name, provider, f"{provider}_api_key", env_name
        )
    return resolved


def _named_profile(llm_config: Dict[str, Any], name: str) -> Dict[str, Any]:
    for profile in llm_config.get("profiles", []) or []:
        if profile.get("name") == name:
            return profile
    raise ProviderProfileError(f"no llm profile named {name!r}")


def _default_profile(llm_config: Dict[str, Any]) -> Dict[str, Any]:
    return {
        "name": DEFAULT_PROFILE_NAME,
        "provider": llm_config.get("provider", "ollama"),
        "model": llm_config.get("model") or "",
        "endpoint": llm_config.get("endpoint") or "",
        "api_key": "",
    }


def _resolve_key(
    llm_config: Dict[str, Any],
    profile_name: Optional[str],
    provider: str,
    key_name: str,
    env_name: str,
) -> Optional[str]:
    if profile_name not in (None, DEFAULT_PROFILE_NAME):
        profile = _named_profile(llm_config, profile_name)
        if profile.get("provider") == provider:
            uniform = profile.get("api_key")
            if uniform:
                return uniform
    legacy = llm_config.get(key_name)
    if legacy:
        return str(legacy)
    env_value = os.getenv(env_name)
    return env_value or None


__all__ = [
    "DEFAULT_PROFILE_NAME",
    "ProviderProfileError",
    "list_llm_profiles",
    "resolve_llm_profile",
    "validate_llm_profiles",
]
