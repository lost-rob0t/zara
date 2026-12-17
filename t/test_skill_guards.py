"""Skill-layer guards for network intents (adversarial hardening).

The weather skill performs a real api.weather.gov call, so narrative
payloads ("weather balloons are cool", "forecast says rain tomorrow")
must refuse at the skill layer and let the router delegate to the
conversational agent instead of claiming a weather report.
"""

from __future__ import annotations

import sys

import pytest

from zara.python_skills import python_skills

skill_module = sys.modules["zara.python_skills"]


def test_noaa_weather_refuses_narrative_payloads(monkeypatch):
    monkeypatch.setattr(
        skill_module, "get_noaa_weather",
        lambda: (_ for _ in ()).throw(AssertionError("network call must not happen")),
    )
    with pytest.raises(ValueError):
        python_skills.execute("noaa_weather", ["balloons", "are", "cool"])
    with pytest.raises(ValueError):
        python_skills.execute("noaa_weather", ["says", "rain", "tomorrow"])


def test_noaa_weather_allows_short_commands(monkeypatch):
    monkeypatch.setattr(skill_module, "get_noaa_weather", lambda: "clear skies")
    assert python_skills.execute("noaa_weather", []) == "clear skies"
    assert python_skills.execute("noaa_weather", ["tomorrow"]) == "clear skies"
    assert python_skills.execute("noaa_weather", ["in", "portland"]) == "clear skies"
