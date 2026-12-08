from __future__ import annotations

import pytest

from zara.pairing_code import (
    PairingCodeError,
    generate_pairing_code,
    normalize_pairing_code,
    render_pairing_code,
)


def test_pairing_code_normalizes_digits_and_display_groups() -> None:
    assert normalize_pairing_code("123-456") == "123456"
    assert normalize_pairing_code("12 34 56") == "123456"
    assert normalize_pairing_code("123456") == "123456"
    assert render_pairing_code("123456") == "123-456"


@pytest.mark.parametrize(
    "raw",
    [
        "12345",
        "1234567",
        "ABC-DEF",
        "12345a",
        "12_456",
        "１２３４５６",
    ],
)
def test_pairing_code_rejects_wrong_length_letters_punctuation_and_non_ascii(raw: str) -> None:
    with pytest.raises(PairingCodeError):
        normalize_pairing_code(raw)


def test_generated_pairing_code_is_exactly_six_digits() -> None:
    code = generate_pairing_code()
    assert len(code) == 6
    assert code.isdigit()
    assert code.isascii()
    assert render_pairing_code(code).count("-") == 1


def test_generated_pairing_codes_are_uniform_over_the_digit_space(monkeypatch) -> None:
    seen: set[str] = set()

    def fake_choice(sequence):
        assert sequence == "0123456789"
        seen.add(str(len(sequence)))
        return "7"

    monkeypatch.setattr("zara.pairing_code.secrets.choice", fake_choice)
    assert generate_pairing_code() == "777777"
    assert seen == {"10"}
