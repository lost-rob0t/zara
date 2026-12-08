from __future__ import annotations

import threading

import pytest

from zara.pairing_code import (
    PairingCodeError,
    PairingCodeExpired,
    PairingCodeRegistry,
    generate_pairing_code,
    normalize_pairing_code,
    render_pairing_code,
)


PAIRING_URI = (
    "zara://pair/v1?broker_host=127.0.0.1&broker_port=43210"
    "&endpoint=tcp%3A%2F%2F127.0.0.1%3A17865"
    "&server_key=" + "a" * 40 + "&token=pairing-token&expires=2000"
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


def test_pairing_code_registry_claim_is_single_use_and_group_insensitive(monkeypatch) -> None:
    monkeypatch.setattr("zara.pairing_code.generate_pairing_code", lambda: "123456")
    registry = PairingCodeRegistry()
    lease = registry.issue(PAIRING_URI, ttl_seconds=120, now=1000)

    assert lease.code == "123456"
    assert lease.expires_at == 1120
    assert registry.claim("123-456", now=1001) == PAIRING_URI
    with pytest.raises(PairingCodeError, match="already used"):
        registry.claim("123456", now=1002)


def test_pairing_code_registry_expiry_consumes_the_expired_alias(monkeypatch) -> None:
    monkeypatch.setattr("zara.pairing_code.generate_pairing_code", lambda: "123456")
    registry = PairingCodeRegistry()
    registry.issue(PAIRING_URI, ttl_seconds=15, now=1000)

    with pytest.raises(PairingCodeExpired, match="expired"):
        registry.claim("123-456", now=1015)
    with pytest.raises(PairingCodeError, match="already used"):
        registry.claim("123456", now=1016)


def test_pairing_code_registry_allows_only_one_concurrent_claim(monkeypatch) -> None:
    monkeypatch.setattr("zara.pairing_code.generate_pairing_code", lambda: "123456")
    registry = PairingCodeRegistry()
    registry.issue(PAIRING_URI, ttl_seconds=120, now=1000)
    barrier = threading.Barrier(8)
    outcomes: list[str] = []
    lock = threading.Lock()

    def claim() -> None:
        barrier.wait()
        try:
            outcome = registry.claim("123-456", now=1001)
        except PairingCodeError:
            outcome = "rejected"
        with lock:
            outcomes.append(outcome)

    threads = [threading.Thread(target=claim) for _ in range(8)]
    for thread in threads:
        thread.start()
    for thread in threads:
        thread.join(timeout=2.0)
        assert not thread.is_alive()

    assert outcomes.count(PAIRING_URI) == 1
    assert outcomes.count("rejected") == 7


def test_pairing_code_registry_fails_closed_on_non_pairing_uri_and_bad_ttl() -> None:
    registry = PairingCodeRegistry()
    with pytest.raises(PairingCodeError, match="zara://pair/v1"):
        registry.issue("https://example.invalid/pair", ttl_seconds=120, now=1000)
    with pytest.raises(PairingCodeError, match="lifetime"):
        registry.issue(PAIRING_URI, ttl_seconds=14, now=1000)
    with pytest.raises(PairingCodeError, match="lifetime"):
        registry.issue(PAIRING_URI, ttl_seconds=601, now=1000)
