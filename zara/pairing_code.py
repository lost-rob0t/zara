"""Human-safe short-code bootstrap for Zara pairing.

The short code is only a one-time claim code for a live ``zara://pair/v1``
broker session. It never grants long-term authority; CURVE/ZAP enrollment
remains the trust boundary.

Crypto contract: codes are generated from the ``secrets`` CSPRNG, compared with
``hmac.compare_digest`` (constant time), and short (6 digits) only because the
broker caps wrong attempts — the lockout, not entropy, carries the brute-force
defense.
"""

from __future__ import annotations

import secrets

PAIRING_CODE_LENGTH = 6
PAIRING_CODE_GROUP = 3
PAIRING_CODE_ALPHABET = "0123456789"


class PairingCodeError(ValueError):
    """A human pairing code is malformed, unknown, or already consumed."""


class PairingCodeExpired(PairingCodeError):
    """A previously issued human pairing code has expired."""


def normalize_pairing_code(raw: str) -> str:
    """Return the canonical 6-digit code, accepting display separators."""

    if not isinstance(raw, str):
        raise PairingCodeError("pairing code must be text")

    digits: list[str] = []
    for character in raw:
        if character == "-" or character.isspace():
            continue
        if "0" <= character <= "9":
            digits.append(character)
            continue
        raise PairingCodeError("pairing code must contain digits only")

    canonical = "".join(digits)
    if len(canonical) != PAIRING_CODE_LENGTH:
        raise PairingCodeError("pairing code must contain exactly 6 digits")
    return canonical


def render_pairing_code(raw: str) -> str:
    """Render a canonical code in two three-digit groups (``123-456``)."""

    canonical = normalize_pairing_code(raw)
    return "-".join(
        canonical[index : index + PAIRING_CODE_GROUP]
        for index in range(0, len(canonical), PAIRING_CODE_GROUP)
    )


def generate_pairing_code() -> str:
    """Generate a cryptographically random canonical pairing code."""

    return "".join(secrets.choice(PAIRING_CODE_ALPHABET) for _ in range(PAIRING_CODE_LENGTH))


__all__ = [
    "PAIRING_CODE_ALPHABET",
    "PAIRING_CODE_GROUP",
    "PAIRING_CODE_LENGTH",
    "PairingCodeError",
    "PairingCodeExpired",
    "generate_pairing_code",
    "normalize_pairing_code",
    "render_pairing_code",
]
