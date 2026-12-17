#!/usr/bin/env bash
# Dev-shell hermeticity gate (settings_providers_pages slice 6 finding).
#
# `nix develop` inherits LD_LIBRARY_PATH from the caller's session. A
# desktop-session value containing a foreign alsa-lib (built against a
# different glibc than the shell's own) overrides the flake's RUNPATH-resolved
# alsa when the flake's portaudio is dlopened, breaking every audio import
# (sounddevice / faster_whisper / av) under the otherwise-hermetic shell.
# The flake provides every library the runtime needs, so the shell scrubs
# LD_LIBRARY_PATH; this gate proves both the scrub and a real audio load.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."

nix develop -c bash -c 'test -z "${LD_LIBRARY_PATH:-}"' || {
  echo "FAIL: dev shell inherits LD_LIBRARY_PATH; foreign libs can preempt the flake closure" >&2
  exit 1
}

nix develop -c python -c 'import sounddevice' || {
  echo "FAIL: sounddevice does not load in the dev shell" >&2
  exit 1
}

echo "PASS: dev shell is hermetic (LD_LIBRARY_PATH scrubbed, sounddevice loads)"
