#!/usr/bin/env bash
set -Eeuo pipefail
GH=/tmp/opencode/zara-gate-home
mkdir -p "$GH/.config/zarathushtra" "$GH/.zarathushtra" /tmp/opencode/zara-gate-runtime
cp /home/unseen/.config/zarathushtra/config.toml "$GH/.config/zarathushtra/config.toml"
cp /home/unseen/.config/zarathushtra/config.pl "$GH/.config/zarathushtra/config.pl" 2>/dev/null || true
cp -a /home/unseen/.zarathushtra/plugins "$GH/.zarathushtra/plugins"
cp -a /home/unseen/.zarathushtra/modules "$GH/.zarathushtra/modules" 2>/dev/null || true
cp -a /home/unseen/.local/state/zarathushtra/security /tmp/opencode/zara-gate-security
printf '\n[memory]\npersist_directory = "/tmp/opencode/zara-gate-memory"\n' >> "$GH/.config/zarathushtra/config.toml"
echo "--- plugins with chat_import:"
ls "$GH/.zarathushtra/plugins" | grep chat_import
echo "--- gate security:"
ls /tmp/opencode/zara-gate-security
echo "--- memory override:"
tail -2 "$GH/.config/zarathushtra/config.toml"
