#!/usr/bin/env bash
set -uo pipefail
rm -rf "/home/unseen/.local/share/Trash/files"/* "/home/unseen/.local/share/Trash/info"/* 2>/dev/null
echo "trash emptied"
echo probe > /home/unseen/git/worktrees/zarathushtra-epic-532/qtest && rm /home/unseen/git/worktrees/zarathushtra-epic-532/qtest && echo "write OK" || echo "write still blocked"
du -sh /home/unseen/.local/share/Trash 2>/dev/null
