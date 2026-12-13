#!/usr/bin/env bash
set -Eeuo pipefail
cd /home/unseen/git/worktrees/zarathushtra-epic-532
for f in rage/*.org; do
  sed -i 's/[ \t]*$//' "$f"
  python3 - "$f" << 'PYEOF'
import sys
p = sys.argv[1]
s = open(p, encoding='utf-8').read()
open(p, 'w', encoding='utf-8').write(s.rstrip('\n') + '\n')
PYEOF
done
sed -i 's/[ \t]*$//' t/test_chat_import_opencode.py
git diff --check forgejo/master...HEAD && echo "WHITESPACE CLEAN" || git diff --check forgejo/master...HEAD | head -5
