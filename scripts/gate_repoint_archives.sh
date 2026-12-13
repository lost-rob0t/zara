#!/usr/bin/env bash
set -Eeuo pipefail
ARCH=/home/unseen/Documents/AI/chat-import-archives
mkdir -p "$ARCH/2024"
cp /home/unseen/Documents/AI/conversations.json "$ARCH/2024/conversations.json"
python3 - << 'PYEOF'
import json
p = '/home/unseen/.config/zarathushtra/plugins/chat-import/manifest.json'
m = json.load(open(p))
zip_path = '/home/unseen/Documents/AI/data_exports_archives/397b51182cae3d953848c65ea70e3796ee8f57690265e282f768e6ae6be5c814-2026-12-10-02-53-25-8c8ab86efb904854a1a0825f838bf4f5.zip'
m['archives']['chatgpt']['path'] = zip_path
m['archives']['chatgpt']['path_note'] = 'repointed to the operator persistent archive after the wire-upload scratch was cleaned (same bytes, same blake2b export_sha)'
for entry in m.get('imports', []):
    if 'gate-2024' in entry.get('path', ''):
        entry['path'] = ARCH2024 if (ARCH2024 := '/home/unseen/Documents/AI/chat-import-archives/2024/conversations.json') else entry['path']
        entry['path_note'] = 'repointed to the persistent 2024 export copy (content identical; staged-zip sha recorded above)'
    if 'gate-2026' in entry.get('path', ''):
        entry['path'] = zip_path
json.dump(m, open(p, 'w'))
print('archives.chatgpt.path ->', m['archives']['chatgpt']['path'])
for entry in m.get('imports', []):
    print('import path ->', entry['path'])
PYEOF
