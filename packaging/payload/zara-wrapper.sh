#!/bin/sh
# Zara launcher for the packaged runtime.
#
# The payload bundles a relocatable CPython, the zara wheel plus its full
# dependency tree under lib/, and (for self-contained formats like
# AppImage and Flatpak) a relocatable SWI-Prolog under swipl/. The
# dirname-based root keeps the same wrapper working at /opt/zara (deb,
# rpm, pacman), /app (Flatpak), and inside an extracted AppImage.
# gen-wrappers.py expands this template once per console script,
# substituting {{BOOTSTRAP}} with the entry point's import and call.
ZARA_ROOT="$(cd "$(dirname "$0")/.." && pwd -P)"
export PYTHONPATH="$ZARA_ROOT/lib${PYTHONPATH:+:$PYTHONPATH}"
export PYTHONDONTWRITEBYTECODE=1
if [ -d "$ZARA_ROOT/swipl" ]; then
    export SWI_HOME_DIR="$ZARA_ROOT/swipl/home"
    export LIBSWIPL_PATH="$ZARA_ROOT/swipl/lib/libswipl.so"
    export LD_LIBRARY_PATH="$ZARA_ROOT/swipl/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
    export PATH="$ZARA_ROOT/swipl/bin:$PATH"
fi
{{BOOTSTRAP}}
