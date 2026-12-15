#!/usr/bin/env python3
"""Generate the packaged console-script launchers.

Reads the ``entry_points.txt`` from the zara wheel inside the staged
payload and expands ``packaging/payload/zara-wrapper.sh`` once per console
script into ``<payload>/bin/<name>``. The wheel metadata stays the single
source of truth for the shipped entrypoints, so setup.py changes flow
into every package format without per-format script lists.

Usage: gen-wrappers.py <payload-root> <wrapper-template-path>
"""

import sys
from configparser import ConfigParser
from pathlib import Path


def bootstrap(module: str, function: str) -> str:
    # sys.exit(main()) matches pip console-script semantics; main() often
    # calls sys.exit itself and SystemExit propagates through either way.
    return (
        f'exec "$ZARA_ROOT/python/bin/python3" '
        f"-c 'import sys; from {module} import {function}; "
        f'sys.exit({function}())\' "$@"'
    )


def main() -> int:
    payload = Path(sys.argv[1])
    template_path = Path(sys.argv[2])
    template = template_path.read_text()

    lib = payload / "lib"
    dist_info = sorted(lib.glob("zara-*.dist-info"))[-1]
    entry_points = ConfigParser()
    entry_points.read(dist_info / "entry_points.txt")

    bin_dir = payload / "bin"
    bin_dir.mkdir(exist_ok=True)

    names = []
    for name, target in entry_points["console_scripts"].items():
        module, _, function = target.partition(":")
        wrapper = template.replace(
            "{{BOOTSTRAP}}", bootstrap(module.strip(), function.strip())
        )
        path = bin_dir / name
        path.write_text(wrapper)
        path.chmod(0o755)
        names.append(name)

    print("generated wrappers:", " ".join(sorted(names)))
    return 0


if __name__ == "__main__":
    sys.exit(main())
