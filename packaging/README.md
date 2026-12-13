# Linux packaging

Linux packages for Zara (issue #585): `.deb` (Debian/Ubuntu), `.rpm`
(Fedora/dnf), Arch `PKGBUILD`, AppImage, and Flatpak. The Android `.apk`
pipeline is separate and out of scope here.

## Artifacts

| Format | Artifact | Installs via |
| --- | --- | --- |
| Debian/Ubuntu | `packaging/dist/zara_<version>_amd64.deb` | `apt-get install ./zara_*.deb` or `dpkg -i` (after `swi-prolog`) |
| Fedora/dnf | `packaging/dist/zara-<version>-1.fc41.x86_64.rpm` | `dnf install ./zara-*.rpm` |
| Arch | `packaging/dist/arch/zara-<version>-1-x86_64.pkg.tar.zst` | `makepkg -i` or `pacman -U` |
| AppImage | `packaging/dist/zara-<version>-x86_64.AppImage` | chmod +x, run directly |
| Flatpak | `packaging/dist/zara-<version>.flatpak` | `flatpak install --user ./zara-*.flatpak` |

All artifacts target **x86_64**, matching the hydra build surface declared
in `flake.nix` (the source-build host has no aarch64 builder).

## Payload layout (every format installs the same tree)

Self-contained payload, as sanctioned by the issue: the zara wheel plus its
full `install_requires` dependency tree and a relocatable
python-build-standalone CPython are vendored, so no per-distro Python
dependency mapping is needed.

```
/opt/zara/            # AppImage: <AppDir>/usr, Flatpak: /app
├── bin/              # one launcher per setup.py console script
├── lib/              # zara package + dependency tree + Prolog KB
│   ├── main.pl, kb/, modules/, contracts/, assets/, browser-addon/, skills/
│   └── zara-<version>.dist-info/
├── python/           # relocatable CPython 3.13 (python-build-standalone)
│   └── share/zarathushtra/   # second copy of the KB for sys.prefix lookup
└── swipl/            # relocatable SWI-Prolog — AppImage and Flatpak only
```

- **deb / rpm / pacman**: depend on the distro SWI-Prolog package
  (`swi-prolog`, Fedora name `pl`) because pyswip needs the system
  `libswipl`; the launcher discovers it via PATH/ldconfig.
- **AppImage / Flatpak**: sandboxed or distro-less targets cannot see a
  system SWI-Prolog, so a relocatable SWI-Prolog tree (binary + shared
  libraries + Prolog home) is bundled under `swipl/` and exported through
  the `LIBSWIPL_PATH` / `SWI_HOME_DIR` environment variables pyswip honors.

The console-script launchers (`bin/zara`, `bin/zara-server`, ...) are
generated from the wheel's `entry_points.txt` by
`packaging/payload/gen-wrappers.py`; deb/rpm/pacman additionally symlink
them into `/usr/bin`.

## Building

Docker is the only host requirement; run from `nix develop` or any shell:

```bash
packaging/build.sh                    # everything
packaging/payload/build-payload.sh    # shared payload (first, once)
packaging/deb/build-deb.sh            # per-format, in build order above
```

Each build script self-executes inside its native distro container
(debian:12, fedora:41, archlinux:base-devel, ubuntu:24.04), so the
packaging toolchain always matches the target distro. Version comes from
`version.properties` (`zara.version`), the same file setup.py consumes.

## Install tests

One fresh container per format, install the real artifact, gate on
`zara --help` exiting 0 with usage output:

```bash
scripts/test-package-deb.sh        # debian:12,  apt/dpkg -i + zara --help
scripts/test-package-rpm.sh        # fedora:41,  dnf install + zara --help
scripts/test-package-arch.sh       # archlinux:base-devel, makepkg -i + pacman -Qi
scripts/test-package-appimage.sh   # ubuntu:24.04, --appimage-extract-and-run
scripts/test-package-flatpak.sh    # ubuntu:24.04, flatpak install --user + flatpak run
```

`t/test_packaging_contract.py` pins the packaging tree, the per-format
docker wiring, the Flatpak config docs, and that no install test is a
no-op. `scripts/test-package-flatpak.sh` needs
`--security-opt seccomp=unconfined` because the container must be allowed
to create user namespaces for Flatpak's bubblewrap sandbox.

## Config locations per packaging format

Zara initializes `config.toml` on first run and keeps mutable state under
XDG directories. Where those resolve depends on the format:

**deb / rpm / Arch / AppImage** (no sandbox):

- `config.toml`: `~/.config/zarathushtra/config.toml`
  (`$XDG_CONFIG_HOME/zarathushtra/config.toml` when set)
- database + Chroma store: `~/.local/share/zarathushtra/`
- Prolog KB: read-only at `/opt/zara/lib/{main.pl,kb,modules}`
  (auto-located by the runtime; the AppImage resolves the same tree
  inside its mount)
- user plugins: `~/.zarathushtra/plugins/` (default `[modules].search_paths`)
- system `swi-prolog` provides `libswipl` (deb/rpm/pacman); the AppImage
  bundles its own under the mount point

**Flatpak** (sandbox `actor.starintel.zara`): the sandbox redirects XDG
base dirs, so user-editable files live under `~/.var/app/`, NOT
`~/.config`:

- `config.toml`:
  `~/.var/app/actor.starintel.zara/config/zarathushtra/config.toml`
- database + Chroma store:
  `~/.var/app/actor.starintel.zara/data/zarathushtra/`
- caches: `~/.var/app/actor.starintel.zara/cache/`
- Prolog KB: bundled read-only inside the sandbox at
  `/app/lib/{main.pl,kb,modules}` — not user-editable
- `[agent].system_prompt` filepath: the sandbox mounts the host home
  (`--filesystem=home`), so prompts under your home directory resolve;
  paths outside `$HOME` do not
- wake-word models and other downloads land under the sandboxed data dir
  above

Tell users to edit the `~/.var/app/actor.starintel.zara/config/...` copy
with `flatpak run --command=sh actor.starintel.zara` or a normal editor on
the host — both see the same file.

## Shared harness

- `packaging/lib/common.sh` — version sourcing, container re-exec, dist
  ownership hand-back
- `packaging/payload/` — payload build, launcher template, generator
- `packaging/swipl-bundle/` — relocatable SWI-Prolog for AppImage/Flatpak
- `packaging/build.sh` — orchestrator for all five formats
- `packaging/dist/` — build outputs (gitignored; never committed)
