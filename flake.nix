{
  description = "Zarathushtra – Simple voice assistant";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    # Vendored prolog-rlm: the skill bridge (modules/skill_rlm_bridge.pl)
    # loads its tool loader inside Zara's SWI engine so prolog-rlm agents
    # discover and invoke zara skills through rlm's own tool ABI.
    prolog-rlm.url = "github:lost-rob0t/prolog-rlm/eea5e15";
  };

  outputs = { self, nixpkgs, prolog-rlm, ... }:
    let
      supportedSystems = [ "x86_64-linux" "aarch64-linux" ];
      eachSystem = nixpkgs.lib.genAttrs supportedSystems;

      mkSystem = system:
        let
          pkgs = import nixpkgs { inherit system; };

          # Vendored prolog-rlm source tree (skill bridge dependency).
          prologRlmHome = "${prolog-rlm}/prolog";

          # nixpkgs default Python moved to 3.14 in the 2026-08 revision. Zara's
          # tested runtime is 3.13; stay pinned until the full dependency set
          # (faster-whisper, pyswip, LangChain stack) is validated on 3.14.
          python = pkgs.python313;

          # whisper.cpp is the AMD/Radeon STT path. Vulkan avoids tying Zara's
          # local voice acceleration to ROCm GPU support matrices.
          whisperCppVulkan = pkgs.whisper-cpp.override {
            vulkanSupport = true;
          };

          codingRuntime = [ pkgs.pi-coding-agent pkgs.bubblewrap ];

          # nixpkgs now packages sherpa-onnx (1.13.3) matched against its own
          # onnxruntime; the hand-pinned 1.12.37 wheel (ORTools 1.23.2 ABI) is
          # retired with the old nixpkgs revision.

          # Android SDK for the Zara Android client (#171). Nix supplies the
          # toolchain; Gradle/AGP keep Android build semantics. No NDK yet:
          # the Trealla/NDK spike lands with #172 per the #170 bakeoff record.
          #
          # Scoped pkgs instance: the SDK is unfree and its license must be
          # accepted; the main Zara package set stays untouched.
          androidPkgs = import nixpkgs {
            inherit system;
            config = {
              allowUnfree = true;
              android_sdk.accept_license = true;
            };
          };

          androidEnv = androidPkgs.androidenv.composeAndroidPackages {
            cmdLineToolsVersion = "11";
            platformVersions = [ "37" ];
            buildToolsVersions = [ "36.0.0" ];
            includeEmulator = false;
            includeNDK = false;
            includeSources = false;
            includeSystemImages = false;
          };

          # The composite androidenv `androidsdk` attribute is broken in the
          # pinned nixpkgs revision (its cmdline-tools composite fails to
          # evaluate), so the SDK root is assembled from the individually
          # deployed platform-tools/build-tools/platforms packages plus the
          # accepted-license hash files derived from androidenv's repo.json.
          # AGP needs none of cmdline-tools/sdkmanager for assemble/test.
          androidSdk = androidPkgs.runCommand "zara-android-sdk" { } ''
            sdk=$out/libexec/android-sdk
            mkdir -p $sdk/licenses $sdk/build-tools $sdk/platforms

            ln -s ${androidEnv.platform-tools}/libexec/android-sdk/platform-tools $sdk/platform-tools

            ${androidPkgs.lib.concatMapStrings (bt: ''
              for d in ${bt}/libexec/android-sdk/build-tools/*; do
                ln -s "$d" $sdk/build-tools/$(basename $d)
              done
            '') androidEnv."build-tools"}

            ${androidPkgs.lib.concatMapStrings (pl: ''
              for d in ${pl}/libexec/android-sdk/platforms/*; do
                ln -s "$d" $sdk/platforms/$(basename $d)
              done
            '') androidEnv.platforms}

            ${androidPkgs.lib.concatMapStrings (name: ''
              ln -s ${
                androidPkgs.writeText "zara-android-sdk-license-${name}"
                  (androidPkgs.lib.concatStringsSep "\n"
                    (map (t: builtins.hashString "sha1" t)
                      androidEnvRepo.licenses.${name}))
              } $sdk/licenses/${name}
            '') [ "android-sdk-license" ]}

            mkdir -p $out/bin
            for i in ${androidEnv.platform-tools}/bin/*; do
              ln -s $i $out/bin
            done
          '';

          androidEnvRepo = builtins.fromJSON
            (builtins.readFile "${androidPkgs.path}/pkgs/development/mobile/androidenv/repo.json");

          # Full Android fleet toolchain for the hydra-built APK derivation.
          # This mirrors android/flake.nix (CMake + NDK + the pinned trealla
          # source) because the derivation must run the repository gate
          # scripts, which live at the flake root next to android/. The
          # trealla pin is drift-checked by t/test_hydra_distribution_contract.py.
          treallaRevision = "b25ccfb8e485a697bb47f1947d6fb8e0ad4e6aaf";
          androidFullNdkVersion = androidEnvRepo.latest.ndk;

          androidFullEnv = androidPkgs.androidenv.composeAndroidPackages {
            cmdLineToolsVersion = "11";
            platformVersions = [ "37" ];
            buildToolsVersions = [ "36.0.0" ];
            includeCmake = true;
            cmakeVersions = [ "3.22.1" ];
            includeEmulator = false;
            includeNDK = true;
            ndkVersions = [ androidFullNdkVersion ];
            includeSources = false;
            includeSystemImages = false;
          };

          androidFullSdk = androidPkgs.runCommand "zara-android-full-sdk" { } ''
            sdk=$out/libexec/android-sdk
            mkdir -p $sdk/licenses $sdk/build-tools $sdk/platforms $sdk/cmake $sdk/ndk

            ln -s ${androidFullEnv.platform-tools}/libexec/android-sdk/platform-tools $sdk/platform-tools

            ${androidPkgs.lib.concatMapStrings (buildTools: ''
              for directory in ${buildTools}/libexec/android-sdk/build-tools/*; do
                ln -s "$directory" $sdk/build-tools/$(basename "$directory")
              done
            '') androidFullEnv."build-tools"}

            ${androidPkgs.lib.concatMapStrings (platform: ''
              for directory in ${platform}/libexec/android-sdk/platforms/*; do
                ln -s "$directory" $sdk/platforms/$(basename "$directory")
              done
            '') androidFullEnv.platforms}

            ${androidPkgs.lib.concatMapStrings (cmake: ''
              for directory in ${cmake}/libexec/android-sdk/cmake/*; do
                ln -s "$directory" $sdk/cmake/$(basename "$directory")
              done
            '') androidFullEnv.cmake}

            ${androidPkgs.lib.concatMapStrings (ndk: ''
              ln -s ${ndk}/libexec/android-sdk/ndk/${ndk.version} $sdk/ndk/${ndk.version}
            '') androidFullEnv.ndk-bundles}

            ${androidPkgs.lib.concatMapStrings (name: ''
              ln -s ${
                androidPkgs.writeText "zara-android-full-sdk-license-${name}"
                  (androidPkgs.lib.concatStringsSep "\n"
                    (map (text: builtins.hashString "sha1" text)
                      androidEnvRepo.licenses.${name}))
              } $sdk/licenses/${name}
            '') [ "android-sdk-license" ]}

            mkdir -p $out/bin
            for executable in ${androidFullEnv.platform-tools}/bin/*; do
              ln -s "$executable" $out/bin
            done
          '';

          treallaSource = pkgs.fetchFromGitHub {
            owner = "trealla-prolog";
            repo = "trealla";
            rev = treallaRevision;
            hash = "sha256-YgyPP7TTAssdoGINUZCmDs2azHTbxgKA0ZZ9G3df2Cw=";
          };

          # The complete signed Android APK fleet, built by the StarIntel
          # Hydra control plane (and reproducibly anywhere the update key is
          # provisioned). Runs the full repository Android gate: pair/QR,
          # semantic parity, native trealla, compile/assemble phases, JVM
          # suite, live stock-server interop and recovery fixtures, signer,
          # installability, secret-scan, and permission checks.
          #
          # The build is impure on purpose: gradle resolves AGP dependencies
          # from Google/Maven Central and reads the update-compatible
          # signing keystore from the host secret path. The keystore is
          # consumed in place and never enters the store or the output;
          # without it the signer gate fails loudly instead of silently
          # re-keying the fleet. Hydra builds must run on a host where the
          # queue runner is a trusted nix user so __noChroot is honored.
          zara-android-apks = androidPkgs.stdenv.mkDerivation {
            pname = "zara-android-apks";
            version = "unstable-${self.shortRev or "dirty"}";

            src = ./.;
            __noChroot = true;

            nativeBuildInputs = [
              androidFullSdk
              pkgs.jdk21
              pkgs.gradle_9
              pkgs.gnumake
              pkgs.gcc
              pkgs.python3
              pythonLibs
              pkgs.swi-prolog
              pkgs.mpv
              pkgs.ffmpeg-full
              pkgs.git
            ];

            env = {
              ANDROID_HOME = "${androidFullSdk}/libexec/android-sdk";
              ANDROID_SDK_ROOT = "${androidFullSdk}/libexec/android-sdk";
              ANDROID_NDK_ROOT = "${androidFullSdk}/libexec/android-sdk/ndk/${androidFullNdkVersion}";
              JAVA_HOME = "${pkgs.jdk21.home}";
              ZARA_ANDROID_NDK_VERSION = androidFullNdkVersion;
              ZARA_TREALLA_SOURCE_DIR = "${treallaSource}";
              ZARA_ANDROID_PYTHON = "${pythonLibs}/bin/python";
              # Signing identity consumed in place from a deploy-installed
              # build-accessible host secret; see hydra-package-mirror
              # docs. The shared secrets directory stays closed to nixbld,
              # so the keystore lives in its own dir. The single release
              # key signs BOTH fleets — stable/F-Droid under canonical ids
              # and the rolling .debug-suffixed fleet that installs
              # side-by-side as "Zara Debug" (#639 unified the #566 split).
              ZARA_ANDROID_RELEASE_KEYSTORE = "/var/lib/zara-android/zara-android-release.keystore";
              # ZARA_FLEET_ID_SUFFIX is deliberately NOT set derivation-wide:
              # defaultConfig applies the suffix to every build type, so a
              # global export would suffix the release fleet too. The rolling
              # block in scripts/test-android.sh exports it for the debug
              # builds, and the installPhase passes it to the dist assembly.
              ZARA_SOURCE_SHA = self.rev or self.dirtyRev or "0000000000000000000000000000000000000000";
            };

            preBuild = ''
              export HOME=$TMPDIR/home
              mkdir -p "$HOME"
              export GRADLE_USER_HOME=$TMPDIR/gradle-home
              export ANDROID_USER_HOME=$TMPDIR/android-user-home
              # The release keystore password arrives through the host
              # secret env file (never the Nix store); export it for the
              # release-fleet assembly phases. Missing file → the release
              # signing config is not created and the dist assembly fails
              # closed at its signer pin.
              if [[ -f /var/lib/zara-android/zara-android-release.env ]]; then
                set -a
                . /var/lib/zara-android/zara-android-release.env
                set +a
              fi
              # AGP downloads its own aapt2 binary from Maven, which cannot
              # start on NixOS (no dynamic loader at the FHS path). Point the
              # build at the nix-provisioned build-tools aapt2 instead.
              mkdir -p "$GRADLE_USER_HOME"
              cat >> "$GRADLE_USER_HOME/gradle.properties" <<AAPT2_OVERRIDE
android.aapt2FromMavenOverride=$ANDROID_HOME/build-tools/36.0.0/aapt2
AAPT2_OVERRIDE
            '';

            buildPhase = ''
              runHook preBuild
              # The suffix travels INTO the gate so its rolling block runs,
              # and the gate's release-fleet section strips it per
              # invocation (env -u) so the release builds stay canonical.
              ZARA_FLEET_ID_SUFFIX=.debug bash scripts/test-android.sh
              runHook postBuild
            '';

            installPhase = ''
              runHook preInstall
              ZARA_FLEET_ID_SUFFIX=.debug DIST_OUT=$out bash scripts/build-android-apks.sh
              runHook postInstall
            '';
          };

          # Build pyswip from GitHub (use the same python toolchain everywhere)
          pyswip = python.pkgs.buildPythonPackage rec {
            pname = "pyswip";
            version = "0.3.1";
            format = "pyproject";

            src = pkgs.fetchFromGitHub {
              owner = "yuce";
              repo = "pyswip";
              rev = "v${version}";
              sha256 = "sha256-WmePtJ7MnGIyfQ6O3TaWGADkvRSyPLFbj2C8nbOLM3k=";
            };

            nativeBuildInputs = [
              python.pkgs.setuptools
              python.pkgs.wheel
            ];

            buildInputs = [ pkgs.swi-prolog ];

            doCheck = false;

            meta = {
              description = "PySwip is a Python-SWI-Prolog bridge";
              homepage = "https://github.com/yuce/pyswip";
            };
          };

          # Official MCP Python SDK v2. Hand-packaged so the SDK's dependency
          # set stays independent of nixpkgs churn in the httpx/httpcore
          # namespace; revisit if nixpkgs ships MCP v2 natively.
          httpcore2V2 = python.pkgs.buildPythonPackage rec {
            pname = "httpcore2";
            version = "2.9.1";
            format = "wheel";
            src = pkgs.fetchPypi {
              inherit pname version format;
              dist = "py3";
              python = "py3";
              hash = "sha256-YYJHI3noVf5CISRqK7fs7eQDvGHGeYBirheH0FHM3iY=";
            };
            dependencies = [
              python.pkgs.h11
              python.pkgs.truststore
              python.pkgs.anyio
            ];
            pythonImportsCheck = [ "httpcore2" ];
            doCheck = false;
          };

          httpx2V2 = python.pkgs.buildPythonPackage rec {
            pname = "httpx2";
            version = "2.9.1";
            format = "wheel";
            src = pkgs.fetchPypi {
              inherit pname version format;
              dist = "py3";
              python = "py3";
              hash = "sha256-GCD+FKmrEQe/7/OSWZh0KUULBw7A/zjMh+sNjJf9xxo=";
            };
            dependencies = [
              python.pkgs.anyio
              python.pkgs.certifi
              httpcore2V2
              python.pkgs.idna
            ];
            pythonImportsCheck = [ "httpx2" ];
            doCheck = false;
          };

          mcpTypesV2 = python.pkgs.buildPythonPackage rec {
            pname = "mcp-types";
            version = "2.0.0";
            format = "wheel";
            src = pkgs.fetchPypi {
              pname = "mcp_types";
              inherit version format;
              dist = "py3";
              python = "py3";
              hash = "sha256-ay3nl8onl/Vot5Up4bJZSONN5RG8wL2C/vEDmm0bjrA=";
            };
            dependencies = [
              python.pkgs.pydantic
              python.pkgs.typing-extensions
            ];
            pythonImportsCheck = [ "mcp_types" ];
            doCheck = false;
          };

          mcpV2 = python.pkgs.buildPythonPackage rec {
            pname = "mcp";
            version = "2.0.0";
            format = "wheel";
            src = pkgs.fetchPypi {
              inherit pname version format;
              dist = "py3";
              python = "py3";
              hash = "sha256-HLTHXS0se4wddWNV5dgqOfKCLMfxPiKiBR18o1kjSdY=";
            };
            dependencies = [
              python.pkgs.anyio
              httpx2V2
              python.pkgs.jsonschema
              mcpTypesV2
              python.pkgs.opentelemetry-api
              python.pkgs.pydantic
              python.pkgs.pyjwt
              python.pkgs.cryptography
              python.pkgs.python-multipart
              python.pkgs.sse-starlette
              python.pkgs.starlette
              python.pkgs.typing-extensions
              python.pkgs.typing-inspection
              python.pkgs.uvicorn
            ];
            pythonImportsCheck = [ "mcp" ];
            doCheck = false;
          };

          pythonLibs = python.withPackages (p: [
            p.sounddevice
            p.numpy
            p.pynput
            p.faster-whisper
            p.openai-whisper
            p.sherpa-onnx
            p.aiohttp
            p.soundfile
            p.pyyaml
            p.pydantic
            p.httpx
            mcpV2
            p.tomli  # TOML parsing for config system
            p.orgparse
            pyswip
            # LangChain + LangGraph for agent system
            p.langchain
            p.langchain-core
            p.langchain-community
            p.langgraph
            p.langchain-anthropic
            p.anthropic
            p.langchain-openai
            p.openai
            p.langchain-ollama
            p.ollama
            # TTS providers
            p.elevenlabs
            p.edge-tts
            # Memory
            p.chromadb
            p.sentence-transformers
            # Actor framework for real-time turn coordinator
            p.pykka
            # Streaming VAD (Silero VAD via GGML C extension)
            p.pysilero-vad
            # Desktop pet overlay (PySide6/Qt6)
            p.pyside6
            # Pillow for WebP->PNG conversion at pet import time (Qt's nixpkgs
            # build lacks the WebP image plugin)
            p.pillow
            # QR codes for the desktop "Pair Remote device" surface
            p.qrcode
            # ZeroMQ for cross-process pet event streaming (wake -> pet overlay)
            p.pyzmq
            # Testing
            p.pytest
            p.pytest-cov
            p.pytest-asyncio
            # Packaging metadata sanity checks
            p.setuptools
            p.wheel
          ]);

          # Shared derivation builder for the Zara runtime packages.
          mkZaraPackage = { pname, binaryName ? pname, addFlags, withProlog ? true, extraPath ? [ ], }:
            pkgs.stdenv.mkDerivation {
              inherit pname;
              version = "1.0";
              src = ./.;

              nativeBuildInputs = [ pkgs.makeWrapper ];

              installPhase = ''
                mkdir -p $out/bin
                mkdir -p $out/lib/python
                ${if withProlog then "mkdir -p $out/share/zarathushtra" else ""}

                # Copy the zara Python module
                cp -r $src/zara $out/lib/python/
                # Bytecode caches embed source mtimes, so the per-package
                # copies differ and collide in the combined buildEnv.
                find $out/lib/python -type d -name '__pycache__' -exec rm -rf {} +
                mkdir -p $out/share/zarathushtra
                cp -r $src/skills $out/share/zarathushtra/

                ${if withProlog then ''
                  # Copy canonical runtime resources with structure intact.
                  cp $src/*.pl $out/share/zarathushtra/ 2>/dev/null || true
                  cp -r $src/kb $out/share/zarathushtra/
                  cp -r $src/modules $out/share/zarathushtra/
                  cp -r $src/contracts $out/share/zarathushtra/
                  cp -r $src/assets $out/share/zarathushtra/
                  cp -r $src/browser-addon $out/share/zarathushtra/
                '' else ""}

                # Create wrapper with correct Python interpreter and environment
                makeWrapper ${pythonLibs}/bin/python3 $out/bin/${binaryName} \
                  --add-flags "${addFlags}" \
                  --prefix PATH : ${pkgs.lib.makeBinPath ([ pkgs.swi-prolog pkgs.mpv ] ++ extraPath)} \
                  --set PYTHONPATH $out/lib/python${if withProlog then ":$out/share/zarathushtra" else ""}:${pythonLibs}/${python.sitePackages} \
                  --set LD_LIBRARY_PATH ${pkgs.lib.makeLibraryPath [ pkgs.libsndfile pkgs.portaudio ]} \
                  ${if withProlog then "--set SWI_HOME_DIR ${pkgs.swi-prolog}/lib/swipl" else ""} \
                  --run "${if withProlog then "cd $out/share/zarathushtra" else ""}"
              '';
            };

          zara-cli = mkZaraPackage {
            pname = "zara-cli";
            binaryName = "zara";
            addFlags = "-m zara";
            extraPath = codingRuntime ++ [ pkgs.xdotool pkgs.pulseaudio pkgs.ffmpeg-full whisperCppVulkan ];
          };

          zara-server = mkZaraPackage {
            pname = "zara-server";
            binaryName = "zara-server";
            addFlags = "-m zara.server";
            extraPath = codingRuntime ++ [ pkgs.xdotool pkgs.pulseaudio pkgs.ffmpeg-full whisperCppVulkan ];
          };

          zara-desktop = mkZaraPackage {
            pname = "zara-desktop";
            addFlags = "-m zara.desktop.app";
            extraPath = codingRuntime ++ [ pkgs.xdotool pkgs.pulseaudio pkgs.ffmpeg-full whisperCppVulkan ];
          };

          zara-wake = mkZaraPackage {
            pname = "zara-wake";
            addFlags = "-m zara --wake";
            extraPath = codingRuntime ++ [ pkgs.xdotool pkgs.pulseaudio pkgs.ffmpeg-full whisperCppVulkan ];
          };

          zara-dictate = mkZaraPackage {
            pname = "zara-dictate";
            addFlags = "-m zara --dictate";
            withProlog = false;
            extraPath = [ pkgs.xdotool whisperCppVulkan ];
          };

          # zara-prolog keeps the historical layout: Python wrapper that points
          # at the bundled Prolog share for console mode.
          zara-prolog = pkgs.stdenv.mkDerivation {
            pname = "zara-prolog";
            version = "1.0";
            src = ./.;

            buildInputs = [ pkgs.swi-prolog pkgs.makeWrapper ];

            installPhase = ''
              mkdir -p $out/share/zarathushtra
              mkdir -p $out/bin

              # Copy canonical runtime resources with structure intact.
              cp $src/*.pl $out/share/zarathushtra/ 2>/dev/null || true
              cp -r $src/kb $out/share/zarathushtra/
              cp -r $src/modules $out/share/zarathushtra/
              cp -r $src/contracts $out/share/zarathushtra/
              cp -r $src/scripts $out/share/zarathushtra/
              cp -r $src/zara $out/share/zarathushtra/
              cp -r $src/skills $out/share/zarathushtra/
              cp -r $src/assets $out/share/zarathushtra/
              cp -r $src/browser-addon $out/share/zarathushtra/

              # zara-console (Python wrapper)
              makeWrapper ${pythonLibs}/bin/python3 $out/bin/zara-console \
                --add-flags "-m zara --console" \
                --prefix PATH : ${pkgs.lib.makeBinPath [ pkgs.swi-prolog pkgs.mpv ]} \
                --set PYTHONPATH $out/share/zarathushtra:${pythonLibs}/${python.sitePackages} \
                --set SWI_HOME_DIR ${pkgs.swi-prolog}/lib/swipl \
                --run "cd $out/share/zarathushtra"
            '';
          };

          zarathushtra = pkgs.buildEnv {
            name = "zarathushtra-full";
            # Every package ships the same zara module tree; collision
            # detection on bytecode caches must not fail the environment.
            ignoreCollisions = true;
            paths = [ zara-cli zara-server zara-desktop zara-prolog zara-wake zara-dictate ];
          };

          # Development wrappers intentionally execute the working checkout,
          # not the immutable package copy in the Nix store.
          zara-dev = pkgs.writeShellScriptBin "zara" ''
            export PYTHONPATH="$PWD''${PYTHONPATH:+:$PYTHONPATH}"
            exec ${pythonLibs}/bin/python -m zara "$@"
          '';

          zara-desktop-dev = pkgs.writeShellScriptBin "zara-desktop" ''
            export PYTHONPATH="$PWD''${PYTHONPATH:+:$PYTHONPATH}"
            exec ${pythonLibs}/bin/python -m zara.desktop.app "$@"
          '';

          # The Python test suite as flake checks, sharded exactly like the
          # ci.yml matrix. Under max-jobs = auto (see
          # scripts/install-nix-portable.sh) nightly run 665 built ten
          # derivations concurrently inside the git-server runner's
          # 2 GiB job container (run 425 measurement) and OOM-killed the
          # fattest builder - the whole suite in one process - at 59%.
          # The monolithic process fits solo (run 665's deep-regression
          # passed both hash seeds; ~1.7 GiB peak measured locally) but
          # leaves no headroom for even one concurrent builder, while
          # every six-way shard passed the same day (run 670). The
          # partition mirrors scripts/pytest-shard.py: every
          # t/test_*.py, sorted, round-robin over six shards, so the
          # shards exactly partition the suite. ci.yml consumes the same
          # partition through the script; the nightly flake check
          # consumes these checks with --max-jobs 1 so only one
          # shard-grade builder runs at a time
          # (t/test_nightly_flake_gate_memory_contract.py pins both
          # sides and the partition equivalence).
          pytestShardCount = 6;
          suiteTestFiles = builtins.sort builtins.lessThan (
            builtins.filter
              (name:
                pkgs.lib.hasPrefix "test_" name
                && pkgs.lib.hasSuffix ".py" name)
              (builtins.attrNames (builtins.readDir ./t))
          );
          pytestShardFiles = index:
            map (builtins.elemAt suiteTestFiles)
              (builtins.filter (position:
                pkgs.lib.mod position pytestShardCount == index)
                (pkgs.lib.range 0 (builtins.length suiteTestFiles - 1)));
          mkPytestShardCheck = index:
            let
              shardFiles = map (f: "t/${f}") (pytestShardFiles index);
            in
              {
                name = "pytest-${toString index}";
                value = pkgs.runCommand "zara-check-pytest-${toString index}"
                  {
                    nativeBuildInputs = [ pythonLibs pkgs.swi-prolog pkgs.makeWrapper pkgs.cacert pkgs.bash pkgs.git ];
                    src = ./.;
                    # Skill bridge: the vendored prolog-rlm tree is a check
                    # dependency (tests assert the bridge is active here and
                    # dormant outside the flake).
                    PROLOG_RLM_HOME = prologRlmHome;
                    # The shard's exact partition, evaluable without a
                    # build: nix eval .#checks.<system>."pytest-<i>".PYTEST_FILES
                    PYTEST_FILES = pkgs.lib.concatStringsSep " " shardFiles;
                  }
                  ''
                    export HOME=$(mktemp -d)
                    export XDG_CONFIG_HOME=$HOME/.config
                    export XDG_RUNTIME_DIR=$(mktemp -d)
                    export ZARA_DICTATION_PIDFILE=$XDG_RUNTIME_DIR/zara_dictation.pid
                    export ZARA_DICTATION_LOGFILE=$XDG_RUNTIME_DIR/zara_dictation.log
                    export SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt
                    export NIX_SSL_CERT_FILE=$SSL_CERT_FILE
                    export LANG=C.UTF-8
                    export LC_ALL=C.UTF-8
                    cp -r $src $out-src
                    chmod -R u+w $out-src
                    cd $out-src
                    export PYTHONPATH="$out-src''${PYTHONPATH:+:$PYTHONPATH}"
                    # MCP is an installed runtime contract, not an optional
                    # skipped test dependency. Prove v2 is present before
                    # running the shard.
                    ${pythonLibs}/bin/python -c 'import importlib.metadata as m; import mcp; assert int(m.version("mcp").split(".", 1)[0]) >= 2'
                    ${pythonLibs}/bin/python -m pytest -q -o faulthandler_timeout=300 $PYTEST_FILES
                    touch $out
                  '';
              };
          pytestShardChecks = builtins.listToAttrs
            (map mkPytestShardCheck
              (pkgs.lib.range 0 (pytestShardCount - 1)));

          checks = {

            # Compile every Python module to catch syntax errors. The source
            # tree is read-only in the Nix store, so copy it to a writable
            # location first so ``compileall`` can write ``__pycache__``.
            syntax = pkgs.runCommand "zara-check-syntax"
              {
                nativeBuildInputs = [ pythonLibs ];
                src = ./.;
              }
              ''
                cp -r $src $out-src
                chmod -R u+w $out-src
                cd $out-src
                ${pythonLibs}/bin/python -m compileall -q zara scripts
                touch $out
              '';

            # Formally prove the hard AGENTIC-15 fleet invariants and their
            # negative fixtures. This is intentionally part of nix flake check so
            # the existing required CI path cannot skip the proof.
            agentic-verify = pkgs.runCommand "zara-check-agentic-verify"
              {
                nativeBuildInputs = [ pkgs.swi-prolog ];
                src = ./.;
              }
              ''
                cd $src
                export HOME=$(mktemp -d)
                export XDG_CONFIG_HOME=$HOME/.config
                swipl -q \
                  -s verification/agentic_fleet_verify.pl \
                  -g "(agentic_fleet_verify:verify -> halt(0); halt(1))" \
                  -t "halt(1)"
                swipl -q \
                  -s t/agentic_fleet_verify.pl \
                  -g "(run_tests -> halt(0); halt(1))" \
                  -t "halt(1)"
                touch $out
              '';

            # Ensure main.pl and its module graph load cleanly in SWI-Prolog.
            # An isolated HOME prevents the user's local config from masking
            # load failures (or causing spurious ones) during the check.
            prolog-load = pkgs.runCommand "zara-check-prolog-load"
              {
                nativeBuildInputs = [ pkgs.swi-prolog ];
                src = ./.;
              }
              ''
                cd $src
                export HOME=$(mktemp -d)
                export XDG_CONFIG_HOME=$HOME/.config
                swipl -q -g "consult('main.pl'), halt" -t "halt(1)"
                touch $out
              '';

            # Enforce deterministic fixture latency budgets and retain the
            # JSONL/percentile report as the check output.
            latency = pkgs.runCommand "zara-check-latency"
              {
                nativeBuildInputs = [ pythonLibs pkgs.swi-prolog ];
                src = ./.;
              }
              ''
                export HOME=$(mktemp -d)
                export XDG_CONFIG_HOME=$HOME/.config
                export XDG_RUNTIME_DIR=$(mktemp -d)
                export SWI_HOME_DIR=${pkgs.swi-prolog}/lib/swipl
                cp -r $src $out-src
                chmod -R u+w $out-src
                cd $out-src
                export PYTHONPATH="$out-src''${PYTHONPATH:+:$PYTHONPATH}"
                export ARTIFACT_DIR=$out
                bash scripts/test-latency-metrics.sh
              '';

            # Exercise the installed Nix wrappers with isolated HOME and
            # mocked hardware so the package layout is verified end-to-end.
            wrappers = pkgs.runCommand "zara-check-wrappers"
              {
                nativeBuildInputs = [ zara-cli zara-server zara-desktop zara-wake zara-dictate zara-prolog pkgs.bash ];
                src = ./.;
              }
              ''
                export HOME=$(mktemp -d)
                export XDG_CONFIG_HOME=$HOME/.config
                export XDG_RUNTIME_DIR=$(mktemp -d)
                export ZARA_DICTATION_PIDFILE=$XDG_RUNTIME_DIR/zara_dictation.pid
                export ZARA_DICTATION_LOGFILE=$XDG_RUNTIME_DIR/zara_dictation.log
                # zara with no args prints help and exits 1 — that proves the
                # wrapper, Python interpreter, and zara package all resolve.
                set +e
                zara >$HOME/cli.out 2>&1
                cli_rc=$?
                zara --help >$HOME/cli-help.out 2>&1
                zara-server --help >$HOME/server.out 2>&1
                zara-wake --help >$HOME/wake.out 2>&1 || true
                zara-console --help >$HOME/console.out 2>&1 || true
                zara-dictate --help >$HOME/dictate.out 2>&1 || true
                set -e
                test "$cli_rc" -eq 1
                grep -q "Zarathustra Voice Assistant" $HOME/cli.out
                grep -q -- "--desktop" $HOME/cli-help.out
                grep -q "Long-lived Zara assistant service" $HOME/server.out
                grep -q "usage:" $HOME/wake.out
                grep -q "usage:" $HOME/console.out
                grep -q "usage:" $HOME/dictate.out
                command -v zara-desktop >/dev/null
                test -x "$(command -v zara-desktop)"
                grep -q ${pkgs.pi-coding-agent}/bin ${zara-cli}/bin/zara
                grep -q ${pkgs.pi-coding-agent}/bin ${zara-server}/bin/zara-server
                grep -q ${pkgs.pi-coding-agent}/bin ${zara-desktop}/bin/zara-desktop
                grep -q ${pkgs.bubblewrap}/bin ${zara-cli}/bin/zara
                grep -q ${pkgs.bubblewrap}/bin ${zara-server}/bin/zara-server
                grep -q ${pkgs.bubblewrap}/bin ${zara-desktop}/bin/zara-desktop
                # The Nix packages are an authoritative install surface: prove
                # the complete canonical contract tree survives installation.
                diff -r $src/contracts ${zara-cli}/share/zarathushtra/contracts
                diff -r $src/contracts ${zara-prolog}/share/zarathushtra/contracts
                diff -r $src/skills ${zara-cli}/share/zarathushtra/skills
                diff -r $src/skills ${zara-prolog}/share/zarathushtra/skills
                touch $out
              '';
          };
        in
        {
          packages = {
            zara-cli = zara-cli;
            zara-server = zara-server;
            zara-desktop = zara-desktop;
            zara-prolog = zara-prolog;
            zara-wake = zara-wake;
            zara-dictate = zara-dictate;
            zarathushtra = zarathushtra;
            zara-android-apks = zara-android-apks;
            default = zarathushtra;
          };

          apps = {
            zara = {
              type = "app";
              program = "${zara-cli}/bin/zara";
            };
            zara-server = {
              type = "app";
              program = "${zara-server}/bin/zara-server";
            };
            zara-desktop = {
              type = "app";
              program = "${zara-desktop}/bin/zara-desktop";
            };
            zara-wake = {
              type = "app";
              program = "${zara-wake}/bin/zara-wake";
            };
            zara-console = {
              type = "app";
              program = "${zara-prolog}/bin/zara-console";
            };
            zara-dictate = {
              type = "app";
              program = "${zara-dictate}/bin/zara-dictate";
            };
            default = {
              type = "app";
              program = "${zara-cli}/bin/zara";
            };
          };

          devShells.default = pkgs.mkShell {
            name = "zarathushtra-dev-shell";

            # Skill bridge: rlm tool loader home for modules/skill_rlm_bridge.pl.
            PROLOG_RLM_HOME = prologRlmHome;

            buildInputs = [
              pythonLibs
              zara-dev
              zara-desktop-dev
              whisperCppVulkan
              pkgs.xdotool
              pkgs.ffmpeg-full  # Includes ffplay for streaming audio
              pkgs.mpv  # Alternative for streaming audio playback
              pkgs.portaudio
              pkgs.swi-prolog
              pkgs.pulseaudio
              pkgs.pi-coding-agent
              pkgs.bubblewrap
            ];

            shellHook = ''
              # Hermetic audio loading: `nix develop` inherits LD_LIBRARY_PATH
              # from the caller's session, and a foreign alsa-lib there (e.g. a
              # desktop session's build against a different glibc) preempts the
              # shell's own RUNPATH-resolved alsa when the flake's portaudio is
              # dlopened — every sounddevice/faster_whisper import then fails
              # with a GLIBC version error. The flake closure provides every
              # library the runtime needs, so scrub the inherited value.
              # Gate: scripts/test-devshell-hermetic.sh
              unset LD_LIBRARY_PATH
              export PYTHONPATH="$PWD''${PYTHONPATH:+:$PYTHONPATH}"
              echo "Python + Whisper + whisper.cpp/Vulkan + SWI-Prolog + LangChain + MCP v2 ready"
              echo ""
              echo "Commands:"
              echo "  zara-desktop                   # Native desktop / Quick Copilot"
              echo "  zara --desktop                 # Same canonical desktop entry point"
              echo "  zara-server                    # Long-lived Zara service"
              echo "  zara --wake                    # Wake listener"
              echo "  zara --wake --device amd  # AMD/Vulkan STT (auto-routed to whisper.cpp)"
              echo "  zara --console                 # Console mode"
              echo "  zara --dictate                 # Dictation mode"
              echo "  zara --agent                   # Direct agent conversation"
              echo "  zara mcp status               # Inspect MCP connections"
              echo ""
              echo "Build system:"
              echo "  nix build .#zara-desktop      # Build native desktop package"
              echo "  nix build .#zara-server       # Build service package"
              echo "  nix run .#zara-desktop        # Run native desktop / Quick Copilot"
              echo "  nix run .#zara-server         # Run long-lived Zara service"
              echo "  nix build                     # Build all packages"
              echo "  nix run                       # Run default CLI (prints help with no args)"
              echo "  nix run .#zara-wake           # Run wake listener"
              echo "  nix flake check               # Run all checks (pytest, scripts, syntax, prolog load)"
            '';
          };

          devShells.android = pkgs.mkShell {
            name = "zara-android-dev-shell";

            packages = [
              pkgs.jdk21
              pkgs.gradle_9
              androidSdk
            ];

            shellHook = ''
              export ANDROID_HOME=${androidSdk}/libexec/android-sdk
              export ANDROID_SDK_ROOT=$ANDROID_HOME
              export JAVA_HOME=${pkgs.jdk21.home}
              echo "Zara Android toolchain ready: Gradle 9 + JDK 21 + SDK (API 37)"
              echo "  nix develop .#android -c bash scripts/test-android.sh"
            '';
          };

          checks = checks // pytestShardChecks;
        };

      perSystemOutputs = eachSystem mkSystem;

      # The hydra build surface consumed by the StarIntel control plane.
      # Only x86_64-linux is declared: the source-build host has no aarch64
      # builder, and a silently queued aarch64 fleet would stay unbuilt
      # forever. The pytest shard checks are excluded: they run the
      # network-bound test suite, which the hydra build sandbox cannot
      # serve (CI owns that gate inside nix develop). The android APK
      # fleet derivation carries the update-key secret path and gradle
      # network access (__noChroot), so it builds only on hosts where the
      # hydra queue runner is a trusted nix user and the daemon sandbox is
      # relaxed.
      hydraJobs = {
        "x86_64-linux" = {
          packages = removeAttrs perSystemOutputs."x86_64-linux".packages [ "default" ];
          checks = removeAttrs perSystemOutputs."x86_64-linux".checks [ "pytest-0" "pytest-1" "pytest-2" "pytest-3" "pytest-4" "pytest-5" ];
          android-apks = perSystemOutputs."x86_64-linux".packages.zara-android-apks;
        };
      };
    in
    {
      packages = nixpkgs.lib.mapAttrs (_: v: v.packages) perSystemOutputs;
      apps = nixpkgs.lib.mapAttrs (_: v: v.apps) perSystemOutputs;
      devShells = nixpkgs.lib.mapAttrs (_: v: v.devShells) perSystemOutputs;
      checks = nixpkgs.lib.mapAttrs (_: v: v.checks) perSystemOutputs;
      hydraJobs = hydraJobs;

      flakeouts = eachSystem (system: {
        packages = builtins.attrNames self.packages.${system};
        apps = builtins.attrNames self.apps.${system};
        devShells = builtins.attrNames self.devShells.${system};
        checks = builtins.attrNames self.checks.${system};
      });
    };
}
