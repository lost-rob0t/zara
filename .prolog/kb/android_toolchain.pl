% Android toolchain — verified build, test, and device recipes.
% Provenance: session run e554906d916a4c7d80ecc3c1ec1fbfb7, base 58a4f13d,
% worktree zarathushtra-android-refresh. Every fact below was executed
% successfully in that session unless marked otherwise.

% The Android toolchain lives ONLY in the nested android flake dev shell,
% not the root dev shell. From the repo root the invocation is
% `nix develop ./android`; from inside android/ it is `nix develop .`
% (using ./android from inside android/ fails: android/android is missing).
android_devshell("nix develop ./android").
android_devshell_from_android_dir("nix develop .").

% The android/ tree ships NO gradle wrapper. The dev shell provides
% `gradle` (9.5.1) on PATH; `./gradlew` always fails with "No such file
% or directory". Root devShell `.#android` is a known broken alias
% (issue #1267: missing NDK + Trealla env).
gradle_invocation(devshell_gradle_binary).
gradle_invocation(no_wrapper_file).

% Phone/Wear APK quick build (verified 2026-11-26, app 110MB, wear 35MB,
% wear-voice 28MB). build-trealla.sh must run from inside android/ with
% the dev shell env; the Gradle native build then needs the built
% library root exported as ZARA_TREALLA_LIBRARY_ROOT.
quick_build_recipe([
    step(1, 'cd android'),
    step(2, 'nix develop . -c bash ./build-trealla.sh'),
    step(3, 'export ZARA_TREALLA_LIBRARY_ROOT="$PWD/app/build/trealla"'),
    step(4, 'gradle :app:assembleDebug -x lint')
]).
quick_build_outputs([
    apk('app/build/outputs/apk/debug/app-debug.apk', 110),
    apk('wear-app/build/outputs/apk/debug/wear-app-debug.apk', 35),
    apk('wear-voice/build/outputs/apk/debug/wear-voice-debug.apk', 28)
]).

% Focused JVM test loop for :app (fast, seconds):
%   nix develop . -c gradle :app:testDebugUnitTest --tests "ai.zara.app.model.*"
focused_test_command('gradle :app:testDebugUnitTest --tests <filter>').

% Full gates (per android/AGENTS.md and skills/zara-android-release):
full_android_gate('scripts/test-android.sh').
release_gate('scripts/test-android-release.sh').

% adb comes from the dev shell's platform-tools; the host has no system
% adb. Device visibility still requires the phone to enumerate on USB
% (lsusb) and pass the debugging authorization prompt.
adb_source(devshell_platform_tools).

% Compose/UI work authority: android/DESIGN.md + design/reference SVG +
% GitHub epic #648; three-menu navigation already implemented in
% AppNavigation.kt (Chat|Voice, Logic|Health|Projects|Scheduled,
% Settings overview -> child screens).
ui_authority(android_design_md).
ui_authority(epic_648).

% Emulator work is nix-driven: devShells.emulator (android/flake.nix) merges the
% build SDK with the emulator + google_apis x86_64 api-36 system image.
% Verified 2026-12-01 in worktree fix/mobile-refresh-gaps (emulator-5554 booted).
emulator_devshell("nix develop ./android#emulator").
emulator_avd_home("ANDROID_AVD_HOME=$HOME/.config/.android/avd; AVDs live under ~/.config/.android/avd (XDG), not ~/.android").
emulator_boot_recipe([
    step(1, 'hand-write ~/.config/.android/avd/<name>.ini + .avd/config.ini (image.sysdir.1=system-images/android-36/google_apis/x86_64/; omit hw.device.name so devices.xml is not needed)'),
    step(2, 'nix develop ./android#emulator -c bash -c "ANDROID_AVD_HOME=$HOME/.config/.android/avd emulator -avd <name> -no-window -no-snapshot -no-audio -no-boot-anim -gpu swiftshader_indirect"'),
    step(3, 'adb shell getprop sys.boot_completed == 1; screencap via adb exec-out; uiautomator dump for geometry (app exposes testTagsAsResourceId)')
]).

% Compose cross-module binary compatibility (verified root cause 2026-12-01,
% mobile_refresh_gap_fixes_2026_12 slice 1): an AGP-9 library module WITHOUT
% org.jetbrains.kotlin.plugin.compose compiles @Composable functions through
% AGP's built-in Kotlin compose transform, which emits a different Compose
% stability hash than kotlin.plugin.compose 2.3.21. The consumer crashes at
% composition with NoSuchMethodError (VoiceOrb-Z4HSEVQ vs VoiceOrb-noubbzI).
% Unit tests cannot catch it; it only detonates on device/emulator composition.
compose_compiler_invariant("every library module with @Composable sources consumed cross-module must alias libs.plugins.kotlin.compose; guarded by ComposeCompilerContractTest").

% Emulator work is nix-driven: devShells.emulator (android/flake.nix) merges the
% build SDK with the emulator + google_apis x86_64 api-36 system image.
% Verified 2026-12-01 in worktree fix/mobile-refresh-gaps (emulator-5554 booted).
emulator_devshell("nix develop ./android#emulator").
emulator_avd_home("ANDROID_AVD_HOME=$HOME/.config/.android/avd; AVDs live under ~/.config/.android/avd (XDG), not ~/.android").
emulator_boot_recipe([
    step(1, 'hand-write ~/.config/.android/avd/<name>.ini + .avd/config.ini (image.sysdir.1=system-images/android-36/google_apis/x86_64/; omit hw.device.name so devices.xml is not needed)'),
    step(2, 'nix develop ./android#emulator -c bash -c \'ANDROID_AVD_HOME=$HOME/.config/.android/avd emulator -avd <name> -no-window -no-snapshot -no-audio -no-boot-anim -gpu swiftshader_indirect\''),
    step(3, 'adb shell getprop sys.boot_completed == 1; screencap via adb exec-out; uiautomator dump for geometry (app exposes testTagsAsResourceId)')
]).

% Compose cross-module binary compatibility (verified root cause 2026-12-01,
% mobile_refresh_gap_fixes_2026_12 slice 1): an AGP-9 library module WITHOUT
% org.jetbrains.kotlin.plugin.compose compiles @Composable functions through
% AGP's built-in Kotlin compose transform, which emits a different Compose
% stability hash than kotlin.plugin.compose 2.3.21. The consumer crashes at
% composition with NoSuchMethodError (VoiceOrb-Z4HSEVQ vs VoiceOrb-noubbzI).
% Unit tests cannot catch it; it only detonates on device/emulator composition.
compose_compiler_invariant("every library module with @Composable sources consumed cross-module must alias libs.plugins.kotlin.compose; guarded by ComposeCompilerContractTest").
% - Suffix-mode gate coverage gap (2026-12-13): scripts/test-android.sh runs
%   with ZARA_FLEET_ID_SUFFIX unset in the local battery (canonical CI
%   evidence build) and with .debug on hydra only, so suffix-mode regressions
%   surface on hydra first. To exercise the rolling-fleet gate path locally:
%   ZARA_FLEET_ID_SUFFIX=.debug nix develop -c bash scripts/test-android.sh.
%   The :app native layer needs the pinned Trealla source from the android
%   flake shell; a bare gradle :app:assembleDebug without it fails CMake.
% - The fleet suffix (ZARA_FLEET_ID_SUFFIX) must stay scoped: defaultConfig
%   applies it to every build type, so a derivation-wide export suffixes the
%   release fleet too. Scope rules: rolling block of scripts/test-android.sh
%   exports it for debug builds; the flake installPhase passes it to
%   scripts/build-android-apks.sh only; release builds always run without it.
%   Local release builds need ZARA_ANDROID_RELEASE_KEYSTORE +
%   ZARA_ANDROID_RELEASE_KEYSTORE_PASSWORD (from the operator zara env file);
%   without them packageRelease fails "SigningConfig release is missing
%   storeFile".
