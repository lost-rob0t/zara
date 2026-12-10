from pathlib import Path
import re


ROOT = Path(__file__).resolve().parents[1]


def test_ci_names_phone_apk_artifact_with_exact_source_sha():
    # The Android gate (and its artifacts) live in nightly.yml since the
    # tiering change; the exact-source-sha provenance contract is unchanged.
    workflow = (ROOT / ".github/workflows/nightly.yml").read_text()

    assert "zara-android-debug-${{ github.event.pull_request.head.sha || github.sha }}" in workflow
    assert "zara-android-debug-${SOURCE_SHA}.apk" in workflow
    assert "source_sha=${SOURCE_SHA}" in workflow


def test_android_release_candidate_apk_uploads_require_green_gate():
    workflow = (ROOT / ".github/workflows/nightly.yml").read_text()
    android_job = workflow.split("\n  android:\n", 1)[1]

    for upload_name in (
        "Upload exact-SHA phone debug APK",
        "Upload Code Editor debug APK",
        "Upload LLM Serve debug APK",
        "Upload Wear debug APK",
    ):
        step = android_job.split(f"      - name: {upload_name}\n", 1)[1].split("\n      - name:", 1)[0]
        assert "if: success()" in step
        assert "if: always()" not in step


def test_each_master_push_builds_and_rolls_direct_latest_apks():
    workflow = (ROOT / ".github/workflows/android-latest.yml").read_text()

    assert "push:" in workflow
    assert "branches:\n      - master" in workflow
    assert "workflow_run:" not in workflow
    assert "github.event.workflow_run" not in workflow
    assert "ref: ${{ github.sha }}" in workflow
    assert "ZARA_ANDROID_DEBUG_KEYSTORE_B64" in workflow
    assert "ZARA_ANDROID_DEBUG_KEYSTORE=$keystore" in workflow
    assert "scripts/test-android.sh" in workflow
    assert "android-master-${{ github.sha }}" in workflow
    assert "group: android-latest-publish" in workflow
    assert "cancel-in-progress: false" in workflow
    assert "zara-latest.apk" in workflow
    assert "zara-code-editor-latest.apk" in workflow
    assert "code_editor_apk=zara-code-editor-latest.apk" in workflow
    assert "code_editor_sha256=${code_editor_sha}" in workflow
    assert "zara-llm-serve-latest.apk" in workflow
    assert "llm_serve_apk=zara-llm-serve-latest.apk" in workflow
    assert "llm_serve_sha256=${llm_serve_sha}" in workflow
    assert "zara-wear-latest.apk" in workflow
    assert "zara-termux-bridge-latest.apk" in workflow
    assert "zara-wear-voice-latest.apk" in workflow
    assert "android-latest" in workflow
    assert "mutable=true" in workflow
    assert "version_name=${VERSION}" in workflow
    assert "version_code=${VERSION_CODE}" in workflow


def test_release_assets_use_semver_name_and_record_provenance():
    workflow = (ROOT / ".github/workflows/release.yml").read_text()

    assert "zara-android-${VERSION}.apk" in workflow
    assert "zara-android-${VERSION}.manifest.txt" in workflow
    assert "zara-code-editor-${VERSION}.apk" in workflow
    assert "zara-code-editor-${VERSION}.manifest.txt" in workflow
    assert "zara-llm-serve-${VERSION}.apk" in workflow
    assert "zara-llm-serve-${VERSION}.manifest.txt" in workflow
    assert 'extra_modules=("termux-bridge" "wear" "wear-voice")' in workflow
    assert 'extra_apk="dist/zara-${module}-${VERSION}.apk"' in workflow
    assert "source_sha=${GITHUB_SHA}" in workflow
    assert "version_name=${VERSION}" in workflow
    assert "version_code=${VERSION_CODE}" in workflow


def test_repo_documents_the_semver_release_skill():
    agents = (ROOT / "AGENTS.md").read_text()
    skill = (ROOT / "skills/zara-android-release/SKILL.md").read_text()

    assert "$zara-android-release" in agents
    assert "exact candidate SHA" in skill
    assert "versionCode" in skill
    assert "Never move or overwrite a release tag" in skill
    assert "android-latest" in skill
    assert "downloaded GitHub artifact" in skill


def test_code_editor_release_uses_update_compatible_signing_key():
    build = (ROOT / "android/code-editor/build.gradle.kts").read_text()

    assert 'providers.environmentVariable("ZARA_ANDROID_DEBUG_KEYSTORE")' in build
    assert 'signingConfigs' in build
    assert 'storePassword = "android"' in build
    assert 'keyAlias = "androiddebugkey"' in build


def test_android_gate_validates_code_editor_apk_structure_and_signature():
    gate = (ROOT / "scripts/test-android.sh").read_text()

    assert 'check-android-apk-installable.sh" "$code_apk" "ai.zara.code.editor"' in gate


def test_ci_installs_and_launches_code_editor_on_emulator():
    workflow = (ROOT / ".github/workflows/nightly.yml").read_text()
    smoke = (ROOT / "scripts/test-android-emulator-install.sh").read_text()

    assert 'bash scripts/test-android-emulator-install.sh "emulator-5554" "$SOURCE_SHA"' in workflow
    assert 'adb -s "$serial" install -r "$code_apk"' in smoke
    assert 'cmd package path ai.zara.code.editor' in smoke
    assert 'am start -W -n ai.zara.code.editor/.MainActivity' in smoke
    assert 'pidof ai.zara.code.editor' in smoke


def test_android_latest_reports_build_failures_to_issue_383():
    # Forgejo has no job-log API and no artifact backend, so the only
    # machine-readable failure evidence is an issue comment. The ci.yml
    # test job already reports this way; the android-latest build job must
    # report its failures through the same channel or its failures (the
    # 24s fast-fails of 2026-11-30) stay invisible.
    workflow = (ROOT / ".github/workflows/android-latest.yml").read_text()

    build_job = workflow.split("\n  build-android-latest:", 1)[1].split("\n  publish-android-latest:", 1)[0]
    assert "name: Report failure summary" in build_job
    assert "if: failure()" in build_job
    assert "continue-on-error: true" in build_job
    assert "/api/v1/repos/${GITHUB_REPOSITORY}/issues/383/comments" in build_job


def test_android_latest_caps_gradle_memory_like_the_proven_gate():
    # Run 479's ceilings dump measured the android job container at a
    # hard 2 GiB cgroup (memory.max 2147483648) with memory.peak at the
    # wall — a 1536m daemon plus workers alone crossed it during Kotlin
    # compilation (runs 444/454/461/474/479). Gradle sizing is now owned
    # per-phase by the gate script against that measured budget: 768m
    # compile-only and app-family assembly, org fleet split 4+4 plus
    # wear and llm-serve assembly at 512m, every assemble daemon on
    # SerialGC heap-shrink ratios, 768m fixture-free tests, 512m per
    # interop phase with a single live fixture, one test JVM at a
    # time. Run 572 proved the exported daemon heap reaches gradle yet
    # the wall still killed the daemon at the first Kotlin compile, so
    # Kotlin compiles in-process via gradle.properties (a GRADLE_OPTS
    # -D never reaches the Kotlin plugin and the unbounded compile
    # daemon it defaulted to was the real consumer). Runs 635/638
    # (#383) then died at :llm-serve:packageDebug with the peak 1.2 MB
    # over the wall: a cold runner's single-invocation assemble phase
    # touches the ceiling (measured 2147495936 in a local MemoryMax=2G
    # repro of the honest gate flow), no heap cap fixes it (768m and
    # 1g both die at the wall), so the fleet is split into per-fleet
    # single-use assemble daemons, and the silent gradle.properties
    # fallback can no longer exceed the 768m ceiling (run 511's
    # quoting regression fell back to -Xmx2g that way).
    gate = (ROOT / "scripts/test-android.sh").read_text()
    properties = (ROOT / "android/gradle.properties").read_text()

    assert "kotlin.compiler.execution.strategy=in-process" in properties
    assert not re.search(r"^kotlin\.daemon\.jvmargs", properties, re.M)
    assert not re.search(r'^export GRADLE_OPTS="[^"]*kotlin', gate, re.M)

    assert 'export GRADLE_OPTS="-Dorg.gradle.jvmargs=\'-Xmx768m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30\' -Dorg.gradle.workers.max=1' in gate
    assert gate.count('export GRADLE_OPTS="-Dorg.gradle.jvmargs=\'-Xmx512m -XX:+UseSerialGC -XX:MinHeapFreeRatio=10 -XX:MaxHeapFreeRatio=30\' -Dorg.gradle.workers.max=1') == 6
    assert gate.count("-Dorg.gradle.workers.max=2") == 0

    # Every assemble task ships in a per-fleet invocation: the phone
    # app, then code+termux, then the org fleet in two halves, then
    # wear, then llm-serve debug, then its adversary probe — each in a
    # gradle invocation of its own.
    app_pos = gate.index(":app:assembleDebug")
    code_termux_pos = gate.index(":code-editor:assembleDebug")
    org_pos = gate.index(":org-app:assembleDebug")
    org_b_pos = gate.index(":org-timer:assembleDebug")
    wear_pos = gate.index(":wear-app:assembleDebug")
    llm_pos = gate.index(":llm-serve:assembleDebug")
    assert app_pos < code_termux_pos < org_pos < org_b_pos < wear_pos < llm_pos
    invocations_before = [
        gate[:pos].count("if ! gradle --no-daemon \\")
        for pos in (app_pos, code_termux_pos, org_pos, org_b_pos, wear_pos, llm_pos)
    ]
    assert invocations_before == [2, 3, 4, 5, 6, 7]

    # The silent gradle.properties fallback stays at the proven-safe
    # ceiling.
    assert re.search(r"^org\.gradle\.jvmargs=-Xmx1g(?:\s|$)", properties, re.M)

    workflow = (ROOT / ".github/workflows/android-latest.yml").read_text()
    build_job = workflow.split("\n  build-android-latest:", 1)[1].split(
        "\n  publish-android-latest:", 1
    )[0]
    assert "GRADLE_OPTS" not in build_job


def test_android_latest_verifies_code_editor_stable_signer_before_publish():
    workflow = (ROOT / ".github/workflows/android-latest.yml").read_text()

    assert 'scripts/check-android-apk-signer.sh "$code_editor_apk"' in workflow


def test_llm_serve_release_uses_update_compatible_signing_key():
    build = (ROOT / "android/llm-serve/build.gradle.kts").read_text()

    assert 'providers.environmentVariable("ZARA_ANDROID_DEBUG_KEYSTORE")' in build
    assert 'applicationId = "ai.zara.llmserve"' in build
    assert 'signingConfigs' in build


def test_android_gate_validates_llm_serve_apk_structure():
    gate = (ROOT / "scripts/test-android.sh").read_text()

    assert ':llm-serve:testDebugUnitTest' in gate
    assert ':llm-serve:assembleDebug' in gate
    assert 'check-android-apk-installable.sh" "$llm_serve_apk" "ai.zara.llmserve"' in gate


def test_android_latest_verifies_llm_serve_stable_signer_before_publish():
    workflow = (ROOT / ".github/workflows/android-latest.yml").read_text()

    assert 'scripts/check-android-apk-signer.sh "$llm_serve_apk"' in workflow


def test_wear_voice_release_uses_update_compatible_signing_key():
    build = (ROOT / "android/wear-voice/build.gradle.kts").read_text()

    assert 'providers.environmentVariable("ZARA_ANDROID_DEBUG_KEYSTORE")' in build
    assert 'signingConfigs' in build
    assert 'getByName("debug")' in build
    assert 'require(keyFile.isFile)' in build
    assert 'storeFile = keyFile' in build
    assert 'storePassword = "android"' in build
    assert 'keyAlias = "androiddebugkey"' in build
    assert 'keyPassword = "android"' in build
