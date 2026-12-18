%% Durable knowledge: regression-battery practice on a drifted host and
%% verification tooling gotchas. Verified 2026-12-17 during the
%% intent-misroute fix (branch fix/intent-resolution-misrouting).

host_drift_map(
    'This host fails the ZARA-021 battery phases that touch the audio/GPU stacks regardless of branch (#611): phase_python_compile and every sounddevice import (alsa-lib needs GLIBC_2.43, host has 2.42); test_stt_backends (faster_whisper import); test_voice_runtime_ingress GPU transcriber routing (fails inside phase_zara1_protocol via scripts/test-zara1-voice.sh); phase_security_scripts dies at scripts/test-dictation.sh (sounddevice collection error); phase_latency (test_latency_metrics imports sounddevice); packaging test_entrypoint_functions_exist (same OSError). A phase-level run is the accepted form: observe each scripts/phases.sh phase separately, prove drift failures master-parity, never claim the full battery is green on this host.',
    traced).

pytest_collection_abort(
    'Since the current drift state the full pytest phase (phase_pytest) aborts at COLLECTION (14 module-import errors, all sounddevice/faster_whisper) before running any test, so "pytest 6155 passed" style numbers are unreachable on this host. The meaningful signal is the suite with the audio-stack modules ignored (--ignore per drifted file, identical list on both sides); compare the FAILED/ERROR sets between branch and master runs — identical sets prove parity, count deltas come from the branchs new fixtures.',
    traced).

battery_parity_method(
    'Master-parity comparison tree without touching the read-only primary checkout: git -C <primary> archive origin/master | tar -x -C /tmp/opencode/master-parity, then run phases/pytest there under nix develop. The pre-push hook (.githooks/pre-push via core.hooksPath in the ci-cd-v2 worktree) runs the FULL battery on every push; branch/remote deletions skip; pushes from the primary worktree are refused unless exempt.',
    traced).

plunit_exit_semantics(
    'swipl -q -g run_tests -t halt exits 1 when plunit tests fail (0 on success); earlier "exit 0 despite failures" observations were pipe artifacts (tail/grep masks the status). Always capture the swipl exit code directly.',
    traced).

python_skills_shadowing(
    'from zara import python_skills binds the REGISTRY INSTANCE, not the module: the package attribute is shadowed by the PythonSkillRegistry singleton, so monkeypatch.setattr(python_skills, "get_noaa_weather", ...) raises AttributeError. Tests must reach the module through sys.modules["zara.python_skills"] and patch there (see t/test_skill_guards.py).',
    traced).

prolog_verify_journal_binding(
    'prolog-verify observations bind (HEAD, worktree digest) at observe time and check() rejects mismatched evidence: never git-commit while a verify pipeline is running in the same worktree (the /learn KB writes of 2026-12-17 were deliberately left uncommitted until the pipeline finished). The worktree digest currently resolves to the empty hash (e3b0c442...) on this setup, so HEAD is the effective binding; do not rely on the digest for change detection.',
    traced).
