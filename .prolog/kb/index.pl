:- ensure_loaded(wake_connection).
:- ensure_loaded(daemon_startup).
:- ensure_loaded(voice_ingress_stt).
:- ensure_loaded(desktop_copilot_ui).
:- ensure_loaded(org_fleet_delivery).
:- ensure_loaded(android_toolchain).
:- ensure_loaded(android_model_providers).
:- ensure_loaded(desktop_prolog_ide).
:- ensure_loaded(slice_contract).
:- ensure_loaded(expert_tools_surface).
<<<<<<< HEAD
:- ensure_loaded(coding_agents).
||||||| merged common ancestors
<<<<<<<<< Temporary merge branch 1
=======
>>>>>>> forgejo/master
:- ensure_loaded(ci_forgejo_gate).
:- ensure_loaded(forgejo_ci_platform).
:- ensure_loaded(pytest_isolation).
:- consult('kb/voice_output_tts.pl').
:- consult('kb/pet_task_notifier.pl').
