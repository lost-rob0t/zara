#!/usr/bin/env python3
"""
Zara - Unified CLI Interface
Wraps console (text), voice, and dictate modes
"""

import argparse
import json
import queue
import sys
import time
from pathlib import Path

from .config import init_config
from .desktop.control import send_desktop_control
from .stt_backends import (
    STT_PROVIDERS,
    backend_compat,
    needs_faster_whisper_files,
    needs_whisper_cpp_files,
    normalize_provider,
    resolve_model_for_provider,
)


STT_AMD_DEVICE_TOKENS = {"amd", "rocm", "hip", "vulkan"}
STT_DEVICE_CHOICES = ["cpu", "cuda", "vulkan", "rocm", "hip", "amd"]
_REMOTE_STT_PROVIDERS = {"openai", "groq"}
AMD_ROUTING_NOTICE = "AMD GPU STT requested; using the whisper.cpp Vulkan backend"
GPU_ERROR_MARKERS = (
    "cuda",
    "cudnn",
    "gpu",
    "hip",
    "rocm",
    "vulkan",
    "vk_",
    "gfx",
)
CLI_TURN_TIMEOUT_SECONDS = 30.0
CLI_IDENTIFIER_MAX_CHARS = 128
CLI_REPLAY_VERSION = "ZARA-CONVERSATION-REPLAY/1"


def normalize_stt_device(device: str, provider: str | None = None) -> str:
    normalized = str(device).strip().lower()
    normalized_provider = normalize_provider(provider) if provider is not None else None

    if normalized_provider == "whisper-cpp" and normalized == "cuda":
        raise ValueError(
            "Zara's whisper.cpp backend uses Vulkan for GPU STT; "
            "choose --device vulkan (or amd/rocm/hip)"
        )

    if normalized in {"cpu", "cuda"}:
        return normalized
    if normalized in STT_AMD_DEVICE_TOKENS:
        return "vulkan"

    choices = ", ".join(STT_DEVICE_CHOICES)
    raise ValueError(f"Unsupported STT device {device!r}; choose one of: {choices}")


def route_stt_provider_for_amd_device(provider: str, device: str) -> tuple[str, str | None]:
    """Route local providers to the whisper.cpp Vulkan backend for AMD GPUs.

    Returns the (possibly rerouted) provider and an optional stderr notice.
    Remote providers ignore the local device and are never rerouted.
    """
    if device != "vulkan":
        return provider, None

    normalized = normalize_provider(provider)
    if normalized == "whisper-cpp" or normalized in _REMOTE_STT_PROVIDERS:
        return provider, None
    return "whisper-cpp", AMD_ROUTING_NOTICE


def is_gpu_initialization_error(error: Exception) -> bool:
    message = str(error).lower()
    return any(marker in message for marker in GPU_ERROR_MARKERS)


def resolve_local_stt_model(provider: str, model: str) -> str:
    if needs_faster_whisper_files(provider):
        from .whisper_loader import resolve_whisper_model_files

        return resolve_whisper_model_files(model)
    if needs_whisper_cpp_files(provider):
        from .whisper_cpp import resolve_whisper_cpp_model

        return resolve_whisper_cpp_model(model)
    return model


def _resolve_stt_runtime(args):
    """Resolve STT only for modes that actually consume microphone audio."""
    stt_provider = normalize_provider(args.stt_provider)
    stt_device = normalize_stt_device(args.device, provider=stt_provider)
    stt_provider, amd_notice = route_stt_provider_for_amd_device(
        stt_provider, stt_device
    )
    if amd_notice is not None:
        print(f"Notice: {amd_notice} (--device {args.device}).", file=sys.stderr)
    stt_model = resolve_model_for_provider(stt_provider, args.model)
    return stt_provider, stt_device, stt_model


def _validate_cli_identifier(value: str, label: str) -> str:
    """Return a bounded opaque CLI identifier or fail closed."""
    if not isinstance(value, str):
        raise ValueError(f"{label} must be a string")
    normalized = value.strip()
    if not normalized:
        raise ValueError(f"{label} must not be empty")
    if "\x00" in normalized:
        raise ValueError(f"{label} must not contain NUL")
    if len(normalized) > CLI_IDENTIFIER_MAX_CHARS:
        raise ValueError(
            f"{label} exceeds maximum length {CLI_IDENTIFIER_MAX_CHARS}"
        )
    return normalized


def _conversation_replay_payload(store, conversation_id: str) -> dict:
    """Project canonical durable history into a deterministic read surface."""
    normalized = _validate_cli_identifier(conversation_id, "conversation id")
    conversation = store.get_conversation(normalized)
    if conversation is None:
        raise ValueError(f"unknown conversation {normalized!r}")
    messages = store.load_messages(normalized)
    from .desktop.conversation.replay_status import symbolic_projection_payload

    symbolic_projection = symbolic_projection_payload(
        store.load_symbolic_projection(normalized)
    )
    return {
        "version": CLI_REPLAY_VERSION,
        "conversation": {
            "id": conversation.id,
            "title": conversation.title,
            "created_at": conversation.created_at,
            "updated_at": conversation.updated_at,
        },
        "messages": [
            {
                "sequence": message.sequence,
                "role": message.role.value,
                "content": message.content,
                "status": message.status.value,
                "turn_id": message.turn_id,
                "error": message.error,
                "tool_run_id": message.tool_run_id,
            }
            for message in messages
        ],
        "symbolic_projection": symbolic_projection,
    }


def _run_conversation_replay(conversation_id: str) -> int:
    """Print canonical durable history without entering a provider/runtime path."""
    from .desktop.conversation import ConversationStore

    try:
        payload = _conversation_replay_payload(ConversationStore(), conversation_id)
        print(json.dumps(payload, sort_keys=True, separators=(",", ":")))
        return 0
    except Exception as error:
        print(f"Error: {error}", file=sys.stderr)
        return 2


def _wait_for_daemon_turn(subscription, turn_id: str) -> str:
    from .runtime import events

    if not turn_id:
        raise RuntimeError("daemon did not assign a turn id")

    deadline = time.monotonic() + CLI_TURN_TIMEOUT_SECONDS
    while True:
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            raise TimeoutError("daemon turn timed out")
        try:
            envelope = subscription.get(timeout=remaining)
        except queue.Empty as error:
            raise TimeoutError("daemon turn timed out") from error

        event = envelope.event
        if event.turn_id != turn_id:
            continue
        if isinstance(event, events.AssistantComplete):
            if not event.success:
                raise RuntimeError(event.text or "assistant generation failed")
            return event.text
        if isinstance(event, events.ResponseText):
            return event.text
        if isinstance(event, (events.AssistantFailed, events.AgentFailed, events.TurnFailed)):
            raise RuntimeError(event.reason or "daemon turn failed")
        if isinstance(event, events.TurnCancelled):
            raise RuntimeError(event.reason or "daemon turn cancelled")


def _emit_cli_event(event_type: str, *, turn_id: str, conversation_id, **body) -> None:
    """Emit one deterministic JSON event for native clients such as Emacs."""
    payload = {
        "type": event_type,
        "turn_id": turn_id,
        "conversation_id": conversation_id,
        **body,
    }
    print(json.dumps(payload, sort_keys=True, separators=(",", ":")))


def _run_connected_text(
    endpoint: str,
    command_text: str,
    *,
    conversation_id: str | None = None,
    context_ids=(),
    emit_json: bool = False,
    context_text: str | None = None,
) -> int:
    from .daemon_client import create_daemon_client
    from .runtime.commands import (
        AcquireTextContext, ContextAcquiredReceipt, ContextRevokedReceipt,
        RevokeTextContext, SubmitTurn,
    )

    if conversation_id is not None:
        conversation_id = _validate_cli_identifier(conversation_id, "conversation id")

    client = None
    subscription = None
    acquired = None
    exit_code = 0
    try:
        client = create_daemon_client(endpoint)
        client.start().result()
        # Subscribe before submit so an immediately-completing daemon turn
        # cannot publish its terminal event before this CLI is listening.
        subscription = client.subscribe()
        if context_text is not None:
            if conversation_id is None:
                raise ValueError("stdin context requires a conversation id")
            candidate = client.submit(AcquireTextContext(
                text=context_text, conversation_id=conversation_id,
            )).result(timeout=CLI_CONTEXT_TIMEOUT_SECONDS)
            if not isinstance(candidate, ContextAcquiredReceipt) or candidate.conversation_id != conversation_id:
                raise RuntimeError("invalid context acquisition response")
            RevokeTextContext(context_id=candidate.context_id, conversation_id=conversation_id)
            acquired = candidate
            context_ids = (*context_ids, acquired.context_id)
        turn_future = client.submit(
            SubmitTurn(
                text=command_text,
                conversation_id=conversation_id,
                context_ids=context_ids,
            )
        )
        receipt = (turn_future.result(timeout=CLI_CONTEXT_TIMEOUT_SECONDS)
                   if context_text is not None else turn_future.result())
        turn_id = _validate_cli_identifier(receipt.turn_id, "turn id")
        if emit_json:
            _emit_cli_event(
                "turn.accepted",
                turn_id=turn_id,
                conversation_id=conversation_id,
            )
        response = _wait_for_daemon_turn(subscription, turn_id)
        if emit_json:
            _emit_cli_event(
                "assistant.complete",
                turn_id=turn_id,
                conversation_id=conversation_id,
                text=response,
            )
        elif response:
            print(response)
    except Exception as error:
        reason = str(error)
        if context_text is not None and isinstance(error, TimeoutError):
            reason = "daemon context operation timed out; retention limits still apply"
        print(f"Error: {reason}", file=sys.stderr)
        exit_code = 2
    finally:
        if acquired is not None and client is not None:
            try:
                revoked = client.submit(RevokeTextContext(
                    context_id=acquired.context_id, conversation_id=conversation_id,
                )).result(timeout=CLI_CONTEXT_TIMEOUT_SECONDS)
                if not isinstance(revoked, ContextRevokedReceipt) or revoked.context_id != acquired.context_id:
                    raise RuntimeError("invalid context revocation response")
            except Exception:
                print("Error: context cleanup failed; daemon retention limits still apply", file=sys.stderr)
                exit_code = 2
        if subscription is not None:
            try:
                subscription.close()
            except Exception as error:
                if exit_code == 0:
                    print(f"Error: {error}", file=sys.stderr)
                    exit_code = 2
        if client is not None:
            try:
                client.close()
            except Exception as error:
                if exit_code == 0:
                    print(f"Error: {error}", file=sys.stderr)
                    exit_code = 2
    return exit_code


CLI_CONTEXT_TIMEOUT_SECONDS = 5.0


def _read_stdin_context() -> str:
    from .context import ContextAttachmentError, validate_context_text
    from .protocol import MAX_CONTEXT_WIRE_TEXT_BYTES

    try:
        data = sys.stdin.buffer.read(MAX_CONTEXT_WIRE_TEXT_BYTES + 1)
        text = data.decode("utf-8")
        validate_context_text(text, MAX_CONTEXT_WIRE_TEXT_BYTES)
    except (AttributeError, OSError, ValueError, ContextAttachmentError):
        raise ValueError("stdin context must contain 1..8192 bytes of UTF-8 text") from None
    return text


def _run_connected_cancel(endpoint: str, turn_id: str) -> int:
    """Cancel TURN_ID through Zara's canonical runtime command boundary."""
    from .daemon_client import create_daemon_client
    from .runtime.commands import CancelTurn

    normalized_turn_id = _validate_cli_identifier(turn_id, "turn id")
    client = None
    exit_code = 0
    try:
        client = create_daemon_client(endpoint)
        client.start().result()
        client.submit(CancelTurn(turn_id=normalized_turn_id)).result()
    except Exception as error:
        print(f"Error: {error}", file=sys.stderr)
        exit_code = 2
    finally:
        if client is not None:
            try:
                client.close()
            except Exception as error:
                if exit_code == 0:
                    print(f"Error: {error}", file=sys.stderr)
                    exit_code = 2
    return exit_code


def _default_daemon_endpoint() -> str:
    """Resolve Zara's configured daemon endpoint, falling back to private IPC."""
    from .daemon_client import resolve_daemon_endpoint

    return resolve_daemon_endpoint()


def _desktop_control_runtime_dir() -> Path:
    """Resolve the canonical owner-private Zara runtime directory."""
    from .server import ServerLease

    return ServerLease()._runtime_dir()


def _run_desktop_control(command: str) -> int:
    """Control the existing desktop or start exactly one visible owner."""
    from .desktop.app import main as desktop_main

    runtime_dir = _desktop_control_runtime_dir()
    try:
        send_desktop_control(command, runtime_dir=runtime_dir)
        return 0
    except ConnectionError:
        if command == "hide":
            print("Error: Zara desktop is not running.", file=sys.stderr)
            return 2
        return int(desktop_main([sys.argv[0]], initial_command="show"))
    except Exception as error:
        print(f"Error: desktop control failed: {error}", file=sys.stderr)
        return 2


def main():
    config = init_config()
    stt_config = config.get_section("stt") if config is not None else {}
    default_stt_provider = normalize_provider(stt_config.get("provider", "faster-whisper"))
    default_stt_model = stt_config.get("model", "small")
    default_stt_device = stt_config.get("device", "cpu")

    if len(sys.argv) > 1 and sys.argv[1] == "mcp":
        from .mcp.cli import main as mcp_main
        sys.exit(mcp_main(sys.argv[2:], config=config))

    if len(sys.argv) > 1 and sys.argv[1] == "pair":
        from .pairing import main as pairing_main
        sys.exit(pairing_main(sys.argv[2:], config=config))

    if len(sys.argv) > 1 and sys.argv[1] == "pair-client":
        from .pairing import pair_client_main
        sys.exit(pair_client_main(sys.argv[2:], config=config))

    if len(sys.argv) > 1 and sys.argv[1] == "box":
        from .remote.boxes import main as box_main
        sys.exit(box_main(sys.argv[2:], config=config))

    if len(sys.argv) > 1 and sys.argv[1] == "health":
        from .health_cli import main as health_main
        sys.exit(health_main(sys.argv[2:], config=config))

    if len(sys.argv) > 1 and sys.argv[1] == "voice-mode":
        from .voice_cli import main as voice_mode_main
        sys.exit(voice_mode_main(sys.argv[2:], config=config))

    parser = argparse.ArgumentParser(
        prog="zara",
        description="Zarathustra Voice Assistant - Unified Interface",
        epilog="Examples:\n"
               "  zara 'open firefox'           # Execute text command\n"
               "  zara --standalone 'hello'     # Explicit private local runtime\n"
               "  zara --connect ipc:///run/user/1000/zara.sock 'hello'\n"
               "  zara --conversation-id emacs-main --context-id doc:alpha --json-events 'continue'\n"
               "  zara --replay-conversation emacs-main  # Replay durable history\n"
               "  zara --cancel-turn TURN_ID    # Cancel through ZARA/1\n"
               "  zara pair qr                  # Start server pairing; prints QR + URI\n"
               "  zara pair desktop             # URI + OTP code for desktops and services\n"
               "  zara pair code                # OTP code pairing on endpoint port + 1\n"
               "  zara pair-client URI          # Pair this desktop to a server\n"
               "  zara pair-client --code CODE --server HOST:PORT   # Pair without a URI\n"
               "  zara box add home --host home.example --user ops   # Register a remote daemon box\n"
               "  zara box connect home         # Managed SSH tunnel; saves [daemon].endpoint\n"
               "  zara health status            # Inspect the private health store\n"
               "  zara voice-mode game          # Switch to the low-latency game voice\n"
               "  zara --desktop                # Native desktop / Quick Copilot\n"
               "  zara --toggle-desktop         # Toggle the existing desktop\n"
               "  zara --console                # Interactive REPL\n"
               "  zara --voice                  # One-shot voice command\n"
               "  zara --dictate                # Continuous dictation mode\n"
               "  zara --wake                   # Wake word listener\n"
               "  zara mcp status               # Inspect MCP connections\n",
        formatter_class=argparse.RawDescriptionHelpFormatter
    )

    mode_group = parser.add_mutually_exclusive_group()
    mode_group.add_argument(
        "--desktop",
        action="store_true",
        help="Start the native desktop Copilot"
    )
    mode_group.add_argument(
        "--toggle-desktop",
        action="store_true",
        help="Toggle the one running desktop Copilot, starting it if absent"
    )
    mode_group.add_argument(
        "--show-desktop",
        action="store_true",
        help="Show/focus the one desktop Copilot, starting it if absent"
    )
    mode_group.add_argument(
        "--hide-desktop",
        action="store_true",
        help="Hide the running desktop Copilot"
    )
    mode_group.add_argument(
        "--console",
        action="store_true",
        help="Start interactive console (REPL)"
    )
    mode_group.add_argument(
        "--voice",
        action="store_true",
        help="Single voice command mode"
    )
    mode_group.add_argument(
        "--dictate",
        action="store_true",
        help="Continuous dictation mode"
    )
    mode_group.add_argument(
        "--wake",
        action="store_true",
        help="Wake word listener mode"
    )
    mode_group.add_argument(
        "--agent",
        action="store_true",
        help="Direct conversation mode with agent"
    )
    mode_group.add_argument(
        "--replay-conversation",
        metavar="CONVERSATION_ID",
        help="Render one canonical durable conversation as strict JSON"
    )

    client_group = parser.add_mutually_exclusive_group()
    client_group.add_argument(
        "--connect",
        metavar="ENDPOINT",
        help="Send a text command through an existing Zara daemon endpoint"
    )
    client_group.add_argument(
        "--standalone",
        action="store_true",
        help="Use the private in-process compatibility path for a text command"
    )

    parser.add_argument(
        "--conversation-id",
        help="Reuse one canonical daemon conversation for this text turn"
    )
    parser.add_argument(
        "--context-id",
        action="append",
        default=[],
        metavar="CONTEXT_ID",
        help="Attach one canonical context reference; repeat for additional refs",
    )
    parser.add_argument(
        "--json-events",
        action="store_true",
        help="Emit bounded turn.accepted/assistant.complete JSON events"
    )
    parser.add_argument(
        "--context-stdin", action="store_true",
        help="Read at most 8192 UTF-8 bytes of private context from stdin; requires --conversation-id",
    )
    parser.add_argument(
        "--cancel-turn",
        metavar="TURN_ID",
        help="Cancel one daemon turn through the canonical runtime boundary"
    )

    parser.add_argument(
        "--pets",
        action="store_true",
        help="Launch the desktop pet overlay (companion flag; use with --wake)"
    )
    parser.add_argument(
        "--pets-settings",
        action="store_true",
        help="Open the Pets settings dialog"
    )

    parser.add_argument(
        "command",
        nargs="*",
        help="Text command to execute"
    )

    parser.add_argument(
        "-v", "--verbose",
        action="store_true",
        help="Enable verbose logging"
    )
    parser.add_argument(
        "--stt-provider",
        default=default_stt_provider,
        choices=STT_PROVIDERS,
        help=f"Speech-to-text provider (default: {default_stt_provider})"
    )
    parser.add_argument(
        "--model",
        "--mode",
        dest="model",
        default=default_stt_model,
        help=f"STT model name, local model directory, or GGML model file (default: {default_stt_model})"
    )
    parser.add_argument(
        "--device",
        default=default_stt_device,
        choices=STT_DEVICE_CHOICES,
        help=(
            f"Device for local transcription (default: {default_stt_device}); "
            "cuda targets NVIDIA GPUs; vulkan/amd/rocm/hip use the "
            "whisper.cpp Vulkan backend for AMD GPUs"
        )
    )
    parser.add_argument(
        "--threads",
        type=int,
        help="Number of local STT inference threads"
    )
    parser.add_argument(
        "--workers",
        type=int,
        default=2,
        help="Number of parallel transcription workers (default: 2)"
    )
    parser.add_argument(
        "--stop-phrases",
        help='Stop phrases for dictation (comma-separated, e.g. "end voice,stop voice")'
    )

    args = parser.parse_args()

    if args.context_stdin:
        if (not args.command or not args.conversation_id or args.standalone
                or args.replay_conversation or args.cancel_turn or args.desktop
                or args.toggle_desktop or args.show_desktop or args.hide_desktop
                or args.console or args.voice or args.dictate or args.wake or args.agent
                or args.pets or args.pets_settings):
            parser.error("--context-stdin requires a connected text command and --conversation-id")

    if args.replay_conversation:
        if args.command:
            parser.error("--replay-conversation cannot be combined with a text command")
        if args.connect or args.standalone:
            parser.error("--replay-conversation reads the local canonical store directly")
        if args.cancel_turn:
            parser.error("--cancel-turn is not used with --replay-conversation")
        if args.conversation_id:
            parser.error("--conversation-id is not used with --replay-conversation")
        if args.context_id:
            parser.error("--context-id is not used with --replay-conversation")
        if args.json_events:
            parser.error("--json-events is not used with --replay-conversation")
        if args.pets or args.pets_settings:
            parser.error("pet modes are not used with --replay-conversation")
    elif args.cancel_turn:
        if args.command:
            parser.error("--cancel-turn cannot be combined with a text command")
        if args.standalone:
            parser.error("--cancel-turn requires the daemon/ZARA/1 path")
        if args.conversation_id:
            parser.error("--conversation-id is not used with --cancel-turn")
        if args.context_id:
            parser.error("--context-id is not used with --cancel-turn")
        if args.json_events:
            parser.error("--json-events is not used with --cancel-turn")
    elif args.conversation_id or args.context_id or args.json_events:
        if not args.command:
            parser.error(
                "--conversation-id/--context-id/--json-events require a text command"
            )
        if args.standalone:
            parser.error(
                "--conversation-id/--context-id/--json-events require the daemon/ZARA/1 path"
            )

    if args.desktop:
        from .desktop.app import main as desktop_main
        sys.exit(desktop_main([sys.argv[0]]))

    elif args.toggle_desktop:
        sys.exit(_run_desktop_control("toggle"))

    elif args.show_desktop:
        sys.exit(_run_desktop_control("show"))

    elif args.hide_desktop:
        sys.exit(_run_desktop_control("hide"))

    elif args.console:
        from .console import main as console_main
        sys.exit(console_main())

    elif args.voice:
        print("Error: Voice mode is not currently implemented.", file=sys.stderr)
        print("Use --dictate for continuous voice input instead.", file=sys.stderr)
        sys.exit(1)

    elif args.dictate:
        stt_provider, stt_device, stt_model = _resolve_stt_runtime(args)
        from .config import get_config
        if args.stop_phrases:
            stop_phrases = args.stop_phrases.split(",")
        else:
            stop_phrases = get_config().get_section("dictate").get("stop_phrases")

        if needs_whisper_cpp_files(stt_provider):
            stt_model = resolve_local_stt_model(stt_provider, stt_model)

        # dictate.py still exposes the historical faster-whisper device API,
        # where every GPU is represented as `cuda`. The whisper.cpp adapter
        # translates that compatibility token back to Vulkan internally.
        dictate_device = (
            "cuda"
            if stt_provider == "whisper-cpp" and stt_device == "vulkan"
            else stt_device
        )

        with backend_compat(stt_provider):
            from .dictate import main as dictate_main
            sys.exit(dictate_main(
                model_name=stt_model,
                device=dictate_device,
                threads=args.threads,
                workers=args.workers,
                stop_phrases=stop_phrases
            ))

    elif args.wake:
        stt_provider, stt_device, stt_model = _resolve_stt_runtime(args)
        stt_model = resolve_local_stt_model(stt_provider, stt_model)

        with backend_compat(stt_provider):
            from .wake import main as wake_main
            try:
                exit_code = wake_main(
                    model=stt_model,
                    device=stt_device,
                    with_pets=args.pets,
                )
            except (RuntimeError, ValueError) as error:
                if stt_device not in {"cuda", "vulkan"} or not is_gpu_initialization_error(error):
                    raise
                print(
                    f"GPU transcription unavailable ({error}); falling back to CPU.",
                    file=sys.stderr,
                )
                exit_code = wake_main(
                    model=stt_model,
                    device="cpu",
                    with_pets=args.pets,
                )
        sys.exit(exit_code)

    elif args.agent:
        from .agent_cli import main as agent_main
        sys.exit(agent_main())

    elif args.replay_conversation:
        sys.exit(_run_conversation_replay(args.replay_conversation))

    elif args.pets_settings:
        from .pets.cli import main_settings
        sys.exit(main_settings())

    elif args.pets:
        from .pets.cli import main_overlay
        sys.exit(main_overlay())

    elif args.cancel_turn:
        endpoint = args.connect or _default_daemon_endpoint()
        sys.exit(_run_connected_cancel(endpoint, args.cancel_turn))

    elif args.command:
        command_text = " ".join(args.command)

        if not args.standalone:
            endpoint = args.connect or _default_daemon_endpoint()
            if (
                args.conversation_id is None
                and not args.context_id
                and not args.json_events
                and not args.context_stdin
            ):
                sys.exit(_run_connected_text(endpoint, command_text))
            context_options = {}
            if args.context_stdin:
                try:
                    context_options["context_text"] = _read_stdin_context()
                except ValueError as error:
                    parser.error(str(error))
            sys.exit(
                _run_connected_text(
                    endpoint,
                    command_text,
                    conversation_id=args.conversation_id,
                    context_ids=args.context_id,
                    emit_json=args.json_events,
                    **context_options,
                )
            )

        from .console import ZaraConsole

        try:
            console = ZaraConsole()
            success = console.execute_command(command_text)
            sys.exit(0 if success else 1)
        except Exception as e:
            print(f"Error: {e}", file=sys.stderr)
            sys.exit(1)

    else:
        parser.print_help()
        sys.exit(1)


if __name__ == "__main__":
    main()
