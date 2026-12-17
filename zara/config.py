"""
Configuration system for Zarathushtra.

Provides TOML-based configuration for the entire system with automatic
initialization and module loading.
"""

import math
import os
import re
import sys
from pathlib import Path
from typing import Any, Dict, List, Optional

from zara.llm import SUPPORTED_LLM_PROVIDERS
from zara.llm_providers import ProviderProfileError, validate_llm_profiles

DEFAULT_FILE_TOOL_MAX_BYTES = 20000
DEFAULT_FILE_TOOL_MODE = "sandbox"
DEFAULT_FILE_TOOL_GUEST_CEILING = "readonly"


def _file_access_mode_names() -> tuple[str, ...]:
    # Lazy: zara.agent imports zara.config, so config must not import it eagerly.
    from zara.agent.tools.file_access import FILE_ACCESS_MODE_NAMES

    return FILE_ACCESS_MODE_NAMES


CHAT_EXPORT_MODES = ("org+json", "org", "json")
CHAT_EXPORT_SCOPES = ("project", "global", "both")


def _validated_chats_config(section: Any) -> Dict[str, Any]:
    """Validate the [chats] section; invalid values fail loud either way (#486)."""

    if not isinstance(section, dict):
        raise ConfigError("Invalid [chats] configuration: expected a TOML table")
    enabled = section.get("enabled", False)
    if not isinstance(enabled, bool):
        raise ConfigError("chats.enabled must be true or false")
    mode = section.get("mode", "org+json")
    scope = section.get("scope", "project")
    if mode not in CHAT_EXPORT_MODES:
        raise ConfigError(f"chats.mode must be one of {CHAT_EXPORT_MODES}")
    if scope not in CHAT_EXPORT_SCOPES:
        raise ConfigError(f"chats.scope must be one of {CHAT_EXPORT_SCOPES}")
    return {"enabled": enabled, "mode": mode, "scope": scope}


DEFAULT_DEBUG_TRACE_MAX_BYTES = 4 * 1024 * 1024


def _validated_debug_config(section: Any) -> Dict[str, Any]:
    """Validate the [debug] section; invalid values fail loud (#516)."""

    if not isinstance(section, dict):
        raise ConfigError("Invalid [debug] configuration: expected a TOML table")
    enabled = section.get("enabled", False)
    if not isinstance(enabled, bool):
        raise ConfigError("debug.enabled must be true or false")
    trace_path = section.get("trace_path", "")
    if not isinstance(trace_path, str):
        raise ConfigError("debug.trace_path must be a string")
    max_bytes = section.get("max_bytes", DEFAULT_DEBUG_TRACE_MAX_BYTES)
    if isinstance(max_bytes, bool) or not isinstance(max_bytes, int) or max_bytes < 1024:
        raise ConfigError("debug.max_bytes must be an integer >= 1024")
    return {
        "enabled": enabled,
        "trace_path": trace_path,
        "max_bytes": max_bytes,
    }


DEFAULT_OLLAMA_ENDPOINT = "http://localhost:11434/api/chat"

# Use tomllib (Python 3.11+) or fallback to tomli
if sys.version_info >= (3, 11):
    import tomllib
else:
    try:
        import tomli as tomllib
    except ImportError:
        tomllib = None


DEFAULT_CONFIG_TOML = """# Zarathushtra Configuration

[desktop]
# Native desktop appearance. Unknown values fall back to Android's Outrun theme.
theme = "outrun"

[health]
# Health access is permission-gated in the Android and Wear apps. Desktop
# OpenPGP at-rest/E2E protection is optional so Zara can start before keys are
# configured. Add one or more fingerprints, key IDs, or recipient addresses to
# enable interoperable GPG encryption for health Prolog facts and Org exports.
gpg_enabled = false
gpg_recipients = []
gpg_homedir = ""

[daemon]
# ZARA/1 daemon service. Clients (wake listener, CLI, desktop) connect here.
# Empty endpoint falls back to the owner-private IPC socket zara-server uses.
endpoint = ""
# Daemon-synthesized response audio (ZARA/1 audio.output) sample rate. The
# wake client offers this rate during hello negotiation.
audio_output_sample_rate = 24000
# Optional CURVE client keys for authenticated (non-IPC) wake connections.
curve_public_key = ""
curve_secret_key = ""
curve_server_public_key = ""
# Bounded seconds to wait for one daemon turn before returning to listening.
response_timeout = 30.0

[wake]
# Wake word detection settings
model_path = "~/.zarathushtra/models/wake.onnx"
threshold = 0.5
sample_rate = 16000
# Wake phrases that activate the listener (edit-distance fuzzy matched).
# Leave empty to load wake words from Prolog (kb_config:wake_word/1),
# falling back to the built-in defaults.
words = []
# Optional phrases to end conversation mode
stop_phrases = ["goodbye", "bye", "end conversation", "stop conversation", "end session", "stop session"]
# Stop TTS playback when user starts speaking
stop_tts_on_input = true
# Conversation grace after TTS playback (seconds)
silence_duration = 1.5
# Return to passive mode if nobody speaks after a wake word
first_speech_timeout = 5.0
# Hard cap for a single utterance and buffered callback chunks
max_utterance_duration = 30.0
# Abandon an utterance when no microphone frames arrive for this long (#881)
capture_stall_timeout = 5.0
audio_queue_chunks = 32

# Immediate acknowledgement (ZARA-025)
[wake.acknowledgement]
enabled = true
# Default single phrase (kept for backward compatibility)
phrase = "Okay"
# Multiple phrase variants rotated round-robin across turns.
# Cached clips load immediately; missing variants warm in the background under
# $XDG_CACHE_HOME/zarathushtra/acknowledgement-<provider>-<voice>-<phrase>-<hash>.wav
phrases = [
    "Okay", "Sure", "All right", "Got it", "One sec", "One moment",
    "Just a moment", "Give me a second", "Let me see", "Let me check",
    "Let me think", "Checking now", "Thinking", "Hmm, one sec",
    "Right, let me see", "I hear you", "On it", "Let's see",
]
provider = "edge"
voice = "en-US-AriaNeural"
volume = 1.0

[stt]
# Speech-to-Text settings
provider = "faster-whisper"  # or "whisper"
model = "small"
device = "cpu"  # or "cuda" (NVIDIA), "vulkan"/"amd"/"rocm"/"hip" (AMD via whisper.cpp)
threads = 4
# Decode beam width for daemon-side STT (1 = greedy; higher costs more GPU time)
beam_size = 1
# Streaming VAD (Silero) parameters — 512 samples = 32 ms at 16 kHz
vad_threshold = 0.5
min_speech_ms = 128        # ~4 chunks before speech_started
trailing_silence_ms = 320  # ~10 chunks after speech to trigger speech_ended
max_utterance_ms = 30000   # hard cap on utterance length
no_speech_timeout_ms = 5000
pre_speech_buffer_chunks = 10
partial_transcript_ms = 1000  # partial transcription interval

[tts]
# Text-to-Speech settings
provider = "llamacpp"  # "local", "11labs", "edge", "qwen3", or "llamacpp"
model_path = ""
sample_rate = 16000
connect_timeout = 5.0
read_timeout = 20.0
total_timeout = 30.0
# Qwen3 streaming provider (used when provider = "qwen3")
endpoint = "http://localhost:7860"  # or QWEN3_TTS_URL
voice = "demo_speaker0"  # or QWEN3_VOICE
# Streaming phrase pipeline (daemon audio output)
phrase_backlog = 32         # max phrases queued per turn before merge-on-full
pipeline_depth = 2          # phrases synthesized concurrently; publish stays ordered
speaker_queue_blocks = 256  # wake listener playback queue; drops tail when stalled
speaker_prebuffer_blocks = 1   # blocks held before playback starts
speaker_prebuffer_timeout = 0.25  # seconds before a partial prebuffer flushes

[llm]
# LLM provider for agent mode
provider = "ollama"  # "anthropic", "openai", "openrouter", or "ollama"
model = ""  # Leave empty for provider defaults
endpoint = ""
connect_timeout = 5.0
read_timeout = 20.0
total_timeout = 30.0
max_retries = 2
history_limit = 20

# API keys (can also be set via environment variables)
# anthropic_api_key = ""
# openai_api_key = ""
# openrouter_api_key = ""

# Named provider profiles. Each profile may override provider, model,
# endpoint, and api_key; anything omitted falls back to the [llm] settings
# above, then to provider defaults. Select a profile per chat or by name.
#[[llm.profiles]]
# name = "work"
# provider = "anthropic"
# model = "claude-sonnet-4-20250514"
# endpoint = ""
# api_key = ""
#
#[[llm.profiles]]
# name = "free"
# provider = "openrouter"
# model = "openrouter/free"

[agent]
# Conversational agent settings
backend = "langgraph"
# Native Prolog-RLM sidecar (when backend = "prolog_rlm").
prolog_rlm_endpoint = "http://127.0.0.1:18765/zara-runtime/v1"
prolog_rlm_approval_watchdog_seconds = 120.0  # fail the turn when no tool-approval decision arrives
conversation_timeout = 3600  # seconds (60 minutes grace window)
# Short grace period after TTS playback completes before the listener
# returns to passive mode. Keep small so the user can respond quickly.
post_tts_silence_seconds = 2.0
max_steps = 10  # max agentic steps per turn
# System prompt (inline string or filepath)
system_prompt = ""

[latency]
# Structured voice-turn metrics. XDG_STATE_HOME is used when metrics_path is empty.
enabled = true
metrics_path = ""

[latency.budgets]
# Deterministic local fixture gates. Provider LLM latency is report-only.
wake_to_ack_first_audio_p95_ms = 350
speech_end_to_final_transcript_p95_ms = 700
first_text_chunk_to_first_tts_audio_p95_ms = 500
barge_in_to_playback_stop_p95_ms = 200

[prolog]
# Prolog engine settings
main_file = "main.pl"
load_on_startup = true

[hooks]
# User/plugin lifecycle hooks are opt-in. Override-capable advice requires
# a second explicit gate because it may replace canonical runtime behavior.
enabled = false
allow_override = false

[tools]
# Enable/disable LangChain tools
calculator = true
get_current_time = true
bash = true
query_prolog = true
remember = true
recall = true
memory_list = true
forget = true
file_tools = false

[tool_approval]
# Server-owned tools that must pause before execution.
required_tools = []
timeout_seconds = 300.0
max_pending = 8
# Master switch for per-chat approval prompts. When false, chats default to
# running approval-protected tools without prompts unless they carry an
# explicit per-chat override.
approvals_enabled = true

[tasks]
# Long-horizon agent tasks executed as bounded conversation turns.
enabled = true
status_announcements = true
max_concurrent = 2
max_task_steps = 20
wall_clock_minutes = 30.0
step_log_chars = 2000

[coding_agents]
# Harness-agnostic coding agent sessions driven by voice or agent tools.
# Disabled by default: starting external coding agents is an explicit opt-in.
enabled = false
default_harness = "opencode"
max_sessions = 4
command_timeout_seconds = 1200.0
max_output_chars = 20000

# Voice-friendly project aliases mapped to absolute paths:
# [coding_agents.projects]
# zarathushtra = "~/Documents/Projects/Zarathushtra"

# Override built-in harnesses (opencode, claude) or define new ones. Argv
# lists run without a shell; {session} is substituted with the session id
# and the prompt is always appended as the final argument.
# [coding_agents.harnesses.aider]
# interactive = ["aider"]
# headless_prefix = ["aider", "--message"]
# new_session_args = ["--load", "{session}"]
# resume_args = ["--load", "{session}"]

[file_tools]
# Declare file_repository(default, "/absolute/git/worktree") in Prolog config.
# Relative roots use that repository root.
repository = "default"
readable_roots = ["."]
writable_roots = ["."]
max_bytes = 20000
# mode = "sandbox"          # full | sandbox | readonly | ask
# guest_ceiling = "readonly"

[experts]
# ZARA-EXPERT/1 expert tools plus read/write access to expert pack roots.
# The project .zara/experts dir and the user XDG experts dir are honored
# whenever they exist; extra roots add machine-specific canonical libraries.
enabled = true
extra_roots = ["~/.dotfiles/.zara/experts"]

[database]
# Shared SQLite database
path = "~/.local/share/zarathushtra/zara.db"

[todo]
# Todo defaults
default_status = "TODO"
default_duration_minutes = 30

[noaa]
# NOAA weather defaults used by the NOAA plugin
# default_latitude = 39.7456
# default_longitude = -97.0892
# user_agent = "ZarathushtraWeather/1.0 (contact: you@example.com)"

[context]
# Active inference context. Complete turns are truncated or compressed.
strategy = "truncate"
# The budget defaults to the running model's context window. Set max_tokens
# explicitly to pin the budget regardless of the model in use.
# max_tokens = 32000
preserve_recent_turns = 8
summary_max_tokens = 2000
skill_max_tokens = 6000
# Auto-compaction runs between turns (never mid-turn) once usage crosses the
# threshold fraction of the effective budget. The prompt-area meter toggles
# this at runtime; the toggle persists in the daemon state directory.
auto_compact = true
# Fraction of the effective budget that arms auto-compaction. Keep in (0, 1].
auto_compact_threshold = 0.5

[skills]
enabled = true
search_paths = []
# Prolog-native runtime skills (ZARA-SKILL/1). Project .zara/skills and the
# XDG global skills directory are scanned by default; extra roots here are
# additive fallbacks after the project and global roots.
prolog_enabled = true
prolog_search_paths = []
# Repo skill roots (<repo>/.zara/skills and <repo>/skills/runtime) are
# repository content: consulting them executes Prolog directives as Zara's
# user. Keep this false unless you trust the selected repository; roots
# inside the selected repository are dropped unless trusted, wherever
# they were configured.
trust_project_skills = false

[memory]
# Long-term memory settings
provider = "builtin"
enabled = true
persist_directory = "~/.local/share/zarathushtra/chroma"
collection_name = "zara_memory"
embedding_backend = "onnx"
embedding_model = "all-MiniLM-L6-v2"
top_k = 5
max_chars = 1200
summary_max_chars = 4000

[chats]
# File-backed chat export: serialized org/json copies of conversations
# written beside the SQLite store (which stays the source of truth).
# Disabled means zero file writes. Files land in the configured data dir:
# project scope uses <project>/.zara/chats/ (falling back to the global
# root when no project is active), global scope uses ~/.zarathushtra/chats/.
enabled = false
# mode = "org+json"   # org+json | org | json   (only when enabled)
# scope = "project"   # project | global | both  (only when enabled)

[debug]
# Structured chat-path debug trace (#516): appends closed-vocabulary
# Prolog facts plus a JSONL mirror for turn lifecycle, LLM legs, tool
# calls, wire frames, route drops, and client disconnects. Never
# transcript text, prompts, credentials, or audio bytes. Disabled means
# zero file writes. Empty trace_path uses
# $XDG_STATE_HOME/zarathushtra/debug_trace.pl / .jsonl.
enabled = false
trace_path = ""
max_bytes = 4194304

[modules]
# Module/plugin search paths
# Paths can be absolute or relative to home directory (~)
search_paths = [
    "~/.zarathushtra/plugins",
    "~/.zarathushtra/modules",
]

# Modules to auto-load at startup
# Format: ["module_name.py"]
autoload = []

[plugins]
# Generic service-plugin lifecycle bounds. Plugin-owned settings use
# [plugins.<plugin-name>] and are passed only to that plugin.
lifecycle_timeout = 5.0
event_queue_size = 256
max_managed_workers = 8

[api_service]
# Server-side plan execution services behind RuntimeHost (issue #158).
# Providers are declared in kb/server_providers.pl; this section only gates
# them. Device/desktop execution never runs here.
enabled = false
# Declared server providers to keep unreachable on this host.
disabled_providers = []

[pets]
# Desktop pet companion (Zarathushtra Pets)
enabled = false
selected_pet = "zara-default"
scale = 1.0
# reduced_motion: "system" follows OS setting, "on" forces still frames, "off" animates
reduced_motion = "system"
# Position is restored from pet-state.json; these are fallback defaults.
default_x = 100
default_y = 100

[dictate]
# Dictation mode settings
model = "small"
device = "cpu"
workers = 2
# Leave empty to use the canonical defaults in zara.dictate.
stop_phrases = []

"""


class ConfigError(RuntimeError):
    """Raised when a configuration file cannot be loaded or validated."""


class ZaraConfig:
    """
    Configuration manager for Zarathushtra.

    Handles loading, validation, and access to all system configuration.
    Automatically initializes default config if none exists.
    """

    def __init__(self, config_path: Optional[str] = None):
        """
        Initialize configuration.

        Args:
            config_path: Path to config.toml file. If None, uses default location.
        """
        if config_path:
            self.config_dir = Path(config_path).parent
            self.config_file = Path(config_path)
        else:
            # Use XDG_CONFIG_HOME or default to ~/.config
            xdg_config = os.getenv("XDG_CONFIG_HOME")
            if xdg_config:
                self.config_dir = Path(xdg_config) / "zarathushtra"
            else:
                self.config_dir = Path.home() / ".config" / "zarathushtra"

            self.config_file = self.config_dir / "config.toml"

        # Initialize config if needed
        self._ensure_config_exists()

        # Load configuration
        self._config = self._load_config()

    def _ensure_config_exists(self):
        """Create default config file if it doesn't exist."""
        if not self.config_file.exists():
            # Create config directory
            self.config_dir.mkdir(parents=True, exist_ok=True)

            # Write default config
            self.config_file.write_text(DEFAULT_CONFIG_TOML)
            print(f"Initialized default config at: {self.config_file}")

    def _load_config(self) -> Dict[str, Any]:
        """
        Load configuration from TOML file.

        Returns:
            Parsed configuration dict
        """
        if tomllib is None:
            raise ConfigError("TOML support is unavailable; install tomli or use Python 3.11+")

        try:
            with open(self.config_file, "rb") as f:
                config = tomllib.load(f)
        except (OSError, tomllib.TOMLDecodeError) as error:
            raise ConfigError(f"Failed to load config {self.config_file}: {error}") from error

        self._validate_config(config)
        return config

    def _validate_config(self, config: Dict[str, Any]) -> None:
        agent_config = config.get("agent", {})
        if not isinstance(agent_config, dict):
            raise ConfigError("Invalid [agent] configuration: expected a TOML table")
        _validated_chats_config(config.get("chats", {}))
        _validated_debug_config(config.get("debug", {}))
        if agent_config.get("backend", "langgraph") not in {"langgraph", "prolog_rlm", "prolog-rlm"}:
            raise ConfigError("agent.backend must be langgraph or prolog_rlm")
        if agent_config.get("backend", "langgraph") in {"prolog_rlm", "prolog-rlm"}:
            from zara.runtime.prolog_rlm import PrologRLMRuntimeBackend

            watchdog = agent_config.get("prolog_rlm_approval_watchdog_seconds", 120.0)
            if isinstance(watchdog, bool) or not isinstance(watchdog, (int, float)) or watchdog <= 0:
                raise ConfigError("agent.prolog_rlm_approval_watchdog_seconds must be a positive number")
            try:
                PrologRLMRuntimeBackend(
                    agent_config.get("prolog_rlm_endpoint", "http://127.0.0.1:18765/zara-runtime/v1"),
                    principal_id="user:validation",
                    provider=agent_config.get("prolog_rlm_provider"),
                    approval_watchdog_seconds=watchdog,
                )
            except (TypeError, ValueError) as error:
                raise ConfigError(f"Invalid agent.prolog_rlm_endpoint or prolog_rlm_provider: {error}") from error
        desktop_config = config.get("desktop", {})
        if not isinstance(desktop_config, dict):
            raise ConfigError("Invalid [desktop] configuration: expected a TOML table")
        desktop_theme = desktop_config.get("theme", "outrun")
        if not isinstance(desktop_theme, str):
            raise ConfigError("desktop.theme must be a string")

        context_config = config.get("context", {})
        if not isinstance(context_config, dict):
            raise ConfigError("Invalid [context] configuration: expected a TOML table")
        if not isinstance(context_config.get("auto_compact", True), bool):
            raise ConfigError("context.auto_compact must be true or false")
        threshold = context_config.get("auto_compact_threshold", 0.5)
        if (
            isinstance(threshold, bool)
            or not isinstance(threshold, (int, float))
            or not math.isfinite(float(threshold))
            or not 0 < float(threshold) <= 1
        ):
            raise ConfigError(
                "context.auto_compact_threshold must be a fraction greater than 0 and at most 1"
            )

        health_config = config.get("health", {})
        if not isinstance(health_config, dict):
            raise ConfigError("Invalid [health] configuration: expected a TOML table")
        gpg_enabled = health_config.get("gpg_enabled", False)
        if not isinstance(gpg_enabled, bool):
            raise ConfigError("health.gpg_enabled must be true or false")
        recipients = health_config.get("gpg_recipients", [])
        if (
            not isinstance(recipients, list)
            or len(recipients) > 32
            or any(
                not isinstance(recipient, str)
                or not recipient
                or len(recipient) > 256
                or any(ord(character) < 32 or ord(character) == 127 for character in recipient)
                for recipient in recipients
            )
            or len(set(recipients)) != len(recipients)
        ):
            raise ConfigError("health.gpg_recipients must be a unique list of up to 32 bounded strings")
        if gpg_enabled and not recipients:
            raise ConfigError("health.gpg_enabled requires at least one health.gpg_recipients entry")
        homedir = health_config.get("gpg_homedir", "")
        if not isinstance(homedir, str) or len(homedir) > 4096 or "\x00" in homedir:
            raise ConfigError("health.gpg_homedir must be a bounded path string")

        tts_config = config.get("tts", {})
        if not isinstance(tts_config, dict):
            raise ConfigError("Invalid [tts] configuration: expected a TOML table")

        provider = tts_config.get("provider", "llamacpp")
        if provider == "qwen":
            provider = "qwen3"
            tts_config["provider"] = provider

        supported_providers = {"local", "11labs", "edge", "qwen3", "llamacpp"}
        if provider not in supported_providers:
            choices = ", ".join(sorted(supported_providers))
            raise ConfigError(f"Unsupported TTS provider {provider!r}; choose one of: {choices}")

        if provider == "11labs":
            required = ("elevenlabs_api_key", "elevenlabs_voice_id")
            missing = [key for key in required if not tts_config.get(key)]
            if missing:
                fields = ", ".join(f"tts.{key}" for key in missing)
                raise ConfigError(f"11labs TTS requires {fields}")

        llm_config = config.get("llm", {})
        if not isinstance(llm_config, dict):
            raise ConfigError("Invalid [llm] configuration: expected a TOML table")
        llm_provider = llm_config.get("provider", "ollama")
        if llm_provider not in set(SUPPORTED_LLM_PROVIDERS):
            raise ConfigError(
                f"Unsupported LLM provider {llm_provider!r}; choose one of: "
                + ", ".join(SUPPORTED_LLM_PROVIDERS)
            )
        for key in ("connect_timeout", "read_timeout", "total_timeout"):
            value = llm_config.get(key, 1.0)
            if isinstance(value, bool) or not isinstance(value, (int, float)) or value <= 0:
                raise ConfigError(f"llm.{key} must be a positive number")
        for key, minimum in (("max_retries", 0), ("history_limit", 1)):
            value = llm_config.get(key, minimum)
            if isinstance(value, bool) or not isinstance(value, int) or value < minimum:
                raise ConfigError(f"llm.{key} must be an integer of at least {minimum}")
        try:
            validate_llm_profiles(llm_config)
        except ProviderProfileError as error:
            raise ConfigError(str(error)) from None

        hooks_config = config.get("hooks", {})
        if not isinstance(hooks_config, dict):
            raise ConfigError("Invalid [hooks] configuration: expected a TOML table")
        for key in ("enabled", "allow_override"):
            if not isinstance(hooks_config.get(key, False), bool):
                raise ConfigError(f"hooks.{key} must be true or false")

        tools_config = config.get("tools", {})
        if not isinstance(tools_config, dict):
            raise ConfigError("Invalid [tools] configuration: expected a TOML table")
        if not isinstance(tools_config.get("file_tools", False), bool):
            raise ConfigError("tools.file_tools must be true or false")

        approval_config = config.get("tool_approval", {})
        if not isinstance(approval_config, dict):
            raise ConfigError("Invalid [tool_approval] configuration: expected a TOML table")
        required_tools = approval_config.get("required_tools", [])
        if (
            not isinstance(required_tools, list)
            or any(
                not isinstance(name, str)
                or not name
                or len(name) > 128
                or re.fullmatch(r"[A-Za-z0-9_.:-]+", name) is None
                for name in required_tools
            )
            or len(set(required_tools)) != len(required_tools)
        ):
            raise ConfigError(
                "tool_approval.required_tools must be a unique list of bounded names"
            )
        approval_timeout = approval_config.get("timeout_seconds", 300.0)
        if (
            isinstance(approval_timeout, bool)
            or not isinstance(approval_timeout, (int, float))
            or not math.isfinite(float(approval_timeout))
            or approval_timeout <= 0
        ):
            raise ConfigError("tool_approval.timeout_seconds must be a positive number")
        max_pending = approval_config.get("max_pending", 8)
        if (
            isinstance(max_pending, bool)
            or not isinstance(max_pending, int)
            or not 1 <= max_pending <= 64
        ):
            raise ConfigError("tool_approval.max_pending must be an integer from 1 to 64")
        if not isinstance(approval_config.get("approvals_enabled", True), bool):
            raise ConfigError("tool_approval.approvals_enabled must be true or false")

        tasks_config = config.get("tasks", {})
        if not isinstance(tasks_config, dict):
            raise ConfigError("Invalid [tasks] configuration: expected a TOML table")
        if not isinstance(tasks_config.get("enabled", False), bool):
            raise ConfigError("tasks.enabled must be true or false")
        if not isinstance(tasks_config.get("status_announcements", True), bool):
            raise ConfigError("tasks.status_announcements must be true or false")
        max_concurrent = tasks_config.get("max_concurrent", 2)
        if (
            isinstance(max_concurrent, bool)
            or not isinstance(max_concurrent, int)
            or not 1 <= max_concurrent <= 16
        ):
            raise ConfigError("tasks.max_concurrent must be an integer from 1 to 16")
        max_task_steps = tasks_config.get("max_task_steps", 20)
        if (
            isinstance(max_task_steps, bool)
            or not isinstance(max_task_steps, int)
            or not 1 <= max_task_steps <= 1000
        ):
            raise ConfigError("tasks.max_task_steps must be an integer from 1 to 1000")
        wall_clock_minutes = tasks_config.get("wall_clock_minutes", 30.0)
        if (
            isinstance(wall_clock_minutes, bool)
            or not isinstance(wall_clock_minutes, (int, float))
            or not math.isfinite(float(wall_clock_minutes))
            or wall_clock_minutes <= 0
        ):
            raise ConfigError("tasks.wall_clock_minutes must be a positive number")
        step_log_chars = tasks_config.get("step_log_chars", 2000)
        if (
            isinstance(step_log_chars, bool)
            or not isinstance(step_log_chars, int)
            or not 1 <= step_log_chars <= 65536
        ):
            raise ConfigError("tasks.step_log_chars must be an integer from 1 to 65536")

        coding_agents_config = config.get("coding_agents", {})
        if not isinstance(coding_agents_config, dict):
            raise ConfigError(
                "Invalid [coding_agents] configuration: expected a TOML table"
            )
        if not isinstance(coding_agents_config.get("enabled", False), bool):
            raise ConfigError("coding_agents.enabled must be true or false")
        default_harness = coding_agents_config.get("default_harness", "opencode")
        if not isinstance(default_harness, str) or not default_harness:
            raise ConfigError("coding_agents.default_harness must be a non-empty string")
        max_sessions = coding_agents_config.get("max_sessions", 4)
        if (
            isinstance(max_sessions, bool)
            or not isinstance(max_sessions, int)
            or not 1 <= max_sessions <= 16
        ):
            raise ConfigError("coding_agents.max_sessions must be an integer from 1 to 16")
        command_timeout_seconds = coding_agents_config.get(
            "command_timeout_seconds", 1200.0
        )
        if (
            isinstance(command_timeout_seconds, bool)
            or not isinstance(command_timeout_seconds, (int, float))
            or not math.isfinite(float(command_timeout_seconds))
            or command_timeout_seconds <= 0
        ):
            raise ConfigError(
                "coding_agents.command_timeout_seconds must be a positive number"
            )
        max_output_chars = coding_agents_config.get("max_output_chars", 20000)
        if (
            isinstance(max_output_chars, bool)
            or not isinstance(max_output_chars, int)
            or not 1 <= max_output_chars <= 200000
        ):
            raise ConfigError(
                "coding_agents.max_output_chars must be an integer from 1 to 200000"
            )
        projects_config = coding_agents_config.get("projects", {})
        if not isinstance(projects_config, dict):
            raise ConfigError(
                "Invalid [coding_agents.projects] configuration: expected a TOML table"
            )
        for alias, path in projects_config.items():
            if not isinstance(alias, str) or not isinstance(path, str):
                raise ConfigError(
                    "coding_agents.projects must map name strings to path strings"
                )
        harnesses_config = coding_agents_config.get("harnesses", {})
        if not isinstance(harnesses_config, dict):
            raise ConfigError(
                "Invalid [coding_agents.harnesses] configuration: expected a TOML table"
            )
        for name, definition in harnesses_config.items():
            if not isinstance(name, str) or not isinstance(definition, dict):
                raise ConfigError(
                    "coding_agents.harnesses must map harness names to tables"
                )

        file_config = config.get("file_tools", {})
        if not isinstance(file_config, dict):
            raise ConfigError("Invalid [file_tools] configuration: expected a TOML table")
        repository = file_config.get("repository", "default")
        if not isinstance(repository, str) or not repository:
            raise ConfigError("file_tools.repository must be a non-empty string")
        for key in ("readable_roots", "writable_roots"):
            roots = file_config.get(key, ["."])
            if (
                not isinstance(roots, list)
                or not roots
                or any(not isinstance(root, str) or not root for root in roots)
            ):
                raise ConfigError(f"file_tools.{key} must be a non-empty string list")
        max_bytes = file_config.get("max_bytes", DEFAULT_FILE_TOOL_MAX_BYTES)
        if not isinstance(max_bytes, int) or isinstance(max_bytes, bool) or max_bytes < 1:
            raise ConfigError("file_tools.max_bytes must be a positive integer")
        file_mode = file_config.get("mode", DEFAULT_FILE_TOOL_MODE)
        names = _file_access_mode_names()
        if file_mode not in names:
            raise ConfigError(
                "file_tools.mode must be one of: " + ", ".join(names)
            )
        guest_ceiling = file_config.get("guest_ceiling", DEFAULT_FILE_TOOL_GUEST_CEILING)
        if guest_ceiling not in names:
            raise ConfigError(
                "file_tools.guest_ceiling must be one of: " + ", ".join(names)
            )

        plugins_config = config.get("plugins", {})
        if not isinstance(plugins_config, dict):
            raise ConfigError("Invalid [plugins] configuration: expected a TOML table")
        lifecycle_timeout = plugins_config.get("lifecycle_timeout", 5.0)
        if (
            isinstance(lifecycle_timeout, bool)
            or not isinstance(lifecycle_timeout, (int, float))
            or not math.isfinite(float(lifecycle_timeout))
            or lifecycle_timeout <= 0
        ):
            raise ConfigError("plugins.lifecycle_timeout must be a positive number")
        event_queue_size = plugins_config.get("event_queue_size", 256)
        if (
            isinstance(event_queue_size, bool)
            or not isinstance(event_queue_size, int)
            or not 1 <= event_queue_size <= 4096
        ):
            raise ConfigError("plugins.event_queue_size must be an integer from 1 to 4096")
        max_workers = plugins_config.get("max_managed_workers", 8)
        if (
            isinstance(max_workers, bool)
            or not isinstance(max_workers, int)
            or not 1 <= max_workers <= 64
        ):
            raise ConfigError("plugins.max_managed_workers must be an integer from 1 to 64")
        for plugin_name, plugin_config in plugins_config.items():
            if plugin_name in {
                "lifecycle_timeout",
                "event_queue_size",
                "max_managed_workers",
            }:
                continue
            if not isinstance(plugin_config, dict):
                raise ConfigError(f"plugins.{plugin_name} must be a TOML table")

        pets_config = config.get("pets", {})
        if not isinstance(pets_config, dict):
            raise ConfigError("Invalid [pets] configuration: expected a TOML table")
        if not isinstance(pets_config.get("enabled", False), bool):
            raise ConfigError("pets.enabled must be true or false")
        if not isinstance(pets_config.get("selected_pet", "zara-default"), str):
            raise ConfigError("pets.selected_pet must be a string")
        scale = pets_config.get("scale", 1.0)
        if (
            isinstance(scale, bool)
            or not isinstance(scale, (int, float))
            or not math.isfinite(float(scale))
            or float(scale) <= 0
        ):
            raise ConfigError("pets.scale must be a positive number")
        reduced = pets_config.get("reduced_motion", "system")
        if reduced not in {"system", "on", "off"}:
            raise ConfigError("pets.reduced_motion must be 'system', 'on', or 'off'")
        for key, minimum in (("default_x", None), ("default_y", None)):
            value = pets_config.get(key, 100)
            if isinstance(value, bool) or not isinstance(value, int):
                raise ConfigError(f"pets.{key} must be an integer")

        latency_config = config.get("latency", {})
        if not isinstance(latency_config, dict):
            raise ConfigError("Invalid [latency] configuration: expected a TOML table")
        if not isinstance(latency_config.get("enabled", True), bool):
            raise ConfigError("latency.enabled must be true or false")
        metrics_file = latency_config.get("metrics_path", "")
        if not isinstance(metrics_file, str):
            raise ConfigError("latency.metrics_path must be a string")
        budgets = latency_config.get("budgets", {})
        if not isinstance(budgets, dict):
            raise ConfigError("Invalid [latency.budgets] configuration: expected a TOML table")
        allowed_budgets = {
            "wake_to_ack_first_audio_p95_ms",
            "speech_end_to_final_transcript_p95_ms",
            "first_text_chunk_to_first_tts_audio_p95_ms",
            "barge_in_to_playback_stop_p95_ms",
        }
        unknown_budgets = sorted(set(budgets) - allowed_budgets)
        if unknown_budgets:
            raise ConfigError(
                "Unknown latency budget(s): " + ", ".join(unknown_budgets)
            )
        for key, value in budgets.items():
            if (
                isinstance(value, bool)
                or not isinstance(value, (int, float))
                or not math.isfinite(value)
                or value <= 0
            ):
                raise ConfigError(f"latency.budgets.{key} must be a positive number")

    def get(self, section: str, key: str, default: Any = None) -> Any:
        """
        Get configuration value.

        Args:
            section: Config section (e.g., "llm", "agent")
            key: Key within section
            default: Default value if not found

        Returns:
            Configuration value or default
        """
        return self._config.get(section, {}).get(key, default)

    def get_section(self, section: str) -> Dict[str, Any]:
        """
        Get entire configuration section.

        Args:
            section: Section name

        Returns:
            Section dict or empty dict if not found
        """
        return self._config.get(section, {})

    def get_llm_config(self) -> Dict[str, Any]:
        """
        Get LLM configuration with environment variable override.

        Environment variables take precedence over config file.

        Returns:
            LLM configuration dict
        """
        llm_config = self.get_section("llm")

        # Override with environment variables if set
        provider = os.getenv("ZARA_LLM_PROVIDER", llm_config.get("provider", "ollama"))
        model = os.getenv("ZARA_LLM_MODEL", llm_config.get("model", ""))
        endpoint_override = os.getenv("ZARA_LLM_ENDPOINT")
        endpoint = endpoint_override or llm_config.get("endpoint", "")
        if (
            not endpoint_override
            and provider != "ollama"
            and endpoint == DEFAULT_OLLAMA_ENDPOINT
        ):
            endpoint = ""

        # Get API keys from config or environment
        anthropic_key = os.getenv("ANTHROPIC_API_KEY", llm_config.get("anthropic_api_key", ""))
        openai_key = os.getenv("OPENAI_API_KEY", llm_config.get("openai_api_key", ""))
        openrouter_key = os.getenv(
            "OPENROUTER_API_KEY", llm_config.get("openrouter_api_key", "")
        )

        return {
            "provider": provider,
            "model": model if model else None,
            "endpoint": endpoint if endpoint else None,
            "anthropic_api_key": anthropic_key if anthropic_key else None,
            "openai_api_key": openai_key if openai_key else None,
            "openrouter_api_key": openrouter_key if openrouter_key else None,
            "connect_timeout": float(llm_config.get("connect_timeout", 5.0)),
            "read_timeout": float(llm_config.get("read_timeout", 20.0)),
            "total_timeout": float(llm_config.get("total_timeout", 30.0)),
            "max_retries": int(llm_config.get("max_retries", 2)),
            "history_limit": int(llm_config.get("history_limit", 20)),
        }

    def list_llm_profiles(self) -> List[Dict[str, Any]]:
        """Return the default profile plus every ``[[llm.profiles]]`` entry."""
        from .llm_providers import list_llm_profiles as _list_profiles

        return _list_profiles(self.get_section("llm"))

    def get_llm_profile_config(self, name: Optional[str] = None) -> Dict[str, Any]:
        """Resolve one provider profile to a fully-populated llm config dict."""
        from .llm_providers import resolve_llm_profile as _resolve_profile

        return _resolve_profile(self.get_section("llm"), name)

    def get_latency_config(self) -> Dict[str, Any]:
        """Return structured latency metric settings and deterministic budgets."""
        latency_config = self.get_section("latency")
        return {
            "enabled": bool(latency_config.get("enabled", True)),
            "metrics_path": latency_config.get("metrics_path", ""),
            "budgets": dict(latency_config.get("budgets", {})),
        }

    def get_module_search_paths(self) -> List[Path]:
        """
        Get module search paths with expansion.

        Expands ~ and environment variables in paths. Bare relative paths
        resolve against the directory holding the active config file (the
        same rule as other config-relative filepaths), so a repository
        config.toml can reference project-local directories like
        ".zara/plugins" regardless of the daemon's working directory.
        Only returns existing directories.

        Returns:
            List of expanded Path objects
        """
        modules_config = self.get_section("modules")
        search_paths = modules_config.get("search_paths", ["~/.zarathushtra/plugins"])

        expanded_paths = []
        for path_str in search_paths:
            # Expand ~ and environment variables
            expanded = os.path.expanduser(os.path.expandvars(path_str))
            path = Path(expanded)

            # Bare relative paths anchor at the config file's directory
            if not path.is_absolute():
                path = self.config_dir / path

            # Only include existing directories
            if path.exists() and path.is_dir():
                expanded_paths.append(path)
            elif not path.exists():
                # Create directory if it doesn't exist
                try:
                    path.mkdir(parents=True, exist_ok=True)
                    expanded_paths.append(path)
                except Exception:
                    # Skip if we can't create it
                    pass

        return expanded_paths

    def get_plugin_runtime_config(self) -> Dict[str, Any]:
        """Return generic service-plugin lifecycle bounds."""
        plugins_config = self.get_section("plugins")
        return {
            "lifecycle_timeout": float(plugins_config.get("lifecycle_timeout", 5.0)),
            "event_queue_size": int(plugins_config.get("event_queue_size", 256)),
            "max_managed_workers": int(plugins_config.get("max_managed_workers", 8)),
        }

    def get_api_service_config(self) -> Dict[str, Any]:
        """Return the server api_service gate configuration (issue #158)."""
        api_config = self.get_section("api_service")
        enabled = api_config.get("enabled", False)
        if not isinstance(enabled, bool):
            raise ValueError("[api_service].enabled must be a boolean")
        disabled_providers = api_config.get("disabled_providers", [])
        if not isinstance(disabled_providers, list) or not all(
            isinstance(item, str) and item.strip() for item in disabled_providers
        ):
            raise ValueError(
                "[api_service].disabled_providers must be a list of provider ids"
            )
        return {
            "enabled": enabled,
            "disabled_providers": tuple(disabled_providers),
        }

    def get_plugin_config(self, plugin_name: str) -> Dict[str, Any]:
        """Return one external plugin's isolated configuration namespace."""
        plugin_config = self.get_section("plugins").get(plugin_name, {})
        return dict(plugin_config) if isinstance(plugin_config, dict) else {}

    def get_autoload_modules(self) -> List[str]:
        """
        Get list of modules to auto-load.

        Returns:
            List of module file names
        """
        modules_config = self.get_section("modules")
        return modules_config.get("autoload", [])

    def get_hooks_config(self) -> Dict[str, bool]:
        """Return validated lifecycle-hook policy gates."""
        hooks_config = self.get_section("hooks")
        return {
            "enabled": hooks_config.get("enabled", False),
            "allow_override": hooks_config.get("allow_override", False),
        }

    def get_tool_config(self) -> Dict[str, bool]:
        """
        Get tool enable/disable configuration.

        Returns:
            Dict mapping tool names to enabled status
        """
        return self.get_section("tools")

    def get_file_tool_config(self, repo_root: Path) -> Dict[str, Any]:
        file_config = self.get_section("file_tools")

        def expand_roots(key: str) -> List[Path]:
            roots = []
            for value in file_config.get(key, ["."]):
                expanded = Path(os.path.expanduser(os.path.expandvars(value)))
                roots.append(expanded if expanded.is_absolute() else repo_root / expanded)
            return roots

        return {
            "base_dir": repo_root,
            "readable_roots": expand_roots("readable_roots"),
            "writable_roots": expand_roots("writable_roots"),
            "max_bytes": file_config.get("max_bytes", DEFAULT_FILE_TOOL_MAX_BYTES),
            "mode": file_config.get("mode", DEFAULT_FILE_TOOL_MODE),
        }

    def get_file_access_config(self) -> Dict[str, str]:
        """Return the per-chat file access policy defaults (mode + guest ceiling)."""
        file_config = self.get_section("file_tools")
        return {
            "default_mode": file_config.get("mode", DEFAULT_FILE_TOOL_MODE),
            "guest_ceiling": file_config.get("guest_ceiling", DEFAULT_FILE_TOOL_GUEST_CEILING),
        }

    def get_tool_approval_config(self) -> Dict[str, Any]:
        """Return validated server-side tool approval policy."""
        return self.get_section("tool_approval")

    def get_approval_policy_config(self) -> Dict[str, Any]:
        """Return the per-chat approval policy master defaults."""
        approval_config = self.get_section("tool_approval")
        return {
            "approvals_enabled": bool(approval_config.get("approvals_enabled", True)),
        }

    def get_experts_config(self) -> Dict[str, Any]:
        """Return ZARA-EXPERT/1 tool policy and extra canonical expert roots."""
        experts_config = self.get_section("experts")
        return {
            "enabled": bool(experts_config.get("enabled", True)),
            "extra_roots": list(experts_config.get("extra_roots", ["~/.dotfiles/.zara/experts"])),
        }

    def get_chats_config(self) -> Dict[str, Any]:
        """Return validated file-backed chat export settings (issue #486)."""
        return _validated_chats_config(self.get_section("chats"))

    def get_debug_config(self) -> Dict[str, Any]:
        """Return validated chat-path debug trace settings (#516)."""
        return _validated_debug_config(self.get_section("debug"))

    def get_tasks_config(self) -> Dict[str, Any]:
        """Return validated long-horizon task runner settings."""
        tasks_config = self.get_section("tasks")
        return {
            "enabled": bool(tasks_config.get("enabled", False)),
            "status_announcements": bool(
                tasks_config.get("status_announcements", True)
            ),
            "max_concurrent": int(tasks_config.get("max_concurrent", 2)),
            "max_task_steps": int(tasks_config.get("max_task_steps", 20)),
            "wall_clock_minutes": float(tasks_config.get("wall_clock_minutes", 30.0)),
            "step_log_chars": int(tasks_config.get("step_log_chars", 2000)),
        }

    def get_subagents_config(self) -> Dict[str, Any]:
        """Return validated bounded-subagent settings (#647)."""
        subagents_config = self.get_section("subagents")
        return {
            "enabled": bool(subagents_config.get("enabled", False)),
            "max_concurrent": int(subagents_config.get("max_concurrent", 2)),
            "result_max_chars": int(subagents_config.get("result_max_chars", 4000)),
        }

    def get_coding_agents_config(self) -> Dict[str, Any]:
        """Return validated coding-agent session settings."""
        coding_config = self.get_section("coding_agents")
        return {
            "enabled": bool(coding_config.get("enabled", False)),
            "default_harness": str(
                coding_config.get("default_harness", "opencode")
            ),
            "max_sessions": int(coding_config.get("max_sessions", 4)),
            "command_timeout_seconds": float(
                coding_config.get("command_timeout_seconds", 1200.0)
            ),
            "max_output_chars": int(coding_config.get("max_output_chars", 20000)),
            "projects": dict(coding_config.get("projects", {})),
            "harnesses": dict(coding_config.get("harnesses", {})),
        }

    def get_agent_system_prompt(self) -> Optional[str]:
        """
        Get the agent system prompt.

        If the value points to a file, read the prompt from disk.
        """
        agent_config = self.get_section("agent")
        prompt_value = agent_config.get("system_prompt", "")
        if not prompt_value:
            return None

        expanded = os.path.expanduser(os.path.expandvars(str(prompt_value)))
        prompt_path = Path(expanded)
        if "\n" in expanded or "\r" in expanded or len(expanded) > 512:
            # Inline prompt text, not a filesystem path: probing it as one
            # crashes on path-length limits instead of falling through.
            return str(prompt_value)
        try:
            if not prompt_path.is_absolute():
                candidate = self.config_dir / expanded
                if candidate.exists():
                    prompt_path = candidate

            if prompt_path.exists() and prompt_path.is_file():
                try:
                    return prompt_path.read_text(encoding="utf-8")
                except Exception:
                    return str(prompt_value)
        except OSError:
            # The value is not a usable path (long or malformed); treat it as
            # literal prompt text.
            pass

        return str(prompt_value)

    def reload(self):
        """Reload configuration from file."""
        self._config = self._load_config()

    def set_value(self, section: str, key: str, value: Any) -> None:
        """Persist one value into config.toml and the in-memory config.

        Validates the resulting configuration before anything is written;
        on validation failure neither the file nor memory changes.
        """
        previous = self._config
        self._config = {
            **self._config,
            section: {**self._config.get(section, {}), key: value},
        }
        try:
            self._validate_config(self._config)
        except Exception:
            self._config = previous
            raise
        text = self.config_file.read_text()
        self.config_file.write_text(
            _upsert_toml_value(text, section, key, value)
        )


def _format_toml_value(value: Any) -> str:
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, (int, float)):
        return str(value)
    if isinstance(value, str):
        escaped = value.replace("\\", "\\\\").replace('"', '\\"')
        return f'"{escaped}"'
    raise ConfigError(f"Unsupported config value type: {type(value).__name__}")


def _upsert_toml_value(text: str, section: str, key: str, value: Any) -> str:
    formatted = _format_toml_value(value)
    header = re.compile(rf"^\[{re.escape(section)}\]\s*$", re.MULTILINE)
    match = header.search(text)
    if match is None:
        suffix = "" if text.endswith("\n") or not text else "\n"
        return f"{text}{suffix}\n[{section}]\n{key} = {formatted}\n"

    section_start = match.end()
    next_section = re.search(r"^\[", text[section_start:], re.MULTILINE)
    section_end = (
        section_start + next_section.start()
        if next_section is not None
        else len(text)
    )
    body = text[section_start:section_end]
    key_pattern = re.compile(
        rf"([ \t]*){re.escape(key)}[ \t]*=.*$", re.MULTILINE
    )
    key_match = key_pattern.search(body)
    if key_match is not None:
        replacement = f"{key_match.group(1)}{key} = {formatted}"
        updated_body = key_pattern.sub(replacement, body, count=1)
        return text[:section_start] + updated_body + text[section_end:]

    insertion = f"{key} = {formatted}\n"
    if body and not body.endswith("\n"):
        insertion = "\n" + insertion
    return text[:section_end] + insertion + text[section_end:]


# Global config instance
_global_config: Optional[ZaraConfig] = None


def get_config(config_path: Optional[str] = None) -> ZaraConfig:
    """
    Get global configuration instance.

    Args:
        config_path: Optional custom config path (only used on first call)

    Returns:
        ZaraConfig instance
    """
    global _global_config

    if _global_config is None:
        _global_config = ZaraConfig(config_path)

    return _global_config


def init_config(config_path: Optional[str] = None) -> ZaraConfig:
    """
    Initialize configuration system.

    This should be called once at application startup.

    Args:
        config_path: Optional custom config path

    Returns:
        ZaraConfig instance
    """
    global _global_config
    _global_config = ZaraConfig(config_path)
    return _global_config


def load_user_modules(config: Optional[ZaraConfig] = None):
    """
    Load user modules from configured paths.

    Args:
        config: Optional config instance (uses global if None)
    """
    if config is None:
        config = get_config()

    # Get module search paths
    search_paths = config.get_module_search_paths()

    if not search_paths:
        return

    # Import the agent tool loader
    try:
        from .agent.tools.loader import load_plugins
        from .agent.tools.registry import ToolRegistry
    except ImportError:
        # Agent system not available
        return

    # Load plugins from each search path
    for path in search_paths:
        try:
            load_plugins(str(path))
        except Exception as e:
            print(f"Warning: Failed to load modules from {path}: {e}")
