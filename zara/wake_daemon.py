"""Thin daemon voice client for the wake listener.

Wake keeps only physically client-owned responsibilities (wake word
spotting, VAD endpointing, microphone capture, barge-in capture, local
playback). Transcript synthesis, Prolog-first routing, agent turns,
memory, conversation persistence, and TTS synthesis happen daemon-side
over the ZARA/1 ``audio.input.*`` / transcript / assistant / audio output
contract (issue #244). Daemon unavailability fails closed; there is no
private in-process runtime fallback.
"""

from __future__ import annotations

import logging
import queue
import threading
import time
import uuid
from concurrent.futures import ThreadPoolExecutor
from concurrent.futures import TimeoutError as FutureTimeoutError
from typing import Callable, Optional

import numpy as np

from zara.client import ZaraClientState
from zara.runtime import events
from zara.runtime.bridge import RuntimeEventSubscription
from zara.runtime.commands import CancelTurn
from zara.zmq_transport import ZmqZaraClient

logger = logging.getLogger(__name__)

WAKE_AUDIO_OUTPUT_FORMATS = (
    {"codec": "pcm_s16le", "sample_rate": 24000, "channels": 1},
    {"codec": "pcm_s16le", "sample_rate": 16000, "channels": 1},
    {"codec": "pcm_s16le", "sample_rate": 48000, "channels": 1},
)
WAKE_FRAME_BYTES = 1024
CONNECT_TIMEOUT = 10.0
DEFAULT_OPEN_TIMEOUT = 2.0
OPEN_FAILURE_LOG_INTERVAL = 30.0
CHUNK_DROP_LOG_INTERVAL = 5.0


def _default_output_stream_factory(sample_rate: int):
    """Open playback through Pulse/PipeWire first; never probe raw ALSA."""
    from zara.audio import create_pulse_output_stream

    pulse_stream = create_pulse_output_stream(sample_rate, channels=1)
    if pulse_stream is not None:
        return pulse_stream

    import sounddevice as sd

    return sd.OutputStream(
        samplerate=int(sample_rate),
        channels=1,
        dtype="int16",
    )


class WakeDaemonUnavailable(RuntimeError):
    """The Zara daemon is unreachable; wake must fail closed."""


class PcmStreamSpeaker:
    """Client-owned playback sink for daemon audio.output streams.

    One persistent Pulse/PipeWire-routed stream renders raw s16le mono PCM
    delivered by ``audio.output.*`` events. The stream open is time-bounded
    and never raises out of the dispatch path: a failed open logs one
    actionable warning, drops chunks for the affected turns, and retries on
    the next turn start. ``cancel`` drops queued audio immediately so
    barge-in stops playback within the interruption budget.
    """

    def __init__(
        self,
        *,
        stream_factory: Optional[Callable[[int], object]] = None,
        open_timeout: float = DEFAULT_OPEN_TIMEOUT,
        chunk_queue_blocks: int = 256,
        prebuffer_blocks: int = 1,
        prebuffer_timeout: float = 0.25,
    ) -> None:
        self._stream = None
        self._stream_factory = stream_factory or _default_output_stream_factory
        self._open_timeout = max(0.05, float(open_timeout))
        self._open_pool = ThreadPoolExecutor(
            max_workers=1, thread_name_prefix="wake-speaker-open"
        )
        self.open_failures = 0
        self.chunks_dropped = 0
        self.chunks_played = 0
        self.underruns = 0
        self._chunk_queue_blocks = max(1, int(chunk_queue_blocks))
        self._prebuffer_blocks = max(1, int(prebuffer_blocks))
        self._prebuffer_timeout = max(0.0, float(prebuffer_timeout))
        self._held: list = []
        self._first_hold: Optional[float] = None
        self._last_open_failure_log = 0.0
        self._last_drop_log = 0.0
        self._queue: "queue.Queue[Optional[np.ndarray]]" = queue.Queue(
            maxsize=self._chunk_queue_blocks
        )
        self._writer: Optional[threading.Thread] = None
        self._stop = threading.Event()
        self._drain = threading.Event()
        self._drained = threading.Event()
        self._lock = threading.Lock()
        self._sample_rate: Optional[int] = None
        self._open_generation = 0
        self._active_turns: set[str] = set()
        self.on_playback_started: Optional[Callable] = None
        self.on_playback_finished: Optional[Callable] = None
        self.cancelled_turns: list[str] = []
        self.started_turns: list[str] = []
        self.finished_turns: list[str] = []

    @property
    def is_active(self) -> bool:
        return bool(self._active_turns)

    def _ensure_writer(self) -> None:
        if self._writer is None or not self._writer.is_alive():
            self._stop.clear()
            self._writer = threading.Thread(
                target=self._write_loop, name="wake-speaker", daemon=True
            )
            self._writer.start()

    def _open_and_adopt(self, sample_rate: int, generation: int) -> None:
        stream = self._stream_factory(int(sample_rate))
        stream.start()
        superseded: Optional[object] = None
        with self._lock:
            if generation == self._open_generation:
                superseded = self._stream
                self._stream = stream
                self._sample_rate = int(sample_rate)
            else:
                superseded = stream
        target = superseded
        if target is not None:
            try:
                target.close()
            except Exception:
                logger.warning("Speaker stream replace failed", exc_info=True)

    def _log_open_failure(self, sample_rate: int, detail: str) -> None:
        self.open_failures += 1
        now = time.monotonic()
        if now - self._last_open_failure_log < OPEN_FAILURE_LOG_INTERVAL:
            return
        self._last_open_failure_log = now
        logger.warning(
            "Speaker stream open failed for %dHz after %s: %s; "
            "playback stays silent until an open succeeds "
            "(check PulseAudio/PipeWire sink availability)",
            int(sample_rate),
            f"{self._open_timeout:.1f}s",
            detail,
        )

    def _ensure_stream(self, sample_rate: int) -> None:
        with self._lock:
            if self._stream is not None and self._sample_rate == sample_rate:
                return
            generation = self._open_generation
        try:
            self._open_pool.submit(
                self._open_and_adopt, int(sample_rate), generation
            ).result(timeout=self._open_timeout)
        except FutureTimeoutError:
            with self._lock:
                self._open_generation += 1
            self._log_open_failure(
                sample_rate, f"open exceeded {self._open_timeout:.1f}s"
            )
            return
        except Exception as error:
            with self._lock:
                self._open_generation += 1
            self._log_open_failure(
                sample_rate, f"{type(error).__name__}: {error}"
            )
            return
        with self._lock:
            opened = self._stream is not None and self._sample_rate == int(sample_rate)
        if opened:
            self.open_failures = 0

    def _write_loop(self) -> None:
        while not self._stop.is_set():
            try:
                block = self._queue.get(timeout=0.1)
            except queue.Empty:
                if self._active_turns:
                    self.underruns += 1
                continue
            if block is None:
                self._flush_held()
                self._drained.set()
                continue
            self._drained.clear()
            stream = self._stream
            if stream is None or self._stop.is_set():
                continue
            if self._prebuffer_blocks <= 1:
                self._write_block(stream, block)
                continue
            now = time.monotonic()
            with self._lock:
                if self._first_hold is None:
                    self._first_hold = now
                self._held.append(block)
                satisfied = len(self._held) >= self._prebuffer_blocks
                timed_out = now - self._first_hold >= self._prebuffer_timeout
                turn_ended = not self._active_turns
            if satisfied or timed_out or turn_ended:
                self._flush_held()

    def _flush_held(self) -> None:
        stream = self._stream
        with self._lock:
            held = list(self._held)
            self._held.clear()
            self._first_hold = None
        if not held or stream is None:
            return
        for item in held:
            self._write_block(stream, item)

    def _write_block(self, stream, block) -> None:
        try:
            stream.write(block)
        except Exception:
            logger.warning("Speaker write failed", exc_info=True)

    def start(self, **kwargs) -> None:
        turn_id = str(kwargs.get("turn_id") or "")
        self._active_turns.add(turn_id)
        self.started_turns.append(turn_id)
        callback = self.on_playback_started
        if callback is not None:
            try:
                callback()
            except Exception:
                logger.warning("Playback start callback failed", exc_info=True)
        fmt = kwargs.get("format") or {}
        sample_rate = int(fmt.get("sample_rate", 24000))
        self._ensure_stream(sample_rate)
        self._ensure_writer()

    def chunk(self, payload=b"", *, turn_id=None, **kwargs) -> None:
        if turn_id is not None and str(turn_id) not in self._active_turns:
            return
        if self._stream is None:
            self.chunks_dropped += 1
            now = time.monotonic()
            if now - self._last_drop_log >= CHUNK_DROP_LOG_INTERVAL:
                self._last_drop_log = now
                logger.warning(
                    "Speaker stream unavailable; dropping audio chunk for turn %s "
                    "(stream open failed; turn degrades silently)",
                    turn_id or "<unknown>",
                )
            return
        block = np.frombuffer(bytes(payload), dtype="<i2").reshape(-1, 1)
        try:
            self._queue.put_nowait(block)
        except queue.Full:
            self.chunks_dropped += 1
            now = time.monotonic()
            if now - self._last_drop_log >= CHUNK_DROP_LOG_INTERVAL:
                self._last_drop_log = now
                logger.warning(
                    "Speaker playback queue full (%d blocks); dropping audio "
                    "chunk for turn %s (sink stalled beyond the bounded "
                    "playback buffer)",
                    self._chunk_queue_blocks,
                    turn_id or "<unknown>",
                )
            return
        self.chunks_played += 1

    def _queue_sentinel(self) -> None:
        while True:
            try:
                self._queue.put_nowait(None)
                return
            except queue.Full:
                try:
                    self._queue.get_nowait()
                except queue.Empty:
                    continue

    def finish(self, *, turn_id=None, **kwargs) -> None:
        if turn_id is not None:
            self._active_turns.discard(str(turn_id))
            self.finished_turns.append(str(turn_id))
        self._queue_sentinel()
        self._drained.wait(timeout=5.0)
        callback = self.on_playback_finished
        if callback is not None:
            try:
                callback()
            except Exception:
                logger.warning("Playback finish callback failed", exc_info=True)

    def cancel(self, *, turn_id=None, **kwargs) -> None:
        if turn_id is not None:
            self.cancelled_turns.append(str(turn_id))
            self._active_turns.discard(str(turn_id))
        with self._lock:
            self._held.clear()
            self._first_hold = None
        while True:
            try:
                self._queue.get_nowait()
            except queue.Empty:
                return

    def cancel_active(self) -> None:
        for turn_id in list(self._active_turns):
            self.cancel(turn_id=turn_id)

    def close(self) -> None:
        self._stop.set()
        self._queue_sentinel()
        writer = self._writer
        if writer is not None:
            writer.join(timeout=2.0)
            self._writer = None
        self._open_pool.shutdown(wait=False, cancel_futures=True)
        with self._lock:
            if self._stream is not None:
                try:
                    self._stream.close()
                except Exception:
                    pass
                self._stream = None


def utterance_frames(audio: np.ndarray) -> list[bytes]:
    """Convert float32 mono audio into exact s16le protocol frames."""
    mono = audio if audio.ndim == 1 else audio[:, 0]
    mono = np.asarray(mono, dtype=np.float32)
    scaled = np.clip(mono, -1.0, 1.0) * 32767.0
    pcm = scaled.astype("<i2").tobytes()
    frames: list[bytes] = []
    for offset in range(0, len(pcm), WAKE_FRAME_BYTES):
        block = pcm[offset : offset + WAKE_FRAME_BYTES]
        if len(block) < WAKE_FRAME_BYTES:
            block = block + b"\x00" * (WAKE_FRAME_BYTES - len(block))
        frames.append(block)
    return frames


class WakeDaemonClient:
    """Client-owned adapter over :class:`ZmqZaraClient` for wake."""

    def __init__(
        self,
        *,
        client: Optional[ZmqZaraClient] = None,
        client_factory: Optional[Callable[[], ZmqZaraClient]] = None,
        endpoint: Optional[str] = None,
        curve_client=None,
        voice_output=None,
        audio_output_formats=WAKE_AUDIO_OUTPUT_FORMATS,
        connect_timeout: float = CONNECT_TIMEOUT,
    ) -> None:
        self._client = client
        self._client_factory = client_factory
        self._endpoint = endpoint
        self._curve_client = curve_client
        self._voice_output = voice_output
        self._audio_output_formats = audio_output_formats
        self._connect_timeout = connect_timeout
        self._subscription: Optional[RuntimeEventSubscription] = None
        self._pump_thread: Optional[threading.Thread] = None
        self._pump_stop = threading.Event()
        self.on_transcript_partial: list[Callable] = []
        self.on_transcript_final: list[Callable] = []
        self.on_assistant_delta: list[Callable] = []
        self.on_assistant_complete: list[Callable] = []
        self.on_turn_started: list[Callable] = []
        self.on_turn_completed: list[Callable] = []
        self.on_turn_cancelled: list[Callable] = []

    @property
    def client(self) -> ZmqZaraClient:
        if self._client is None:
            raise WakeDaemonUnavailable("wake daemon client is not connected")
        return self._client

    @property
    def audio_output_format(self):
        return self.client.audio_output_format

    def connect(self) -> None:
        try:
            if self._client is None:
                if self._client_factory is not None:
                    self._client = self._client_factory()
                else:
                    self._client = ZmqZaraClient(
                        self._endpoint,
                        curve_client=self._curve_client,
                        voice_output=self._voice_output,
                        audio_output_formats=list(self._audio_output_formats),
                    )
            self._client.start().result(timeout=self._connect_timeout)
        except WakeDaemonUnavailable:
            raise
        except BaseException as error:
            self._client = None
            raise WakeDaemonUnavailable(
                f"Could not reach the Zara daemon: {error}"
            ) from error
        try:
            self.client.open_conversation()
            self._subscription = self.client.subscribe(maxsize=256)
        except BaseException as error:
            self._client = None
            raise WakeDaemonUnavailable(
                f"Could not open a Zara daemon conversation: {error}"
            ) from error

    def ensure_connected(self, *, max_attempts: int = 4) -> None:
        if self._client is not None and self._client.state is ZaraClientState.READY:
            return
        try:
            reconnect_future = self.client.reconnect_with_backoff(
                max_attempts=max_attempts
            )
            reconnect_future.result(timeout=self._connect_timeout)
        except BaseException as error:
            raise WakeDaemonUnavailable(
                f"Lost the Zara daemon and could not reconnect: {error}"
            ) from error
        self._subscription = self.client.subscribe(maxsize=256)

    def start_pump(self) -> None:
        if self._pump_thread is not None:
            return
        self._pump_stop.clear()
        self._pump_thread = threading.Thread(
            target=self._pump_loop, name="wake-daemon-events", daemon=True
        )
        self._pump_thread.start()

    def stop_pump(self, timeout: float = 2.0) -> None:
        self._pump_stop.set()
        thread = self._pump_thread
        if thread is not None:
            thread.join(timeout)
            self._pump_thread = None

    def _pump_loop(self) -> None:
        while not self._pump_stop.is_set():
            try:
                self._drain_once()
            except Exception:
                logger.warning("Wake daemon event dispatch failed", exc_info=True)
            self._pump_stop.wait(0.05)

    def _drain_once(self, limit: int = 32) -> None:
        if self._subscription is None:
            if self._client is None:
                return
            try:
                self._subscription = self._client.subscribe(maxsize=256)
            except Exception:
                logger.warning("Wake daemon subscription failed", exc_info=True)
                return
        subscription = self._subscription
        for _ in range(limit):
            try:
                envelope = subscription.get_nowait()
            except queue.Empty:
                return
            self._dispatch(envelope.event)

    async def dispatch_events(self, limit: int = 32) -> None:
        self._drain_once(limit=limit)

    def _dispatch(self, event: events.RuntimeEvent) -> None:
        try:
            if type(event) is events.VoiceTranscriptPartial:
                for handler in self.on_transcript_partial:
                    handler(event)
            elif type(event) is events.VoiceTranscriptFinal:
                for handler in self.on_transcript_final:
                    handler(event)
            elif type(event) is events.AssistantDelta:
                for handler in self.on_assistant_delta:
                    handler(event)
            elif type(event) is events.AssistantComplete:
                for handler in self.on_assistant_complete:
                    handler(event)
            elif type(event) is events.TurnStarted:
                for handler in self.on_turn_started:
                    handler(event)
            elif type(event) is events.AgentCompleted:
                for handler in self.on_turn_completed:
                    handler(event)
            elif type(event) is events.TurnCancelled:
                for handler in self.on_turn_cancelled:
                    handler(event)
        except Exception:
            logger.warning(
                "Wake event handler failed for %s", type(event).__name__, exc_info=True
            )

    def submit_cancel(self, turn_id: str) -> None:
        """Send canonical turn cancellation for a daemon-side turn."""
        if not turn_id:
            return
        try:
            self.client.submit(CancelTurn(turn_id=turn_id))
        except Exception:
            logger.warning("Failed to submit turn cancellation", exc_info=True)

    async def stream_utterance(self, audio: np.ndarray, *, trace_id: str) -> str:
        """Stream one collected utterance to the daemon and commit it."""
        stream_id = uuid.uuid4().hex
        client = self.client
        client.start_audio_input(stream_id, trace_id=trace_id)
        for seq, frame in enumerate(utterance_frames(audio)):
            client.send_audio_input(stream_id, seq=seq, pcm=frame, trace_id=trace_id)
        client.commit_audio_input(stream_id, trace_id=trace_id)
        return stream_id

    def cancel_utterance(self, stream_id: str, *, trace_id: Optional[str] = None) -> None:
        try:
            self.client.cancel_audio_input(stream_id, trace_id=trace_id)
        except Exception:
            logger.warning("Failed to cancel wake audio stream", exc_info=True)

    def close(self) -> None:
        self.stop_pump()
        client = self._client
        self._client = None
        self._subscription = None
        if client is not None:
            try:
                client.close(timeout=2.0)
            except Exception:
                logger.warning("Wake daemon client close failed", exc_info=True)
