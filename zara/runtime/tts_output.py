"""Daemon-side TTS output bridge producing ZARA/1 audio.output streams.

The bridge subscribes to a principal's runtime event bus, cuts assistant
output into phrase-sized synthesis units, decodes provider audio to raw
s16le mono PCM at the negotiated output rate, and publishes
``AudioOutputStarted/Chunk/Finished`` runtime events for the gateway to
carry to voice-capable clients. Clients own playback; the daemon owns
synthesis (issue #132 design).

ZARA-028 (Forgejo #400) pipeline contracts: bounded per-phrase backlog
with merge-on-full, pipelined synthesis ([tts].pipeline_depth) with
strictly ordered publication, first-phrase-to-first-audio durations in
``first_audio_samples``, and the deterministic p95 gate in
``scripts/benchmark-tts-phrase.py`` wired into ``scripts/test-streaming-tts.sh``.
"""

from __future__ import annotations

import asyncio
import io
import logging
import re
import threading
import time
import wave
from dataclasses import dataclass, field
from collections import deque
from typing import Callable, Optional

from zara.runtime import events

logger = logging.getLogger(__name__)

_PHRASE_END = re.compile(r"([^.\n!?…]*[.\n!?…]+)\s+")
_SENTINEL = object()
_END = object()

_TTS_ERROR_TEXT_LIMIT = 200
_URL_PATTERN = re.compile(r"\b(?:wss?|https?)://\S+", re.IGNORECASE)
_SECRET_PATTERN = re.compile(
    r"(?i)\b(bearer|api[_-]?key|apikey|access[_-]?token|auth[_-]?token|token|"
    r"secret|password|passwd|authorization)\b(\s*[=:]\s*)\S+"
)


def _safe_error_text(text) -> str:
    collapsed = " ".join(str(text or "").split())
    redacted = _URL_PATTERN.sub("<redacted-url>", collapsed)
    redacted = _SECRET_PATTERN.sub(
        lambda match: f"{match.group(1)}{match.group(2)}<redacted>", redacted
    )
    if len(redacted) > _TTS_ERROR_TEXT_LIMIT:
        redacted = redacted[: _TTS_ERROR_TEXT_LIMIT - 3] + "..."
    return redacted


@dataclass
class _TurnAudio:
    turn_id: str
    conversation_id: Optional[str]
    stream_id: str
    buffer: str = ""
    queue: asyncio.Queue = field(default_factory=asyncio.Queue)
    task: Optional[asyncio.Task] = None
    workers: set = field(default_factory=set)
    chunk_queues: dict = field(default_factory=dict)
    next_sequence: int = 0
    input_closed: bool = False
    last_sequence: int = -1
    cancelled: bool = False
    started: bool = False
    inflight: int = 0
    engine_failed: bool = False
    failure_reported: bool = False
    first_phrase_at: Optional[float] = None


class TtsOutputBridge:
    """Synthesize assistant output and publish raw PCM audio events."""

    def __init__(
        self,
        *,
        subscription,
        publish: Callable[[events.RuntimeEvent], object],
        engine_factory: Callable[[], object],
        sample_rate: int = 24000,
        poll_interval: float = 0.05,
        phrase_backlog: int = 32,
        pipeline_depth: int = 2,
    ) -> None:
        self._subscription = subscription
        self._publish = publish
        self._engine_factory = engine_factory
        self._engine: Optional[object] = None
        self._sample_rate = int(sample_rate)
        self._poll_interval = poll_interval
        self._phrase_backlog = max(1, int(phrase_backlog))
        self._pipeline_depth = max(1, int(pipeline_depth))
        if self._phrase_backlog < self._pipeline_depth - 1:
            raise ValueError(
                "phrase_backlog must be >= pipeline_depth - 1 so every "
                "synthesis worker can receive the end-of-input sentinel: "
                f"phrase_backlog={self._phrase_backlog}, "
                f"pipeline_depth={self._pipeline_depth}"
            )
        self.first_audio_samples: deque[float] = deque(maxlen=512)
        self._turns: dict[str, _TurnAudio] = {}
        self._tasks: set[asyncio.Task] = set()
        self._stop_event = threading.Event()
        self._thread: Optional[threading.Thread] = None
        self._loop: Optional[asyncio.AbstractEventLoop] = None
        self._mp3_warned = False

    def _get_engine(self, state: _TurnAudio):
        if self._engine is not None:
            return self._engine
        if state.engine_failed:
            return None
        try:
            self._engine = self._engine_factory()
        except Exception as error:
            state.engine_failed = True
            logger.warning(
                "TTS engine unavailable for turn %s: %s", state.turn_id, error
            )
            self._record_turn_failure(state, f"engine unavailable: {error}")
            return None
        return self._engine

    def _record_turn_failure(self, state: _TurnAudio, detail: str) -> None:
        if state.failure_reported or state.cancelled:
            return
        state.failure_reported = True
        safe = _safe_error_text(detail) or "provider returned no audio"
        provider = getattr(self._engine, "provider", None)
        provider = provider if isinstance(provider, str) and provider else "unknown"
        reason = f"Voice output failed ({provider}): {safe}"
        if provider == "edge":
            reason += " — say 'normal mode' for local voice output"
        logger.error("TTS output failed for turn %s: %s", state.turn_id, reason)
        self._publish(
            events.RuntimeError(
                turn_id=state.turn_id,
                conversation_id=state.conversation_id,
                reason=reason,
                label="tts-output",
            )
        )

    @property
    def sample_rate(self) -> int:
        return self._sample_rate

    def reset_engine(self) -> None:
        """Drop the cached engine so the next phrase rebuilds it.

        Provider switches (voice profile changes) write fresh config;
        rebuilding here is what makes the switch apply to live turns.
        The outgoing engine is disposed instead of silently dropped so
        its provider session does not leak per voice switch.
        """
        engine = self._engine
        self._engine = None
        if engine is not None:
            self._dispose_engine(engine)

    def _dispose_engine(self, engine) -> None:
        loop = self._loop
        if loop is not None and not loop.is_closed():
            try:
                asyncio.run_coroutine_threadsafe(
                    self._close_engine(engine), loop
                )
                return
            except RuntimeError:
                pass
        try:
            asyncio.run(self._close_engine(engine))
        except Exception:
            logger.warning("TTS engine disposal failed", exc_info=True)

    async def _close_engine(self, engine) -> None:
        close = getattr(engine, "close", None)
        if close is None:
            return
        try:
            await close()
        except Exception:
            logger.warning("TTS engine disposal failed", exc_info=True)

    def start(self) -> None:
        if self._thread is not None and self._thread.is_alive():
            return
        self._stop_event.clear()
        self._thread = threading.Thread(
            target=self._run_thread, name="zara-tts-output", daemon=True
        )
        self._thread.start()

    def stop(self, timeout: float = 5.0) -> None:
        self._stop_event.set()
        thread = self._thread
        if thread is not None:
            thread.join(timeout)
            self._thread = None

    def _run_thread(self) -> None:
        asyncio.run(self._main())

    async def _main(self) -> None:
        self._loop = asyncio.get_running_loop()
        try:
            while not self._stop_event.is_set():
                drained = False
                for envelope in _drain(self._subscription, limit=32):
                    drained = True
                    try:
                        await self.handle_event(envelope.event)
                    except Exception:
                        logger.warning(
                            "TTS output bridge failed to handle %s",
                            type(envelope.event).__name__,
                            exc_info=True,
                        )
                await self._wait_for_tasks(
                    timeout=self._poll_interval if not drained else 0
                )
            await self.cancel_all(reason="bridge stopped")
        finally:
            self._loop = None

    async def _wait_for_tasks(self, timeout: float) -> None:
        if not self._tasks:
            if timeout > 0:
                await asyncio.sleep(timeout)
            return
        done, pending = await asyncio.wait(
            list(self._tasks), timeout=timeout
        )
        for task in done:
            self._tasks.discard(task)
            error = task.exception()
            if error is not None and not isinstance(error, asyncio.CancelledError):
                logger.warning("TTS synthesis task failed: %s", error)

    async def wait_for_idle(self, timeout: float = 5.0) -> None:
        """Wait until every turn's phrase queue is drained and no
        synthesis is in flight. Tasks that merely wait for the next
        phrase do not block settlement."""

        async def _settled() -> None:
            while True:
                busy = [
                    state
                    for state in list(self._turns.values())
                    if not state.cancelled
                    and (
                        not state.queue.empty()
                        or state.inflight > 0
                        or bool(state.chunk_queues)
                    )
                ]
                if not busy:
                    return
                await asyncio.sleep(0.01)

        await asyncio.wait_for(_settled(), timeout)

    async def cancel_all(self, reason: str) -> None:
        for state in list(self._turns.values()):
            await self._cancel_turn_state(state)
        self._turns.clear()

    async def handle_event(self, event: events.RuntimeEvent) -> None:
        if type(event) is events.AssistantDelta:
            state = self._state_for(event)
            state.buffer += event.text
            for phrase in self._cut_phrases(state):
                self._enqueue_phrase(state, phrase)
            self._ensure_task(state)
        elif type(event) is events.AssistantComplete:
            state = self._state_for(event)
            remainder = state.buffer.strip()
            state.buffer = ""
            if remainder:
                self._enqueue_phrase(state, remainder)
            await state.queue.put(_SENTINEL)
            self._ensure_task(state)
        elif type(event) is events.TurnCancelled:
            state = self._turns.pop(event.turn_id, None)
            if state is not None:
                await self._cancel_turn_state(state)
        elif type(event) in {events.AgentFailed, events.TurnFailed}:
            state = self._turns.pop(event.turn_id, None)
            if state is not None:
                await self._cancel_turn_state(state)

    def _state_for(self, event) -> _TurnAudio:
        state = self._turns.get(event.turn_id)
        if state is None:
            state = _TurnAudio(
                turn_id=event.turn_id,
                conversation_id=event.conversation_id,
                stream_id=f"tts-{event.turn_id}",
                queue=asyncio.Queue(maxsize=self._phrase_backlog),
            )
            self._turns[event.turn_id] = state
        return state

    def _ensure_task(self, state: _TurnAudio) -> None:
        if state.task is None or state.task.done():
            if state.cancelled:
                return
            state.task = asyncio.create_task(self._synthesize_turn(state))
            self._tasks.add(state.task)

    @staticmethod
    def _cut_phrases(state: _TurnAudio) -> list[str]:
        phrases: list[str] = []
        while True:
            match = _PHRASE_END.match(state.buffer)
            if match is None:
                break
            phrase = match.group(1).strip()
            state.buffer = state.buffer[match.end():]
            if phrase:
                phrases.append(phrase)
        return phrases

    def _enqueue_phrase(self, state: _TurnAudio, phrase: str) -> None:
        if state.first_phrase_at is None:
            state.first_phrase_at = time.monotonic()
        while True:
            try:
                state.queue.put_nowait(phrase)
                return
            except asyncio.QueueFull:
                pass
            try:
                tail = state.queue.get_nowait()
            except asyncio.QueueEmpty:
                continue
            phrase = f"{tail} {phrase}"

    async def _synthesize_turn(self, state: _TurnAudio) -> None:
        workers = []
        try:
            for _ in range(self._pipeline_depth):
                worker = asyncio.create_task(self._synthesis_worker(state))
                workers.append(worker)
                state.workers.add(worker)
            completed = await self._publish_in_order(state)
            if completed:
                self._publish(
                    events.AudioOutputFinished(
                        turn_id=state.turn_id,
                        conversation_id=state.conversation_id,
                        stream_id=state.stream_id,
                    )
                )
        except asyncio.CancelledError:
            raise
        finally:
            for worker in workers:
                worker.cancel()
            await asyncio.gather(*workers, return_exceptions=True)
            state.workers.clear()
            state.chunk_queues.clear()
            if self._turns.get(state.turn_id) is state:
                self._turns.pop(state.turn_id, None)

    async def _synthesis_worker(self, state: _TurnAudio) -> None:
        try:
            while True:
                phrase = await state.queue.get()
                if phrase is _SENTINEL:
                    if not state.input_closed:
                        state.input_closed = True
                        state.last_sequence = state.next_sequence - 1
                        for _ in range(self._pipeline_depth - 1):
                            state.queue.put_nowait(_SENTINEL)
                    return
                if state.cancelled:
                    return
                await self._synthesize_one(state, phrase)
        except asyncio.CancelledError:
            raise

    async def _synthesize_one(self, state: _TurnAudio, phrase: str) -> None:
        sequence = state.next_sequence
        state.next_sequence += 1
        chunks: asyncio.Queue = asyncio.Queue()
        state.chunk_queues[sequence] = chunks
        state.inflight += 1
        try:
            await self._synthesize_phrase(state, phrase, chunks)
        finally:
            state.inflight -= 1

    async def _publish_in_order(self, state: _TurnAudio) -> bool:
        sequence = 0
        while True:
            if state.cancelled:
                return False
            if state.input_closed and sequence > state.last_sequence:
                return True
            chunks = state.chunk_queues.get(sequence)
            if chunks is None:
                await asyncio.sleep(0.001)
                continue
            item = await chunks.get()
            if item is _END:
                state.chunk_queues.pop(sequence, None)
                sequence += 1
                continue
            if state.cancelled:
                return False
            if not state.started:
                state.started = True
                if state.first_phrase_at is not None:
                    self.first_audio_samples.append(
                        time.monotonic() - state.first_phrase_at
                    )
                self._publish(
                    events.AudioOutputStarted(
                        turn_id=state.turn_id,
                        conversation_id=state.conversation_id,
                        stream_id=state.stream_id,
                        sample_rate=self._sample_rate,
                        channels=1,
                    )
                )
            self._publish(
                events.AudioOutputChunk(
                    turn_id=state.turn_id,
                    conversation_id=state.conversation_id,
                    stream_id=state.stream_id,
                    pcm=item,
                )
            )

    async def _synthesize_phrase(
        self, state: _TurnAudio, phrase: str, chunks: asyncio.Queue
    ) -> None:
        try:
            engine = self._get_engine(state)
            if engine is None:
                return
            stream = engine.synthesize_stream(phrase)
            async for chunk in stream:
                if state.cancelled:
                    return
                if getattr(chunk, "error", None) or not chunk.audio:
                    if getattr(chunk, "error", None):
                        logger.warning(
                            "TTS synthesis error for turn %s: %s",
                            state.turn_id,
                            chunk.error,
                        )
                        self._record_turn_failure(state, chunk.error)
                    continue
                pcm = await asyncio.to_thread(
                    self._decode_to_pcm, chunk.audio, chunk.audio_format
                )
                if not pcm or state.cancelled:
                    continue
                chunks.put_nowait(pcm)
        except asyncio.CancelledError:
            raise
        except Exception as error:
            logger.warning(
                "TTS synthesis failed for turn %s: %s", state.turn_id, error
            )
            self._record_turn_failure(state, str(error))
        finally:
            chunks.put_nowait(_END)

    async def _cancel_turn_state(self, state: _TurnAudio) -> None:
        state.cancelled = True
        if state.task is not None and not state.task.done():
            state.task.cancel()
            try:
                await state.task
            except asyncio.CancelledError:
                pass
            self._tasks.discard(state.task)
        for worker in list(state.workers):
            worker.cancel()
        if state.workers:
            await asyncio.gather(*state.workers, return_exceptions=True)
            state.workers.clear()

    def _decode_to_pcm(self, audio: bytes, audio_format: str) -> bytes:
        audio_format = (audio_format or "").lower()
        if audio_format == "pcm":
            return audio
        if audio_format == "wav":
            return _decode_wav(audio, self._sample_rate)
        if audio_format == "mp3":
            pcm = _decode_with_ffmpeg(audio, self._sample_rate)
            if not pcm and not self._mp3_warned:
                self._mp3_warned = True
                logger.warning(
                    "MP3 decoding unavailable (ffmpeg missing or failed); "
                    "audio output for this provider is dropped"
                )
            return pcm
        logger.warning("Unsupported TTS audio format: %s", audio_format)
        return b""


def _drain(subscription, limit: int):
    drained = 0
    while drained < limit:
        try:
            yield subscription.get_nowait()
        except Exception:
            return
        drained += 1


def _decode_wav(audio: bytes, target_rate: int) -> bytes:
    try:
        with wave.open(io.BytesIO(audio), "rb") as handle:
            channels = handle.getnchannels()
            sampwidth = handle.getsampwidth()
            rate = handle.getframerate()
            frames = handle.readframes(handle.getnframes())
    except Exception as error:
        logger.warning("WAV decoding failed: %s", error)
        return b""
    if sampwidth != 2:
        logger.warning("Unsupported WAV sample width: %s", sampwidth)
        return b""
    import numpy as np

    samples = np.frombuffer(frames, dtype="<i2").astype(np.float32)
    if channels > 1:
        samples = samples.reshape(-1, channels).mean(axis=1)
    if rate != target_rate and samples.size:
        duration = samples.size / float(rate)
        target_length = max(1, int(duration * target_rate))
        positions = np.linspace(0, samples.size - 1, target_length)
        samples = np.interp(positions, np.arange(samples.size), samples)
    return np.clip(samples, -32768, 32767).astype("<i2").tobytes()


def _decode_with_ffmpeg(audio: bytes, target_rate: int) -> bytes:
    try:
        import subprocess

        result = subprocess.run(
            [
                "ffmpeg",
                "-loglevel",
                "error",
                "-i",
                "pipe:0",
                "-f",
                "s16le",
                "-acodec",
                "pcm_s16le",
                "-ac",
                "1",
                "-ar",
                str(target_rate),
                "pipe:1",
            ],
            input=audio,
            capture_output=True,
            timeout=30,
        )
    except FileNotFoundError:
        return b""
    except Exception as error:
        logger.warning("ffmpeg decode failed: %s", error)
        return b""
    if result.returncode != 0:
        return b""
    return result.stdout
