"""TTS provider contracts and lifecycle management."""

import asyncio
import os
import subprocess
import tempfile
from dataclasses import dataclass
from pathlib import Path
from typing import AsyncIterator, Optional

from .qwen import Qwen3TTSClient


@dataclass(frozen=True)
class SynthesisResult:
    provider: str
    success: bool
    audio: bytes = b""
    audio_format: Optional[str] = None
    error: Optional[str] = None
    cancelled: bool = False


@dataclass(frozen=True)
class PlaybackResult:
    provider: str
    success: bool
    error: Optional[str] = None
    cancelled: bool = False


@dataclass(frozen=True)
class StreamChunk:
    """A chunk of streamed audio with metadata."""
    provider: str
    audio: bytes
    audio_format: str
    first_chunk: bool = False
    error: Optional[str] = None


def supports_streaming(provider: str) -> bool:
    """Return True if ``provider`` supports streaming synthesis."""
    return provider in {"11labs", "edge", "qwen3"}


class TTSEngine:
    def __init__(self, provider: str = "llamacpp", config: Optional[dict] = None):
        self.provider = "qwen3" if provider == "qwen" else provider
        self.config = config or {}
        self.qwen3_client = None
        self._qwen3_stream_client = None
        self._qwen3_stream_refs = 0
        self._qwen3_stream_dirty = False
        tts_config = self.config.get("tts", {}) or {}
        self.total_timeout = float(tts_config.get("total_timeout", 30.0))
        self.connect_timeout = float(tts_config.get("connect_timeout", 5.0))
        self.read_timeout = float(tts_config.get("read_timeout", 20.0))

        if self.provider == "local":
            self._init_local()
        elif self.provider == "11labs":
            self._init_elevenlabs()
        elif self.provider == "edge":
            self._init_edge()
        elif self.provider == "qwen3":
            self._init_qwen3()
        elif self.provider == "llamacpp":
            self._init_llamacpp()
        else:
            raise ValueError(f"Unknown TTS provider: {self.provider}")

    def _init_local(self) -> None:
        if subprocess.run(["which", "piper"], capture_output=True).returncode == 0:
            self.local_engine = "piper"
            self.piper_model = (self.config.get("tts", {}) or {}).get(
                "model_path",
                "~/.local/share/piper/en_US-lessac-medium.onnx",
            )
        else:
            self.local_engine = "espeak"

    def _init_elevenlabs(self) -> None:
        tts_config = self.config.get("tts", {}) or {}
        if not tts_config.get("elevenlabs_api_key"):
            raise ValueError("tts.elevenlabs_api_key missing in config")
        if not tts_config.get("elevenlabs_voice_id"):
            raise ValueError("tts.elevenlabs_voice_id missing in config")
        output_format = tts_config.get("elevenlabs_output_format", "mp3_44100_128")
        if not str(output_format).startswith("mp3"):
            raise ValueError("Only MP3 ElevenLabs output is currently playable")

    def _init_edge(self) -> None:
        import edge_tts

        self.edge_tts = edge_tts
        self.voice = (self.config.get("tts", {}) or {}).get(
            "edge_voice", "en-US-GuyNeural"
        )

    def _init_qwen3(self) -> None:
        tts_config = self.config.get("tts", {}) or {}
        self.qwen3_url = tts_config.get(
            "endpoint", os.getenv("QWEN3_TTS_URL", "http://localhost:7860")
        )
        self.qwen3_voice = tts_config.get("voice", os.getenv("QWEN3_VOICE", "zara"))

    def _init_llamacpp(self) -> None:
        tts_config = self.config.get("tts", {}) or {}
        self.llamacpp_binary = str(tts_config.get("llamacpp_binary", "llama-tts"))
        self.llamacpp_model = str(
            tts_config.get(
                "llamacpp_model",
                "~/.cache/zara/tts/pocket-tts/pocket-tts-en.gguf",
            )
        )
        self.llamacpp_mmproj = str(
            tts_config.get(
                "llamacpp_mmproj",
                "~/.cache/zara/tts/pocket-tts/mmproj-pocket-tts-en.gguf",
            )
        )
        self.llamacpp_ngl = str(tts_config.get("llamacpp_ngl", 12))
        self.llamacpp_speaker = tts_config.get("llamacpp_speaker")

    async def synthesize_async(self, text: str) -> SynthesisResult:
        if not text or not text.strip():
            return self._failure("Text is empty")

        try:
            audio, audio_format = await asyncio.wait_for(
                self._synthesize_provider(text),
                timeout=self.total_timeout,
            )
        except asyncio.TimeoutError:
            return self._failure(
                f"Synthesis timed out after {self.total_timeout:g} seconds"
            )
        except asyncio.CancelledError:
            return self._failure("Synthesis cancelled", cancelled=True)
        except Exception as error:
            return self._failure(str(error))

        if not audio:
            return self._failure("Provider returned empty audio")
        if not self._valid_audio(audio, audio_format):
            return self._failure(f"Provider returned invalid {audio_format.upper()} audio")
        return SynthesisResult(
            provider=self.provider,
            success=True,
            audio=audio,
            audio_format=audio_format,
        )

    def synthesize(self, text: str) -> SynthesisResult:
        return asyncio.run(self.synthesize_async(text))

    async def synthesize_stream(self, text: str) -> AsyncIterator[StreamChunk]:
        """Stream audio chunks as they arrive from the provider.

        Falls back to a single non-streaming chunk for providers that
        do not support streaming (local, qwen3). The first chunk is
        flagged so the caller can begin playback immediately.
        """
        if not text or not text.strip():
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="mp3" if self.provider in {"11labs", "edge"} else "wav",
                error="Text is empty",
            )
            return

        if self.provider == "11labs":
            async for chunk in self._stream_elevenlabs(text):
                yield chunk
            return

        if self.provider == "edge":
            async for chunk in self._stream_edge(text):
                yield chunk
            return

        if self.provider == "qwen3":
            async for chunk in self._stream_qwen3(text):
                yield chunk
            return

        # Non-streaming providers: synthesise then emit one chunk.
        try:
            audio, audio_format = await asyncio.wait_for(
                self._synthesize_provider(text),
                timeout=self.total_timeout,
            )
        except asyncio.TimeoutError:
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="wav",
                error=f"Synthesis timed out after {self.total_timeout:g} seconds",
            )
            return
        except asyncio.CancelledError:
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="wav",
                error="Synthesis cancelled",
            )
            return
        except Exception as error:
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="wav",
                error=str(error),
            )
            return

        if not audio or not self._valid_audio(audio, audio_format):
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format=audio_format,
                error="Provider returned empty or invalid audio",
            )
            return

        yield StreamChunk(
            provider=self.provider,
            audio=audio,
            audio_format=audio_format,
            first_chunk=True,
        )

    async def _synthesize_provider(self, text: str) -> tuple[bytes, str]:
        if self.provider == "local":
            return await self._synthesize_local(text)
        if self.provider == "11labs":
            return await self._synthesize_elevenlabs(text)
        if self.provider == "edge":
            return await self._synthesize_edge(text)
        if self.provider == "qwen3":
            return await self._synthesize_qwen3(text)
        if self.provider == "llamacpp":
            return await self._synthesize_llamacpp(text)
        raise RuntimeError(f"Unsupported TTS provider: {self.provider}")

    async def _stream_elevenlabs(self, text: str) -> AsyncIterator[StreamChunk]:
        from . import elevenlabs

        tts_config = self.config.get("tts", {}) or {}
        first = True
        try:
            async for chunk in elevenlabs.synthesize_stream(text, tts_config):
                if chunk:
                    yield StreamChunk(
                        provider=self.provider,
                        audio=chunk,
                        audio_format="mp3",
                        first_chunk=first,
                    )
                    first = False
        except asyncio.CancelledError:
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="mp3",
                error="Synthesis cancelled",
            )
            raise
        except Exception as error:
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="mp3",
                error=str(error),
            )
        finally:
            await elevenlabs.close()

    async def _stream_edge(self, text: str) -> AsyncIterator[StreamChunk]:
        """edge-tts has no native chunked async API; synthesise then chunk."""
        try:
            audio, audio_format = await asyncio.wait_for(
                self._synthesize_edge(text),
                timeout=self.total_timeout,
            )
        except asyncio.TimeoutError:
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="mp3",
                error=f"Synthesis timed out after {self.total_timeout:g} seconds",
            )
            return
        except asyncio.CancelledError:
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="mp3",
                error="Synthesis cancelled",
            )
            return
        except Exception as error:
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="mp3",
                error=str(error),
            )
            return

        if not audio or not self._valid_audio(audio, audio_format):
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format=audio_format,
                error="Provider returned empty or invalid audio",
            )
            return

        chunk_size = 8192
        first = True
        for offset in range(0, len(audio), chunk_size):
            piece = audio[offset:offset + chunk_size]
            yield StreamChunk(
                provider=self.provider,
                audio=piece,
                audio_format="mp3",
                first_chunk=first,
            )
            first = False

    async def _stream_qwen3(self, text: str) -> AsyncIterator[StreamChunk]:
        """Stream s16le 24 kHz mono PCM chunks from the OpenAI-compatible
        server as they are generated. The streaming client is cached so a
        turn's phrases reuse one HTTP session; with pipelined synthesis
        multiple phrases stream concurrently on that session, so it is
        reference-counted and only torn down after the last active phrase
        ends — one phrase's error or cancellation must not close the
        session underneath a sibling that is still streaming."""
        if self._qwen3_stream_client is None:
            self._qwen3_stream_client = Qwen3TTSClient(
                self.qwen3_url,
                total_timeout=self.total_timeout,
                connect_timeout=self.connect_timeout,
                read_timeout=self.read_timeout,
            )
        client = self._qwen3_stream_client
        self._qwen3_stream_refs += 1
        first = True
        completed = False
        try:
            async for audio in client.stream_speech(
                text=text,
                voice=self.qwen3_voice,
            ):
                yield StreamChunk(
                    provider=self.provider,
                    audio=audio,
                    audio_format="pcm",
                    first_chunk=first,
                )
                first = False
            completed = True
        except asyncio.CancelledError:
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="pcm",
                error="Synthesis cancelled",
            )
            raise
        except Exception as error:
            yield StreamChunk(
                provider=self.provider,
                audio=b"",
                audio_format="pcm",
                error=str(error),
            )
        finally:
            if self._qwen3_stream_refs > 0:
                self._qwen3_stream_refs -= 1
            if not completed:
                self._qwen3_stream_dirty = True
            if self._qwen3_stream_refs == 0 and self._qwen3_stream_dirty:
                await client.close()
                if self._qwen3_stream_client is client:
                    self._qwen3_stream_client = None
                self._qwen3_stream_dirty = False

    async def _synthesize_local(self, text: str) -> tuple[bytes, str]:
        if self.local_engine == "piper":
            model_path = Path(self.piper_model).expanduser()
            if not model_path.is_file():
                raise RuntimeError(f"Piper model not found: {model_path}")
            process = await asyncio.create_subprocess_exec(
                "piper",
                "-m",
                str(model_path),
                "--output_file",
                "-",
                stdin=asyncio.subprocess.PIPE,
                stdout=asyncio.subprocess.PIPE,
                stderr=asyncio.subprocess.PIPE,
            )
            audio = await self._communicate(process, text.encode())
            return audio, "wav"

        with tempfile.NamedTemporaryFile(suffix=".wav", delete=False) as output:
            output_path = Path(output.name)
        try:
            process = await asyncio.create_subprocess_exec(
                "espeak",
                "-w",
                str(output_path),
                text,
                stdout=asyncio.subprocess.PIPE,
                stderr=asyncio.subprocess.PIPE,
            )
            await self._communicate(process)
            return output_path.read_bytes(), "wav"
        finally:
            output_path.unlink(missing_ok=True)

    async def _communicate(
        self,
        process: asyncio.subprocess.Process,
        input_data: Optional[bytes] = None,
    ) -> bytes:
        try:
            stdout, stderr = await process.communicate(input_data)
        except asyncio.CancelledError:
            if process.returncode is None:
                process.kill()
                await process.wait()
            raise
        if process.returncode != 0:
            detail = stderr.decode(errors="replace").strip()
            raise RuntimeError(detail or f"TTS process exited with {process.returncode}")
        return stdout

    async def _synthesize_elevenlabs(self, text: str) -> tuple[bytes, str]:
        from . import elevenlabs

        tts_config = self.config.get("tts", {}) or {}
        try:
            return await elevenlabs.synthesize(text, tts_config), "mp3"
        finally:
            await elevenlabs.close()

    async def _synthesize_edge(self, text: str) -> tuple[bytes, str]:
        with tempfile.NamedTemporaryFile(suffix=".mp3", delete=False) as output:
            output_path = Path(output.name)
        try:
            communicate = self.edge_tts.Communicate(text, self.voice)
            await communicate.save(str(output_path))
            return output_path.read_bytes(), "mp3"
        finally:
            output_path.unlink(missing_ok=True)

    async def _synthesize_qwen3(self, text: str) -> tuple[bytes, str]:
        if self.qwen3_client is None:
            self.qwen3_client = Qwen3TTSClient(
                self.qwen3_url,
                total_timeout=self.total_timeout,
                connect_timeout=self.connect_timeout,
                read_timeout=self.read_timeout,
            )
        client = self.qwen3_client
        try:
            audio = await client.synthesize_speech(
                text=text,
                voice=self.qwen3_voice,
            )
            return audio, "wav"
        finally:
            await client.close()
            if self.qwen3_client is client:
                self.qwen3_client = None

    async def _synthesize_llamacpp(self, text: str) -> tuple[bytes, str]:
        with tempfile.NamedTemporaryFile(suffix=".wav", delete=False) as output:
            output_path = Path(output.name)
        argv = [
            self.llamacpp_binary,
            "-m",
            str(Path(self.llamacpp_model).expanduser()),
            "-mm",
            str(Path(self.llamacpp_mmproj).expanduser()),
            "-ngl",
            self.llamacpp_ngl,
            "-p",
            text,
            "--output",
            str(output_path),
        ]
        speaker = self.llamacpp_speaker
        if speaker and Path(speaker).expanduser().is_file():
            argv += ["--tts-speaker-file", str(Path(speaker).expanduser())]
        # llama-tts decodes speaker references by shelling out to ffprobe;
        # prefer the system binary over user-profile shims that cannot read
        # piped buffers.
        env = dict(os.environ)
        env["PATH"] = "/usr/bin:" + env.get("PATH", "")
        try:
            process = await asyncio.create_subprocess_exec(
                *argv,
                stdout=asyncio.subprocess.PIPE,
                stderr=asyncio.subprocess.PIPE,
                env=env,
            )
            await self._communicate(process)
            return output_path.read_bytes(), "wav"
        finally:
            output_path.unlink(missing_ok=True)

    def _failure(self, error: str, cancelled: bool = False) -> SynthesisResult:
        return SynthesisResult(
            provider=self.provider,
            success=False,
            error=error,
            cancelled=cancelled,
        )

    @staticmethod
    def _valid_audio(audio: bytes, audio_format: str) -> bool:
        if audio_format == "wav":
            return len(audio) >= 12 and audio[:4] == b"RIFF" and audio[8:12] == b"WAVE"
        if audio_format == "mp3":
            return audio.startswith(b"ID3") or (
                len(audio) >= 2 and audio[0] == 0xFF and audio[1] & 0xE0 == 0xE0
            )
        return False

    async def close(self) -> None:
        if self.qwen3_client:
            await self.qwen3_client.close()
            self.qwen3_client = None
        if self._qwen3_stream_client:
            await self._qwen3_stream_client.close()
            self._qwen3_stream_client = None
        self._qwen3_stream_refs = 0
        self._qwen3_stream_dirty = False
        if self.provider == "11labs":
            from . import elevenlabs

            await elevenlabs.close()
