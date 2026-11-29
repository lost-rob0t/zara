package ai.zara.app.voice

import ai.zara.app.localai.LocalTtsPhase
import ai.zara.app.voice.VoiceStreamState.Companion.connected
import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class VoiceLoopEventMapperTest {

    @Test fun `capture lifecycle maps to listening and transcribing`() {
        assertEquals(
            VoiceLoopEvent.StartListening,
            VoiceLoopEvents.fromCapture(active = true),
        )
        assertEquals(
            VoiceLoopEvent.StopCapture,
            VoiceLoopEvents.fromCapture(active = false),
        )
    }

    @Test fun `local controller status vocabulary maps onto loop events`() {
        assertEquals(
            VoiceLoopEvent.StartListening,
            VoiceLoopEvents.fromLocalStatus("Listening locally…"),
        )
        assertEquals(
            VoiceLoopEvent.PartialTranscript("hello there"),
            VoiceLoopEvents.fromLocalStatus("Heard: hello there"),
        )
        assertEquals(
            VoiceLoopEvent.StopCapture,
            VoiceLoopEvents.fromLocalStatus("Transcribing locally…"),
        )
        assertEquals(
            VoiceLoopEvent.TurnAccepted,
            VoiceLoopEvents.fromLocalStatus("Thinking locally…"),
        )
        assertEquals(
            VoiceLoopEvent.TurnAccepted,
            VoiceLoopEvents.fromLocalStatus("Thinking remotely…"),
        )
        assertEquals(
            VoiceLoopEvent.Cancel,
            VoiceLoopEvents.fromLocalStatus("Voice cancelled"),
        )
        assertEquals(
            VoiceLoopEvent.Error("Local voice unavailable: boom"),
            VoiceLoopEvents.fromLocalStatus("Local voice unavailable: boom"),
        )
        assertNull(VoiceLoopEvents.fromLocalStatus(null))
        assertNull(VoiceLoopEvents.fromLocalStatus("unrelated"))
    }

    @Test fun `stream transitions map audio start and completion to the loop`() {
        val before = connected("s")
        val playing = before.copy(
            audio = ActiveAudioOutput(
                turnId = "t",
                streamId = "stream",
                sampleRate = 24_000,
                channels = 1,
            ),
        )
        assertEquals(
            listOf(VoiceLoopEvent.ReplyStarted),
            VoiceLoopEvents.fromStreamTransition(before, playing, failure = null),
        )
        assertEquals(
            listOf(VoiceLoopEvent.PlaybackFinished),
            VoiceLoopEvents.fromStreamTransition(playing, before, failure = null),
        )
        assertTrue(VoiceLoopEvents.fromStreamTransition(before, before, failure = null).isEmpty())
    }

    @Test fun `stream transitions carry transcript progress and failures`() {
        val base = connected("s")
        val partial = base.copy(transcriptStreamId = "stream", transcriptText = "part", transcriptFinal = false)
        val final = partial.copy(transcriptText = "done", transcriptFinal = true)

        assertEquals(
            listOf(VoiceLoopEvent.PartialTranscript("part")),
            VoiceLoopEvents.fromStreamTransition(base, partial, failure = null),
        )
        assertEquals(
            listOf(VoiceLoopEvent.FinalTranscript("done")),
            VoiceLoopEvents.fromStreamTransition(partial, final, failure = null),
        )
        assertEquals(
            listOf(VoiceLoopEvent.Error("mic lost")),
            VoiceLoopEvents.fromStreamTransition(base, base, failure = "mic lost"),
        )
    }

    @Test fun `local tts phases drive speaking and completion`() {
        assertEquals(VoiceLoopEvent.ReplyStarted, VoiceLoopEvents.fromTtsPhase(LocalTtsPhase.SPEAKING))
        assertEquals(
            VoiceLoopEvent.PlaybackFinished,
            VoiceLoopEvents.fromTtsPhase(LocalTtsPhase.STOPPED),
        )
        assertEquals(
            VoiceLoopEvent.Error("tts unavailable"),
            VoiceLoopEvents.fromTtsPhase(LocalTtsPhase.FAILED),
        )
        assertNull(VoiceLoopEvents.fromTtsPhase(LocalTtsPhase.STARTING))
    }
}
