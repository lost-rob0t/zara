package ai.zara.app.voice

import org.junit.Assert.assertEquals
import org.junit.Test

class VoiceLoopStateMachineTest {

    @Test fun `idle starts listening and release commits to transcribing`() {
        val machine = VoiceLoopStateMachine()
        assertEquals(VoiceLoopState.Idle, machine.state)

        machine.on(VoiceLoopEvent.StartListening)
        assertEquals(VoiceLoopState.Listening, machine.state)

        machine.on(VoiceLoopEvent.StopCapture)
        assertEquals(VoiceLoopState.Transcribing, machine.state)
    }

    @Test fun `final transcript while listening also commits to transcribing`() {
        val machine = VoiceLoopStateMachine()
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.FinalTranscript("hello"))
        assertEquals(VoiceLoopState.Transcribing, machine.state)
    }

    @Test fun `accepted turn thinks then spoken reply speaks`() {
        val machine = VoiceLoopStateMachine()
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.StopCapture)
        machine.on(VoiceLoopEvent.TurnAccepted)
        assertEquals(VoiceLoopState.Thinking, machine.state)
        machine.on(VoiceLoopEvent.ReplyStarted)
        assertEquals(VoiceLoopState.Speaking, machine.state)
    }

    @Test fun `hands free loop re-arms listening after the reply`() {
        val machine = VoiceLoopStateMachine(handsFree = true)
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.StopCapture)
        machine.on(VoiceLoopEvent.TurnAccepted)
        machine.on(VoiceLoopEvent.ReplyStarted)
        machine.on(VoiceLoopEvent.PlaybackFinished)
        assertEquals(VoiceLoopState.Listening, machine.state)
    }

    @Test fun `manual loop returns to idle after the reply`() {
        val machine = VoiceLoopStateMachine(handsFree = false)
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.StopCapture)
        machine.on(VoiceLoopEvent.TurnAccepted)
        machine.on(VoiceLoopEvent.ReplyStarted)
        machine.on(VoiceLoopEvent.PlaybackFinished)
        assertEquals(VoiceLoopState.Idle, machine.state)
    }

    @Test fun `barge in during speaking re-arms the loop hands free`() {
        val machine = VoiceLoopStateMachine(handsFree = true)
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.StopCapture)
        machine.on(VoiceLoopEvent.TurnAccepted)
        machine.on(VoiceLoopEvent.ReplyStarted)
        machine.on(VoiceLoopEvent.UserBargeIn)
        assertEquals(VoiceLoopState.Listening, machine.state)
    }

    @Test fun `barge in while manual stops at idle`() {
        val machine = VoiceLoopStateMachine(handsFree = false)
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.StopCapture)
        machine.on(VoiceLoopEvent.TurnAccepted)
        machine.on(VoiceLoopEvent.ReplyStarted)
        machine.on(VoiceLoopEvent.UserBargeIn)
        assertEquals(VoiceLoopState.Idle, machine.state)
    }

    @Test fun `cancel from any active state returns to idle`() {
        listOf(
            VoiceLoopState.Listening,
            VoiceLoopState.Transcribing,
            VoiceLoopState.Thinking,
            VoiceLoopState.Speaking,
        ).forEach { seeded ->
            val machine = VoiceLoopStateMachine(seededState = seeded)
            machine.on(VoiceLoopEvent.Cancel)
            assertEquals(VoiceLoopState.Idle, machine.state)
        }
    }

    @Test fun `errors land in the explicit error state and recover by listening`() {
        val machine = VoiceLoopStateMachine()
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.Error("mic unavailable"))
        assertEquals(VoiceLoopState.Error, machine.state)
        machine.on(VoiceLoopEvent.StartListening)
        assertEquals(VoiceLoopState.Listening, machine.state)
    }

    @Test fun `start while already listening is idempotent`() {
        val machine = VoiceLoopStateMachine()
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.StartListening)
        assertEquals(VoiceLoopState.Listening, machine.state)
    }

    @Test fun `hands free can be toggled mid loop`() {
        val machine = VoiceLoopStateMachine(handsFree = false)
        machine.on(VoiceLoopEvent.SetHandsFree(true))
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.StopCapture)
        machine.on(VoiceLoopEvent.TurnAccepted)
        machine.on(VoiceLoopEvent.ReplyStarted)
        machine.on(VoiceLoopEvent.PlaybackFinished)
        assertEquals(VoiceLoopState.Listening, machine.state)
    }
}
