package ai.zara.app.voice

import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Test

/**
 * Hands-free re-listen and barge-in recovery: the loop must never strand the
 * user in a dead state after a reply, an interruption, or a cancel.
 */
class VoiceLoopRelistenTest {

    private fun fullSpeakingTurn(machine: VoiceLoopStateMachine) {
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.StopCapture)
        machine.on(VoiceLoopEvent.TurnAccepted)
        machine.on(VoiceLoopEvent.ReplyStarted)
    }

    @Test fun `every spoken reply hands back to listening in hands free mode`() {
        repeat(3) {
            val machine = VoiceLoopStateMachine(handsFree = true)
            fullSpeakingTurn(machine)
            machine.on(VoiceLoopEvent.PlaybackFinished)
            assertEquals(VoiceLoopState.Listening, machine.state)
            assertNull(machine.lastError)
        }
    }

    @Test fun `barge in cancels playback and listening restarts cleanly`() {
        val machine = VoiceLoopStateMachine(handsFree = true)
        fullSpeakingTurn(machine)
        machine.on(VoiceLoopEvent.UserBargeIn)
        assertEquals(VoiceLoopState.Listening, machine.state)
        assertNull(machine.partialTranscript)

        machine.on(VoiceLoopEvent.PartialTranscript("interrupting question"))
        assertEquals("interrupting question", machine.partialTranscript)
    }

    @Test fun `cancel during transcribing returns to idle with cleared transcript`() {
        val machine = VoiceLoopStateMachine(handsFree = true)
        machine.on(VoiceLoopEvent.StartListening)
        machine.on(VoiceLoopEvent.PartialTranscript("draft"))
        machine.on(VoiceLoopEvent.Cancel)
        assertEquals(VoiceLoopState.Idle, machine.state)
        assertNull(machine.partialTranscript)
    }

    @Test fun `errors during the loop recover through a fresh listen`() {
        val machine = VoiceLoopStateMachine(handsFree = true)
        fullSpeakingTurn(machine)
        machine.on(VoiceLoopEvent.Error("playback route lost"))
        assertEquals(VoiceLoopState.Error, machine.state)
        machine.on(VoiceLoopEvent.StartListening)
        assertEquals(VoiceLoopState.Listening, machine.state)
        assertNull(machine.lastError)
    }

    @Test fun `toggling hands free mid turn changes the post reply destination`() {
        val machine = VoiceLoopStateMachine(handsFree = true)
        fullSpeakingTurn(machine)
        machine.on(VoiceLoopEvent.SetHandsFree(false))
        machine.on(VoiceLoopEvent.PlaybackFinished)
        assertEquals(VoiceLoopState.Idle, machine.state)
    }
}
