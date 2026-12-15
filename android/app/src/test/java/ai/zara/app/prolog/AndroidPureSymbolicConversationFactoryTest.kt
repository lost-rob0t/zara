package ai.zara.app.prolog

import org.junit.Assert.assertEquals
import org.junit.Assert.assertThrows
import org.junit.Test

class AndroidPureSymbolicConversationFactoryTest {
    private val utterance = "  set a timer for \"five\"\\minutes\nplease  "
    private val escapedUtterance = "set a timer for \\\"five\\\"\\\\minutes\\nplease"

    @Test
    fun frameHeadRowQueryMatchesCanonicalProjectionContract() {
        val query = AndroidPureSymbolicConversationFactory.frameHeadRowQuery(utterance)

        assertEquals(
            "zara_portable_semantic_core:resolve_frames(\"$escapedUtterance\", passive, [], Frames), " +
                "intent_frames:frame_head_row(Frames, Idx, NS, Name, StatusKind, Missing, Alternatives, InvalidSlot, InvalidReason), " +
                "Result = head_row(Idx, NS, Name, StatusKind, Missing, Alternatives, InvalidSlot, InvalidReason)",
            query,
        )
    }

    @Test
    fun frameSlotRowQueryMatchesCanonicalProjectionContract() {
        val query = AndroidPureSymbolicConversationFactory.frameSlotRowQuery(utterance)

        assertEquals(
            "zara_portable_semantic_core:resolve_frames(\"$escapedUtterance\", passive, [], Frames), " +
                "intent_frames:frame_slot_row(Frames, Idx, SlotIdx, SlotName, Origin, ValueKind, A1, A2), " +
                "Result = slot_row(Idx, SlotIdx, SlotName, Origin, ValueKind, A1, A2)",
            query,
        )
    }

    @Test
    fun projectionQueriesRejectBlankInput() {
        assertThrows(IllegalArgumentException::class.java) {
            AndroidPureSymbolicConversationFactory.frameHeadRowQuery("   ")
        }
        assertThrows(IllegalArgumentException::class.java) {
            AndroidPureSymbolicConversationFactory.frameSlotRowQuery("   ")
        }
    }

    @Test
    fun projectionQueriesKeepAndroidRuntimeBound() {
        val oversized = "x".repeat(8_193)

        assertThrows(IllegalArgumentException::class.java) {
            AndroidPureSymbolicConversationFactory.frameHeadRowQuery(oversized)
        }
        assertThrows(IllegalArgumentException::class.java) {
            AndroidPureSymbolicConversationFactory.frameSlotRowQuery(oversized)
        }
    }
}
