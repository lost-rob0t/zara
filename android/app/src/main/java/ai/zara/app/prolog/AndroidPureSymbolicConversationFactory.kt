package ai.zara.app.prolog

import ai.zara.app.AndroidAppSession
import java.util.concurrent.CompletableFuture

/**
 * Binds the zero-model conversation controller to Android's existing Prolog runtime owner.
 *
 * This does not own a runtime, conversation store, expert registry, or provider client. Both
 * explicit queries and natural-language frame resolution execute through AndroidAppSession's
 * already-started LocalZaraServer via queryLocalProlog(). Frame resolution mirrors the Python
 * frames_from_goal contract: two flat projection queries (head rows and slot rows) that keep
 * only atoms, numbers and lists of atoms alive across the native boundary, grouped by frame
 * index on the JVM side.
 */
internal object AndroidPureSymbolicConversationFactory {
    fun create(session: AndroidAppSession): PureSymbolicConversationController =
        PureSymbolicConversationController(
            catalog = { PrologWorkspaceCatalog.from(session.prologSources()) },
            query = session::queryLocalProlog,
            resolve = { utterance -> resolveFrames(session, utterance) },
        )

    private fun resolveFrames(
        session: AndroidAppSession,
        utterance: String,
    ): CompletableFuture<List<ZaraInterpretFrame>> =
        session.queryLocalProlog(frameHeadRowQuery(utterance))
            .thenCombine(session.queryLocalProlog(frameSlotRowQuery(utterance))) { heads, slots ->
                ZaraInterpretFrames.fromRows(heads.terms, slots.terms)
            }

    internal fun frameHeadRowQuery(utterance: String): String =
        resolverGoal(utterance) + HEAD_ROW_PROJECTION

    internal fun frameSlotRowQuery(utterance: String): String =
        resolverGoal(utterance) + SLOT_ROW_PROJECTION

    private fun resolverGoal(utterance: String): String {
        val text = utterance.trim()
        require(text.isNotEmpty()) { "Utterance is required" }
        require(text.length <= MAX_UTTERANCE_CHARS) { "Utterance is too large" }
        val escaped = text
            .replace("\\", "\\\\")
            .replace("\"", "\\\"")
            .replace("\n", "\\n")
        return "zara_portable_semantic_core:resolve_frames(\"$escaped\", passive, [], Frames)"
    }

    private const val HEAD_ROW_PROJECTION =
        ", intent_frames:frame_head_row(Frames, Idx, NS, Name, StatusKind, Missing, Alternatives, InvalidSlot, InvalidReason), " +
            "Result = head_row(Idx, NS, Name, StatusKind, Missing, Alternatives, InvalidSlot, InvalidReason)"

    private const val SLOT_ROW_PROJECTION =
        ", intent_frames:frame_slot_row(Frames, Idx, SlotIdx, SlotName, Origin, ValueKind, A1, A2), " +
            "Result = slot_row(Idx, SlotIdx, SlotName, Origin, ValueKind, A1, A2)"

    private const val MAX_UTTERANCE_CHARS = 8_192
}
