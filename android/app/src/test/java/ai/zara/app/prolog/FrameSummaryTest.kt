package ai.zara.app.prolog

import java.io.File
import org.json.JSONObject
import org.junit.Assert.assertEquals
import org.junit.Assert.assertThrows
import org.junit.Test

class FrameSummaryTest {
    private val fixture = File("src/test/resources/zara_interpret_summaries.json")

    @Test
    fun `fixture drives byte identical summaries against the canonical grammar`() {
        val root = JSONObject(fixture.readText())
        assertEquals("zara-interpret-summary-v1", root.getString("grammar"))
        val cases = root.getJSONArray("cases")
        for (index in 0 until cases.length()) {
            val case = cases.getJSONObject(index)
            if (case.has("error")) {
                assertThrows(IllegalArgumentException::class.java) { formatFixtureCase(case) }
            } else {
                assertEquals(
                    case.getString("name") + " mismatch",
                    case.getString("expected"),
                    formatFixtureCase(case),
                )
            }
        }
    }

    @Test
    fun `pinned hello sample renders canonical complete greeting`() {
        val frames = listOf(
            ZaraInterpretFrame("conversation", "greet", emptyList(), ZaraInterpretStatus.Complete),
        )
        assertEquals("complete, conversation:greet", formatZaraInterpretSummary(frames))
    }

    @Test
    fun `pinned timer sample renders duration slot`() {
        val frames = listOf(
            ZaraInterpretFrame(
                "device",
                "timer.set",
                listOf(ZaraInterpretSlot("duration", "utterance", ZaraInterpretValue.Duration(300))),
                ZaraInterpretStatus.Complete,
            ),
        )
        assertEquals("complete, device:timer.set, duration=300s", formatZaraInterpretSummary(frames))
    }

    @Test
    fun `pinned open sample renders missing status field`() {
        val frames = listOf(
            ZaraInterpretFrame("app", "open", emptyList(), ZaraInterpretStatus.Missing(listOf("target"))),
        )
        assertEquals("missing, app:open, missing=target", formatZaraInterpretSummary(frames))
    }

    @Test
    fun `rows build frames mirroring the python grouping`() {
        val frames = ZaraInterpretFrames.fromRows(
            listOf(
                "head_row(0, device, timer.set, complete, [], [], none, none)",
                "head_row(1, app, open, missing, [target], [], none, none)",
                "head_row(2, media, play, ambiguous, [], [spotify, youtube], none, none)",
                "head_row(3, device, timer.set, invalid, [], [], duration, negative)",
                "head_row(4, conversation, cancel, cancelled, [], [], none, none)",
                "head_row(5, device, timer.set, superseded, [], [], none, none)",
            ),
            listOf(
                "slot_row(0, 0, duration, utterance, duration, 300, none)",
                "slot_row(0, 1, label, utterance, text, tea, none)",
                "slot_row(0, 2, query, utterance, text, 'prolog dictionaries', none)",
                "slot_row(1, 0, target, utterance, ref, app_alias, firefox)",
                "slot_row(2, 0, level, utterance, number, 2.5, none)",
                "slot_row(2, 1, count, utterance, number, 7, none)",
                "slot_row(2, 2, enabled, utterance, boolean, true, none)",
                "slot_row(3, 0, when, utterance, datetime, [2026,1,2,3,4,5], none)",
            ),
        )
        assertEquals(
            listOf(
                "complete, device:timer.set, duration=300s, label=tea, query=prolog dictionaries",
                "missing, app:open, target=app_alias:firefox, missing=target",
                "ambiguous, media:play, level=2.5, count=7, enabled=true, alternatives=spotify;youtube",
                "invalid, device:timer.set, when=2026-01-02T03:04:05, invalid=duration:negative",
                "cancelled, conversation:cancel",
                "superseded, device:timer.set",
            ).joinToString("\n"),
            formatZaraInterpretSummary(frames),
        )
    }

    @Test
    fun `empty row set renders the empty summary`() {
        assertEquals("", formatZaraInterpretSummary(ZaraInterpretFrames.fromRows(emptyList(), emptyList())))
    }

    @Test
    fun `slot row referencing unknown frame index is rejected`() {
        assertThrows(IllegalArgumentException::class.java) {
            ZaraInterpretFrames.fromRows(
                listOf("head_row(0, app, open, complete, [], [], none, none)"),
                listOf("slot_row(3, 0, target, utterance, text, firefox, none)"),
            )
        }
    }

    @Test
    fun `malformed head row is rejected`() {
        assertThrows(IllegalArgumentException::class.java) { ZaraInterpretFrames.fromRows(listOf("head_row(0, device)"), emptyList()) }
    }

    @Test
    fun `unknown status kind is rejected`() {
        assertThrows(IllegalArgumentException::class.java) {
            ZaraInterpretFrames.fromRows(
                listOf("head_row(0, device, timer.set, bogus, [], [], none, none)"),
                emptyList(),
            )
        }
    }

    @Test
    fun `unknown slot value kind is rejected`() {
        assertThrows(IllegalArgumentException::class.java) {
            ZaraInterpretFrames.fromRows(
                listOf("head_row(0, device, timer.set, complete, [], [], none, none)"),
                listOf("slot_row(0, 0, payload, utterance, blob, 0101, none)"),
            )
        }
    }

    @Test
    fun `float duration row truncates seconds like the python decoder`() {
        val frames = ZaraInterpretFrames.fromRows(
            listOf("head_row(0, device, timer.set, complete, [], [], none, none)"),
            listOf("slot_row(0, 0, duration, utterance, duration, 90.5, none)"),
        )
        assertEquals("complete, device:timer.set, duration=90s", formatZaraInterpretSummary(frames))
    }

    private fun formatFixtureCase(case: JSONObject): String {
        val frames = mutableListOf<ZaraInterpretFrame>()
        val frameArray = case.getJSONArray("frames")
        for (index in 0 until frameArray.length()) {
            frames += fixtureFrame(frameArray.getJSONObject(index))
        }
        return formatZaraInterpretSummary(frames)
    }

    private fun fixtureFrame(caseFrame: JSONObject): ZaraInterpretFrame {
        val slots = mutableListOf<ZaraInterpretSlot>()
        val slotArray = caseFrame.optJSONArray("slots")
        if (slotArray != null) {
            for (index in 0 until slotArray.length()) {
                val slot = slotArray.getJSONObject(index)
                slots += ZaraInterpretSlot(
                    slot.getString("name"),
                    "utterance",
                    fixtureValue(slot.getJSONObject("value")),
                )
            }
        }
        val status = when (val kind = caseFrame.getString("status")) {
            "complete" -> ZaraInterpretStatus.Complete
            "missing" -> ZaraInterpretStatus.Missing(stringList(caseFrame, "missing"))
            "ambiguous" -> ZaraInterpretStatus.Ambiguous(stringList(caseFrame, "alternatives"))
            "invalid" -> ZaraInterpretStatus.Invalid(
                caseFrame.getString("invalid_slot"),
                caseFrame.getString("invalid_reason"),
            )
            "cancelled" -> ZaraInterpretStatus.Cancelled
            "superseded" -> ZaraInterpretStatus.Superseded
        else -> throw IllegalArgumentException("unsupported fixture status: $kind")
        }
        return ZaraInterpretFrame(
            caseFrame.getString("intent_ns"),
            caseFrame.getString("intent_name"),
            slots,
            status,
        )
    }

    private fun fixtureValue(tagged: JSONObject): ZaraInterpretValue = when {
        tagged.has("text") -> ZaraInterpretValue.Text(tagged.getString("text"))
        tagged.has("number") -> ZaraInterpretValue.Number(fixtureNumber(tagged.get("number")))
        tagged.has("duration") -> ZaraInterpretValue.Duration(tagged.getLong("duration"))
        tagged.has("datetime") -> {
            val datetime = tagged.getJSONObject("datetime")
            ZaraInterpretValue.DateTime(
                datetime.getInt("year"),
                datetime.getInt("month"),
                datetime.getInt("day"),
                datetime.getInt("hour"),
                datetime.getInt("minute"),
                datetime.getInt("second"),
            )
        }
        tagged.has("ref") -> {
            val ref = tagged.getJSONObject("ref")
            ZaraInterpretValue.Ref(ref.getString("kind"), ref.getString("id"))
        }
        tagged.has("boolean") -> ZaraInterpretValue.Bool(tagged.getBoolean("boolean"))
        else -> throw IllegalArgumentException("unsupported fixture slot value")
    }

    private fun fixtureNumber(raw: Any): kotlin.Number = when (raw) {
        is Int -> raw.toLong()
        is Long -> raw
        is Double -> raw
        is Float -> raw.toDouble()
        is java.math.BigDecimal -> if (raw.scale() <= 0) raw.toLong() else raw.toDouble()
        else -> throw IllegalArgumentException(
            "unsupported fixture number: ${raw::class.java.simpleName}",
        )
    }

    private fun stringList(parent: JSONObject, key: String): List<String> {
        val array = parent.optJSONArray(key) ?: return emptyList()
        val values = mutableListOf<String>()
        for (index in 0 until array.length()) values += array.getString(index)
        return values
    }
}
