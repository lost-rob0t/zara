package ai.zara.app.prolog

import java.util.Locale

sealed interface ZaraInterpretStatus {
    val id: String

    data object Complete : ZaraInterpretStatus {
        override val id = "complete"
    }

    data class Missing(val missing: List<String>) : ZaraInterpretStatus {
        override val id = "missing"
    }

    data class Ambiguous(val alternatives: List<String>) : ZaraInterpretStatus {
        override val id = "ambiguous"
    }

    data class Invalid(val slot: String, val reason: String) : ZaraInterpretStatus {
        override val id = "invalid"
    }

    data object Cancelled : ZaraInterpretStatus {
        override val id = "cancelled"
    }

    data object Superseded : ZaraInterpretStatus {
        override val id = "superseded"
    }
}

sealed interface ZaraInterpretValue {
    data class Text(val text: String) : ZaraInterpretValue

    data class Duration(val seconds: Long) : ZaraInterpretValue

    data class Number(val value: kotlin.Number) : ZaraInterpretValue

    data class Bool(val value: Boolean) : ZaraInterpretValue

    data class Ref(val kind: String, val id: String) : ZaraInterpretValue

    data class DateTime(
        val year: Int,
        val month: Int,
        val day: Int,
        val hour: Int,
        val minute: Int,
        val second: Int,
    ) : ZaraInterpretValue
}

data class ZaraInterpretSlot(
    val name: String,
    val origin: String,
    val value: ZaraInterpretValue,
)

data class ZaraInterpretFrame(
    val intentNs: String,
    val intentName: String,
    val slots: List<ZaraInterpretSlot>,
    val status: ZaraInterpretStatus,
)

fun formatZaraInterpretSummary(frames: List<ZaraInterpretFrame>): String =
    frames.joinToString("\n") { frame -> frameLine(frame) }

private fun frameLine(frame: ZaraInterpretFrame): String {
    val fields = mutableListOf(frame.status.id, "${frame.intentNs}:${frame.intentName}")
    frame.slots.forEach { slot -> fields += "${slot.name}=${slotValue(slot.value)}" }
    when (val status = frame.status) {
        is ZaraInterpretStatus.Missing -> fields += "missing=" + status.missing.joinToString(";")
        is ZaraInterpretStatus.Ambiguous -> fields += "alternatives=" + status.alternatives.joinToString(";")
        is ZaraInterpretStatus.Invalid -> fields += "invalid=${status.slot}:${status.reason}"
        else -> {}
    }
    return fields.joinToString(", ")
}

private fun slotValue(value: ZaraInterpretValue): String = when (value) {
    is ZaraInterpretValue.Text -> value.text
    is ZaraInterpretValue.Duration -> "${value.seconds}s"
    is ZaraInterpretValue.Number -> numberRepr(value.value)
    is ZaraInterpretValue.Bool -> if (value.value) "true" else "false"
    is ZaraInterpretValue.Ref -> "${value.kind}:${value.id}"
    is ZaraInterpretValue.DateTime -> String.format(
        Locale.ROOT,
        "%04d-%02d-%02dT%02d:%02d:%02d",
        value.year,
        value.month,
        value.day,
        value.hour,
        value.minute,
        value.second,
    )
}

private fun numberRepr(value: kotlin.Number): String = when (value) {
    is Long -> value.toString()
    is Double -> value.toString()
    else -> throw IllegalArgumentException("unsupported zara-interpret number: $value")
}

internal data class FrameHeadRow(
    val index: Int,
    val ns: String,
    val name: String,
    val statusKind: String,
    val missing: List<String>,
    val alternatives: List<String>,
    val invalidSlot: String?,
    val invalidReason: String?,
)

internal data class FrameSlotRow(
    val frameIndex: Int,
    val slotIndex: Int,
    val slotName: String,
    val origin: String,
    val valueKind: String,
    val first: String,
    val second: String?,
)

object ZaraInterpretFrames {

    fun fromRows(headRows: List<String>, slotRows: List<String>): List<ZaraInterpretFrame> {
        val heads = HashMap<Int, FrameHeadRow>()
        headRows.forEach { row ->
            val parsed = parseHeadRow(row)
            heads[parsed.index] = parsed
        }
        val slots = HashMap<Int, MutableList<Pair<Int, ZaraInterpretSlot>>>()
        slotRows.forEach { raw ->
            val row = parseSlotRow(raw)
            if (!heads.containsKey(row.frameIndex)) {
                throw IllegalArgumentException("slot row references unknown frame index: ${row.frameIndex}")
            }
            slots.getOrPut(row.frameIndex) { mutableListOf() } += row.slotIndex to decodeSlot(row)
        }
        return heads.keys.sorted().map { index ->
            val head = heads.getValue(index)
            val frameSlots = (slots[index] ?: emptyList())
                .sortedBy { it.first }
                .map { it.second }
            ZaraInterpretFrame(head.ns, head.name, frameSlots, decodeStatus(head))
        }
    }

    private fun parseHeadRow(term: String): FrameHeadRow {
        val args = callArgs(term, "head_row", 8)
        return FrameHeadRow(
            index = parseInt(args[0], "frame index"),
            ns = atom(args[1]),
            name = atom(args[2]),
            statusKind = atom(args[3]),
            missing = listAtoms(args[4]),
            alternatives = listAtoms(args[5]),
            invalidSlot = optionalAtom(args[6]),
            invalidReason = optionalAtom(args[7]),
        )
    }

    private fun parseSlotRow(term: String): FrameSlotRow {
        val args = callArgs(term, "slot_row", 7)
        return FrameSlotRow(
            frameIndex = parseInt(args[0], "frame index"),
            slotIndex = parseInt(args[1], "slot index"),
            slotName = atom(args[2]),
            origin = atom(args[3]),
            valueKind = atom(args[4]),
            first = args[5],
            second = optionalAtom(args[6]),
        )
    }

    private fun decodeStatus(row: FrameHeadRow): ZaraInterpretStatus = when (row.statusKind) {
        "complete" -> ZaraInterpretStatus.Complete
        "missing" -> ZaraInterpretStatus.Missing(row.missing)
        "ambiguous" -> ZaraInterpretStatus.Ambiguous(row.alternatives)
        "invalid" -> ZaraInterpretStatus.Invalid(
            requireNotNull(row.invalidSlot) { "invalid frame row is missing the slot" },
            requireNotNull(row.invalidReason) { "invalid frame row is missing the reason" },
        )
        "cancelled" -> ZaraInterpretStatus.Cancelled
        "superseded" -> ZaraInterpretStatus.Superseded
        else -> throw IllegalArgumentException("unsupported frame status kind: ${row.statusKind}")
    }

    private fun decodeSlot(row: FrameSlotRow): ZaraInterpretSlot = ZaraInterpretSlot(
        name = row.slotName,
        origin = row.origin,
        value = when (row.valueKind) {
            "text" -> ZaraInterpretValue.Text(atom(row.first))
            "duration" -> ZaraInterpretValue.Duration(truncateSeconds(row.first))
            "number" -> ZaraInterpretValue.Number(numberValue(row.first))
            "boolean" -> ZaraInterpretValue.Bool(atom(row.first) == "true")
            "ref" -> ZaraInterpretValue.Ref(
                atom(row.first),
                atom(requireNotNull(row.second) { "ref slot row is missing the id" }),
            )
            "datetime" -> {
                val parts = listInts(row.first)
                require(parts.size == DATETIME_COMPONENTS) { "datetime slot row needs six components" }
                ZaraInterpretValue.DateTime(parts[0], parts[1], parts[2], parts[3], parts[4], parts[5])
            }
            else -> throw IllegalArgumentException("unsupported slot value kind: ${row.valueKind}")
        },
    )

    private fun truncateSeconds(lexeme: String): Long {
        val value = lexeme.trim()
        value.toLongOrNull()?.let { return it }
        val asDouble = value.toDoubleOrNull()
            ?: throw IllegalArgumentException("duration must be numeric")
        return asDouble.toLong()
    }

    private fun numberValue(lexeme: String): kotlin.Number {
        val value = lexeme.trim()
        value.toLongOrNull()?.let { return it }
        return value.toDoubleOrNull()
            ?: throw IllegalArgumentException("slot number must be numeric")
    }

    private fun callArgs(term: String, functor: String, arity: Int): List<String> {
        val trimmed = term.trim()
        require(trimmed.startsWith("$functor(") && trimmed.endsWith(')')) {
            "frame row must be $functor/$arity"
        }
        val args = splitTopLevel(trimmed.substring(functor.length + 1, trimmed.length - 1))
        require(args.size == arity) { "$functor/$arity expected" }
        return args
    }

    private fun atom(raw: String): String {
        val value = raw.trim()
        if (value.length >= 2 && value.first() == '\'' && value.last() == '\'') {
            return unescape(value.substring(1, value.length - 1), '\'')
        }
        if (value.length >= 2 && value.first() == '"' && value.last() == '"') {
            return unescape(value.substring(1, value.length - 1), '"')
        }
        require(value.isNotEmpty()) { "frame row atom is empty" }
        return value
    }

    private fun optionalAtom(raw: String): String? {
        val value = raw.trim()
        if (value == "none") return null
        return atom(value)
    }

    private fun listAtoms(raw: String): List<String> {
        val body = listBody(raw)
        if (body.isEmpty()) return emptyList()
        return splitTopLevel(body).map(::atom)
    }

    private fun listInts(raw: String): List<Int> {
        val body = listBody(raw)
        if (body.isEmpty()) return emptyList()
        return splitTopLevel(body).map { parseInt(it, "datetime component") }
    }

    private fun listBody(raw: String): String {
        val value = raw.trim()
        if (value == "[]") return ""
        require(value.startsWith('[') && value.endsWith(']')) { "frame row list is malformed" }
        return value.substring(1, value.length - 1).trim()
    }

    private fun parseInt(raw: String, label: String): Int {
        val value = raw.trim().toIntOrNull()
            ?: throw IllegalArgumentException("$label must be an integer")
        return value
    }

    private fun splitTopLevel(value: String): List<String> {
        val result = mutableListOf<String>()
        val current = StringBuilder()
        var round = 0
        var square = 0
        var quote: Char? = null
        var escaped = false
        value.forEach { character ->
            if (quote != null) {
                current.append(character)
                if (escaped) escaped = false
                else if (character == '\\') escaped = true
                else if (character == quote) quote = null
                return@forEach
            }
            when (character) {
                '\'', '"' -> {
                    quote = character
                    current.append(character)
                }
                '(' -> { round += 1; current.append(character) }
                ')' -> { round -= 1; current.append(character) }
                '[' -> { square += 1; current.append(character) }
                ']' -> { square -= 1; current.append(character) }
                ',' -> if (round == 0 && square == 0) {
                    result += current.toString().trim()
                    current.clear()
                } else current.append(character)
                else -> current.append(character)
            }
            require(round >= 0 && square >= 0) { "frame row is unbalanced" }
        }
        require(quote == null && round == 0 && square == 0) { "frame row is unbalanced" }
        if (current.isNotBlank()) result += current.toString().trim()
        return result
    }

    private fun unescape(value: String, quote: Char): String = buildString {
        var escaped = false
        value.forEach { character ->
            if (escaped) {
                append(
                    when (character) {
                        'n' -> '\n'
                        'r' -> '\r'
                        't' -> '\t'
                        '\\' -> '\\'
                        quote -> quote
                        else -> character
                    }
                )
                escaped = false
            } else if (character == '\\') {
                escaped = true
            } else {
                append(character)
            }
        }
        require(!escaped) { "frame row has a trailing escape" }
    }

    private const val DATETIME_COMPONENTS = 6
}
