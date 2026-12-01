package ai.zara.app.automation

enum class AdbSettingsNamespace(val wire: String) {
    System("system"),
    Secure("secure"),
    Global("global");

    companion object {
        fun fromAtom(value: String): AdbSettingsNamespace =
            entries.firstOrNull { it.wire == value }
                ?: throw IllegalArgumentException("unsupported ADB settings namespace")
    }
}

enum class AdbAutomationService(val wire: String) {
    Wifi("wifi"),
    Data("data");

    companion object {
        fun fromAtom(value: String): AdbAutomationService =
            entries.firstOrNull { it.wire == value }
                ?: throw IllegalArgumentException("unsupported ADB service")
    }
}

enum class AdbAutomationServiceState(val wire: String) {
    Enable("enable"),
    Disable("disable");

    companion object {
        fun fromAtom(value: String): AdbAutomationServiceState =
            entries.firstOrNull { it.wire == value }
                ?: throw IllegalArgumentException("unsupported ADB service state")
    }
}

/**
 * Pure shell-safety policy for ADB automation commands. The adapter builds
 * fixed command strings from typed values; this object owns every alphabet
 * so the JVM test gate can enforce it without an Android context.
 */
object AdbAutomationEncoding {
    private val INPUT_TEXT = Regex("[A-Za-z0-9 _.,:@/+\\-]{1,512}")
    private val SETTINGS_KEY = Regex("[a-z0-9_.]{1,128}")
    private val SETTINGS_VALUE = Regex("[A-Za-z0-9_.:,/@+\\-]{1,512}")

    fun encodeInputText(value: String): String {
        require(value.encodeToByteArray().size in 1..MAX_TEXT_BYTES) {
            "ADB text must contain 1 to $MAX_TEXT_BYTES bytes"
        }
        require(INPUT_TEXT.matches(value)) {
            "ADB text contains unsupported shell-sensitive characters"
        }
        return value.replace(" ", "%s")
    }

    fun settingsKey(key: String): String {
        require(SETTINGS_KEY.matches(key)) {
            "ADB settings key contains unsupported characters"
        }
        return key
    }

    fun settingsValue(value: String): String {
        require(value.encodeToByteArray().size in 1..MAX_TEXT_BYTES) {
            "ADB settings value must contain 1 to $MAX_TEXT_BYTES bytes"
        }
        require(SETTINGS_VALUE.matches(value)) {
            "ADB settings value contains unsupported shell-sensitive characters"
        }
        return value
    }

    private const val MAX_TEXT_BYTES = 512
}
