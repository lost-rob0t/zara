package ai.zara.app.plugins

import ai.zara.app.runtime.ZaraWireException

/** Health of one projected plugin; mirrors the desktop catalog projection. */
enum class PluginHealth(val wire: String) {
    READY("ready"),
    DISABLED("disabled"),
    UNAVAILABLE("unavailable"),
    DEGRADED("degraded"),
    ERROR("error"),
}

/** Where the catalog came from. Local runtimes have no plugin loader by design. */
enum class PluginCatalogOrigin {
    REMOTE,
    LOCAL_UNAVAILABLE,
}

/** One plugin as the UI may render it. Carries no configuration values and no authority. */
data class PluginCatalogEntry(
    val name: String,
    val version: String,
    val pluginType: String,
    val source: String,
    val health: PluginHealth,
    val enabled: Boolean,
    val capabilities: List<String>,
    val composableCapabilities: List<String>,
    val configKey: String,
    val diagnostic: String,
)

data class PluginCatalogState(
    val origin: PluginCatalogOrigin,
    val entries: List<PluginCatalogEntry>,
    val truncated: Boolean,
    val error: String?,
) {
    fun query(text: String?): List<PluginCatalogEntry> {
        val needle = text?.trim()?.lowercase().orEmpty()
        if (needle.isEmpty()) return entries
        return entries.filter { it.name.lowercase().contains(needle) }
    }

    companion object {
        fun localUnavailable(): PluginCatalogState = PluginCatalogState(
            origin = PluginCatalogOrigin.LOCAL_UNAVAILABLE,
            entries = emptyList(),
            truncated = false,
            error = "Plugin state is unavailable: plugins run in the desktop runtime. " +
                "Connect to a paired desktop Zara to see its plugin catalog.",
        )
    }
}

/**
 * Strict, bounded decoder for plugin.catalog.completed entry bodies.
 * Unknown fields fail structurally; no configuration value is representable.
 */
object PluginCatalogWire {
    private const val MAX_ENTRIES = 256
    private const val MAX_CAPABILITIES = 32
    private const val MAX_FIELD_BYTES = 256
    private val CAPABILITY_REGEX = Regex("[A-Za-z0-9_.:-]{1,128}")
    private val HEALTH_BY_WIRE = PluginHealth.entries.associateBy { it.wire }

    fun decodeEntries(body: Map<String, Any?>): Pair<List<PluginCatalogEntry>, Boolean> {
        val unknown = body.keys - setOf("entries", "truncated")
        if (unknown.isNotEmpty()) throw ZaraWireException("plugin.catalog.completed body has invalid fields")
        val rawEntries = body["entries"] as? List<*> ?: throw ZaraWireException(
            "plugin.catalog.completed requires an entries list",
        )
        if (rawEntries.size > MAX_ENTRIES) throw ZaraWireException(
            "plugin.catalog.completed exceeds the entry limit",
        )
        val truncated = body["truncated"] as? Boolean ?: false
        val entries = rawEntries.map { raw -> decodeEntry(raw as? Map<*, *> ?: throw ZaraWireException(
            "plugin catalog entry must be an object",
        )) }
        return entries to truncated
    }

    private fun decodeEntry(entry: Map<*, *>): PluginCatalogEntry {
        val unknown = entry.keys.map { it as? String ?: "" }.toSet() - setOf(
            "name", "version", "plugin_type", "source", "health", "enabled",
            "capabilities", "composable_capabilities", "config_key", "diagnostic",
        )
        if (unknown.isNotEmpty()) throw ZaraWireException("plugin catalog entry has invalid fields")
        val healthWire = boundedText(entry["health"], "health")
        val health = HEALTH_BY_WIRE[healthWire] ?: throw ZaraWireException(
            "plugin catalog entry health is invalid",
        )
        return PluginCatalogEntry(
            name = boundedText(entry["name"], "name"),
            version = boundedText(entry["version"], "version"),
            pluginType = boundedText(entry["plugin_type"], "plugin_type"),
            source = boundedText(entry["source"], "source"),
            health = health,
            enabled = entry["enabled"] as? Boolean ?: false,
            capabilities = capabilities(entry["capabilities"]),
            composableCapabilities = capabilities(entry["composable_capabilities"]),
            configKey = boundedText(entry["config_key"], "config_key"),
            diagnostic = boundedText(entry["diagnostic"], "diagnostic"),
        )
    }

    private fun boundedText(value: Any?, field: String): String {
        if (value !is String) throw ZaraWireException("plugin catalog $field must be a string")
        if (value.encodeToByteArray().size > MAX_FIELD_BYTES) {
            throw ZaraWireException("plugin catalog $field exceeds byte limit")
        }
        if (value.any { it.code < 0x20 || it.code == 0x7F }) {
            throw ZaraWireException("plugin catalog $field contains control characters")
        }
        return value
    }

    private fun capabilities(value: Any?): List<String> {
        if (value == null) return emptyList()
        val names = value as? List<*> ?: throw ZaraWireException("plugin catalog capabilities must be a list")
        if (names.size > MAX_CAPABILITIES) throw ZaraWireException("plugin catalog capabilities exceed the limit")
        return names.map { name ->
            if (name !is String || CAPABILITY_REGEX.matches(name).not()) {
                throw ZaraWireException("plugin catalog capability name is invalid")
            }
            name
        }
    }
}
