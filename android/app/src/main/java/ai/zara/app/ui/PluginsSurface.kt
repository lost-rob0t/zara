package ai.zara.app.ui

import ai.zara.app.plugins.PluginCatalogEntry
import ai.zara.app.plugins.PluginCatalogOrigin
import ai.zara.app.plugins.PluginCatalogState
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.PaddingValues
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.padding
import androidx.compose.material3.MaterialTheme
import androidx.compose.material3.OutlinedTextField
import androidx.compose.material3.Text
import androidx.compose.material3.TextButton
import androidx.compose.runtime.Composable
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.runtime.setValue
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.text.font.FontFamily
import androidx.compose.ui.unit.dp
import ai.zara.ui.theme.ZaraSemanticTokens

@Composable
internal fun PluginsSurface(
    state: PluginCatalogState?,
    busy: Boolean,
    onRefresh: () -> Unit,
    onImportChatHistory: () -> Unit = {},
    padding: PaddingValues,
) {
    var search by rememberSaveable { mutableStateOf("") }
    ScreenBody(padding) {
        ScreenTitle("Plugins", "Desktop runtime plugin catalog and health")
        when {
            state == null -> SectionCard("PLUGIN CATALOG") {
                MutedNotice(if (busy) "Loading plugin catalog…" else "Plugin catalog not loaded yet.")
                PrimaryAction(label = "Load plugin catalog", enabled = !busy) { onRefresh() }
            }
            state.origin == PluginCatalogOrigin.LOCAL_UNAVAILABLE -> SectionCard("PLUGIN RUNTIME") {
                MutedNotice(state.error ?: "Plugin state is unavailable in this runtime.")
                PrimaryAction(label = "Retry after connecting", enabled = !busy) { onRefresh() }
            }
            else -> {
                val entries = state.entries
                SectionCard("RUNTIME SOURCE") {
                    KeyValueRow("source", "remote desktop runtime")
                    KeyValueRow("plugins", "${entries.size}${if (state.truncated) " (truncated)" else ""}")
                    TextButton(enabled = !busy, onClick = onRefresh) { Text("Refresh") }
                }
                SectionCard("SEARCH") {
                    OutlinedTextField(
                        value = search,
                        onValueChange = { search = it },
                        modifier = Modifier.fillMaxWidth(),
                        label = { Text("Filter by plugin name") },
                        singleLine = true,
                    )
                }
                val filtered = state.query(search)
                SectionCard("INSTALLED PLUGINS") {
                    if (filtered.isEmpty()) {
                        MutedNotice(
                            if (entries.isEmpty()) {
                                "No plugins are installed or discovered in the connected runtime."
                            } else {
                                "No plugin matches this filter."
                            }
                        )
                    }
                    filtered.forEach { entry ->
                        PluginEntryCard(entry)
                        if (entry.name == "zara-chat-import" && entry.enabled) {
                            SectionCard("CHAT HISTORY") {
                                MutedNotice("Import a chat export into the desktop runtime with an explicit consent gate.")
                                androidx.compose.material3.Button(
                                    modifier = Modifier.testTag("zara.chatimport.entry"),
                                    enabled = !busy,
                                    onClick = onImportChatHistory,
                                ) { Text("Import chat history") }
                            }
                        }
                    }
                }
                if (state.truncated) {
                    SectionCard("BOUNDS") {
                        MutedNotice(
                            "The runtime catalog exceeded the projection limit; only the first entries are shown.",
                        )
                    }
                }
            }
        }
    }
}

@Composable
private fun PluginEntryCard(entry: PluginCatalogEntry) {
    val tokens = LocalZaraTokens.current
    Column(
        modifier = Modifier.fillMaxWidth().padding(vertical = 6.dp),
        verticalArrangement = Arrangement.spacedBy(2.dp),
    ) {
        Row(verticalAlignment = Alignment.CenterVertically) {
            Text(
                entry.name,
                modifier = Modifier.padding(end = 8.dp),
                fontFamily = FontFamily.Monospace,
                style = MaterialTheme.typography.titleSmall,
            )
            Text(
                healthLabel(entry),
                color = healthColor(entry.health.wire, tokens),
                style = MaterialTheme.typography.labelMedium,
            )
        }
        if (entry.version.isNotBlank()) KeyValueRow("version", entry.version)
        KeyValueRow("source", entry.source)
        Text(
            if (entry.enabled) "enabled" else "disabled",
            color = tokens.textMuted,
            style = MaterialTheme.typography.labelSmall,
        )
        if (entry.capabilities.isNotEmpty()) {
            KeyValueRow("capabilities", entry.capabilities.joinToString(", "))
        }
        if (entry.composableCapabilities.isNotEmpty()) {
            KeyValueRow("may compose", entry.composableCapabilities.joinToString(", "))
        }
        if (entry.configKey.isNotBlank()) KeyValueRow("configure", entry.configKey)
        if (entry.diagnostic.isNotBlank()) {
            Text(
                entry.diagnostic,
                color = tokens.error,
                style = MaterialTheme.typography.bodySmall,
            )
        }
    }
}

@Composable
private fun healthLabel(entry: PluginCatalogEntry): String = entry.health.wire

internal fun healthColor(health: String, tokens: ZaraSemanticTokens) = when (health) {
    "ready" -> tokens.secondary
    "disabled" -> tokens.textMuted
    "degraded" -> tokens.warning
    else -> tokens.error
}
