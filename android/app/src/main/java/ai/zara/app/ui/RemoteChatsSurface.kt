package ai.zara.app.ui

import ai.zara.app.peer.RemoteChatMessage
import ai.zara.app.peer.RemoteChatRecord
import ai.zara.app.peer.RemoteChatSummary
import ai.zara.app.peer.RemoteChatsOrigin
import ai.zara.app.peer.RemoteChatsState
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.PaddingValues
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.fillMaxWidth
import androidx.compose.foundation.layout.padding
import androidx.compose.material3.MaterialTheme
import androidx.compose.material3.Text
import androidx.compose.material3.TextButton
import androidx.compose.runtime.Composable
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.setValue
import androidx.compose.ui.Modifier
import androidx.compose.ui.text.font.FontFamily
import androidx.compose.ui.unit.dp
import ai.zara.ui.theme.ZaraSemanticTokens

@Composable
internal fun RemoteChatsSurface(
    state: RemoteChatsState?,
    busy: Boolean,
    onRefresh: () -> Unit,
    onOpenChat: (String) -> Unit,
    openedChat: RemoteChatRecord?,
    openedChatError: String?,
    padding: PaddingValues,
) {
    val tokens = LocalZaraTokens.current
    ScreenBody(padding) {
        ScreenTitle("Remote chats", "Chats the connected peer holds")
        when {
            state == null -> SectionCard("REMOTE CHATS") {
                MutedNotice(if (busy) "Loading remote chats…" else "Remote chats not loaded yet.")
                PrimaryAction(label = "Load remote chats", enabled = !busy) { onRefresh() }
            }
            state.origin == RemoteChatsOrigin.LOCAL_UNAVAILABLE -> SectionCard("NO PEER") {
                MutedNotice(state.error ?: "Remote chats are unavailable in this runtime.")
                PrimaryAction(label = "Retry after connecting", enabled = !busy) { onRefresh() }
            }
            else -> {
                SectionCard("PEER SOURCE") {
                    KeyValueRow("chats", "${state.chats.size}${if (state.truncated) " (truncated)" else ""}")
                    TextButton(enabled = !busy, onClick = onRefresh) { Text("Refresh") }
                }
                SectionCard("CHATS") {
                    if (state.chats.isEmpty()) {
                        MutedNotice(
                            "The connected peer holds no chats (or none matched).",
                        )
                    }
                    state.chats.forEach { chat ->
                        RemoteChatRow(
                            chat = chat,
                            tokens = tokens,
                            onOpen = { onOpenChat(chat.conversationId) },
                        )
                    }
                }
                if (state.truncated) {
                    SectionCard("BOUNDS") {
                        MutedNotice(
                            "The peer holds more chats than the listing limit; only the newest are shown.",
                        )
                    }
                }
                SectionCard("OPENED CHAT") {
                    val error = openedChatError
                    when {
                        error != null -> MutedNotice(error)
                        openedChat != null -> RemoteChatBody(openedChat)
                        else -> MutedNotice("Select a chat above to read it.")
                    }
                }
            }
        }
    }
}

@Composable
private fun RemoteChatRow(
    chat: RemoteChatSummary,
    tokens: ZaraSemanticTokens,
    onOpen: () -> Unit,
) {
    Column(
        modifier = Modifier.fillMaxWidth().padding(vertical = 6.dp),
        verticalArrangement = Arrangement.spacedBy(2.dp),
    ) {
        Row {
            Text(
                chat.title,
                modifier = Modifier.weight(1f),
                fontFamily = FontFamily.Monospace,
                style = MaterialTheme.typography.titleSmall,
            )
            TextButton(onClick = onOpen) { Text("Open") }
        }
        KeyValueRow("device", chat.deviceId)
        KeyValueRow("messages", "${chat.messageCount}")
        Text(
            "updated ${chat.updatedAt.take(16)}",
            color = tokens.textMuted,
            style = MaterialTheme.typography.labelSmall,
        )
    }
}

@Composable
private fun RemoteChatBody(record: RemoteChatRecord) {
    val tokens = LocalZaraTokens.current
    Column(
        modifier = Modifier.fillMaxWidth().padding(vertical = 6.dp),
        verticalArrangement = Arrangement.spacedBy(4.dp),
    ) {
        Text(
            record.title,
            fontFamily = FontFamily.Monospace,
            style = MaterialTheme.typography.titleSmall,
        )
        Text(
            "principal ${record.principalId} · device ${record.deviceId}",
            color = tokens.textMuted,
            style = MaterialTheme.typography.labelSmall,
        )
        record.messages.forEach { message ->
            RemoteChatMessageLine(message, tokens)
        }
    }
}

@Composable
private fun RemoteChatMessageLine(
    message: RemoteChatMessage,
    tokens: ZaraSemanticTokens,
) {
    var expanded by remember { mutableStateOf(true) }
    Column(modifier = Modifier.fillMaxWidth().padding(vertical = 2.dp)) {
        Text(
            "${message.role}: ${if (expanded) message.text else "…"}",
            modifier = Modifier.fillMaxWidth(),
            style = MaterialTheme.typography.bodySmall,
        )
        Text(
            message.timestamp.take(16),
            color = tokens.textMuted,
            style = MaterialTheme.typography.labelSmall,
        )
    }
}
