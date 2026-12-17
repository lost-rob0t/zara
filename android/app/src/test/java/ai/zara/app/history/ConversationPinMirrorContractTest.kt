package ai.zara.app.history

import java.io.File
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Per-chat model pin mirror (milestone settings_providers_pages, slice 6):
 * Android persists the same pin snapshot columns as Desktop in the shared
 * portable schema so a conversation pinned on one surface keeps its
 * provider/model/endpoint/key-source identity on the other.
 */
class ConversationPinMirrorContractTest {

    private val store = File("src/main/java/ai/zara/app/history/PortableConversationStore.kt").readText()
    private val schema = File("../../zara/conversation_schema.sql").readText()

    @Test
    fun `schema contract is v5 with the pin snapshot columns`() {
        assertTrue(schema.contains("schema v5"))
        assertTrue(schema.contains("provider_endpoint TEXT NOT NULL DEFAULT ''"))
        assertTrue(schema.contains("provider_key_source TEXT NOT NULL DEFAULT ''"))
        assertTrue(schema.contains("skills TEXT"))
        assertEquals(5, ConversationHistoryContract.schemaVersion)
    }

    @Test
    fun `conversation rows carry the pin snapshot fields`() {
        assertTrue(store.contains("val providerEndpoint: String = \"\""))
        assertTrue(store.contains("val providerKeySource: String = \"\""))
        assertTrue(store.contains("val skills: List<String>? = null"))
        assertTrue(store.contains("getColumnIndexOrThrow(\"provider_endpoint\")"))
        assertTrue(store.contains("getColumnIndexOrThrow(\"provider_key_source\")"))
        assertTrue(store.contains("nullableString(\"skills\")"))
    }

    @Test
    fun `legacy v4 databases gain the pin columns in place`() {
        assertTrue(store.contains("repairPinColumns(db, \"desktop_conversations\")"))
        assertTrue(store.contains("ALTER TABLE \$table ADD COLUMN \$column TEXT NOT NULL DEFAULT ''"))
        assertTrue(store.contains("ALTER TABLE \$table ADD COLUMN skills TEXT"))
    }

    @Test
    fun `pin snapshots persist through the store api`() {
        assertTrue(store.contains("fun recordPinSnapshot("))
        assertTrue(store.contains("provider_endpoint"))
        assertTrue(store.contains("provider_key_source"))
        assertTrue(store.contains("skills"))
    }
}
