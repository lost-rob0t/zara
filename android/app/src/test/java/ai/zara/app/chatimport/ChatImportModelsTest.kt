package ai.zara.app.chatimport

import org.junit.Assert.assertEquals
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Contract tests for the bounded decode of the merged zara-chat-import
 * plugin's JSON results (desktop parity: the same payloads the desktop
 * surface renders). The UI holds no parsing logic beyond this decode.
 */
class ChatImportModelsTest {

    private val previewJson = """
        {
          "status": "preview",
          "provider": "chatgpt",
          "path": "/scratch/upload-1/threads.zip",
          "export_sha": "abc123",
          "conversation_count": 3,
          "date_window": {"earliest": "2024-11-15T00:00:00", "latest": "2026-12-09T00:00:00", "undated": 1},
          "model_eras": {"gpt-4o": 2, "gpt-4.1": 1},
          "scopes": {"personal": 2, "social": 1},
          "account_email_masked": "u***@e***",
          "excluded_conversation_ids": ["id-2"],
          "do_not_remember": ["id-3"],
          "conversations_truncated": false,
          "conversations": [
            {"conversation_id": "id-1", "title": "First", "memory_scope": "personal", "dated": true, "is_do_not_remember": false, "excluded": false, "msg_counts": {"user": 4, "assistant": 4}},
            {"conversation_id": "id-2", "title": "Second", "memory_scope": "personal", "dated": true, "is_do_not_remember": false, "excluded": true, "msg_counts": {"user": 2}},
            {"conversation_id": "id-3", "title": "Third", "memory_scope": "social", "dated": false, "is_do_not_remember": true, "excluded": false, "msg_counts": {}}
          ],
          "consent_hint": "dry-run preview: nothing was stored."
        }
    """.trimIndent()

    @Test fun `preview decode exposes the parity payload fields`() {
        val preview = ChatImportPayloads.parsePreview(previewJson)
        assertEquals("chatgpt", preview.provider)
        assertEquals(3, preview.conversationCount)
        assertEquals("2024-11-15T00:00:00", preview.earliest)
        assertEquals("2026-12-09T00:00:00", preview.latest)
        assertEquals(1, preview.undated)
        assertEquals(mapOf("gpt-4o" to 2, "gpt-4.1" to 1), preview.modelEras)
        assertEquals(2, preview.personalCount)
        assertEquals(1, preview.socialCount)
        assertEquals(3, preview.rows.size)
        assertEquals(false, preview.truncated)
        assertEquals("dry-run preview: nothing was stored.", preview.consentHint)
    }

    @Test fun `preview keeps the account email masked and never reconstructs it`() {
        val preview = ChatImportPayloads.parsePreview(previewJson)
        assertEquals("u***@e***", preview.maskedEmail)
        assertTrue(preview.maskedEmail!!.contains("***"))
    }

    @Test fun `preview rows carry the do-not-remember and exclusion marks`() {
        val preview = ChatImportPayloads.parsePreview(previewJson)
        val third = preview.rows[2]
        assertEquals("id-3", third.conversationId)
        assertEquals(true, third.doNotRemember)
        assertEquals("social", third.memoryScope)
        assertEquals(false, third.dated)
        assertEquals(listOf("id-3"), preview.doNotRememberIds)
        val second = preview.rows[1]
        assertEquals(true, second.excluded)
    }

    @Test fun `preview rows summarize message counts`() {
        val preview = ChatImportPayloads.parsePreview(previewJson)
        assertEquals(8, preview.rows[0].messageCount)
        assertEquals(2, preview.rows[1].messageCount)
        assertEquals(0, preview.rows[2].messageCount)
    }

    @Test fun `preview decode refuses a payload that is not a preview`() {
        val error = assertFails { ChatImportPayloads.parsePreview("""{"status":"error","error":"no"}""") }
        assertTrue(error.message!!.contains("preview"))
    }

    @Test fun `imported report exposes stored counts and the forget hint`() {
        val report = ChatImportPayloads.parseReport(
            """
            {
              "status": "imported",
              "source": "chatgpt",
              "path": "/scratch/upload-1/threads.zip",
              "export_sha": "abc123",
              "personal": {"stored": 9, "skipped_excluded": 2, "skipped_do_not_remember": 1},
              "social": {"stored": 4, "skipped_excluded": 0, "skipped_do_not_remember": 0},
              "manifest_updated": true,
              "forget_hint": "forget_chat_import(source='chatgpt')"
            }
            """.trimIndent(),
        )
        val imported = report as ChatImportReport.Imported
        assertEquals("chatgpt", imported.source)
        assertEquals(9, imported.personal.stored)
        assertEquals(2, imported.personal.skippedExcluded)
        assertEquals(1, imported.personal.skippedDoNotRemember)
        assertEquals(4, imported.social!!.stored)
        assertEquals("forget_chat_import(source='chatgpt')", imported.forgetHint)
    }

    @Test fun `imported report tolerates a null social half`() {
        val report = ChatImportPayloads.parseReport(
            """
            {
              "status": "imported",
              "source": "opencode",
              "personal": {"stored": 5, "skipped_excluded": 0, "skipped_do_not_remember": 0},
              "social": null,
              "forget_hint": "forget_chat_import(source='opencode')"
            }
            """.trimIndent(),
        )
        val imported = report as ChatImportReport.Imported
        assertNull(imported.social)
        assertEquals(5, imported.personal.stored)
    }

    @Test fun `partial failure renders distinctly with the recovery hint`() {
        val report = ChatImportPayloads.parseReport(
            """
            {
              "status": "error",
              "error": "import failed before completion: consent refused (4 social records stored)",
              "source": "discord",
              "path": "/scratch/upload-2/export.zip",
              "partial_state": {
                "social": {"stored": 4, "skipped_excluded": 0, "skipped_do_not_remember": 0},
                "personal": null
              },
              "recovery_hint": "If any records were stored, forget_chat_import(source='discord') removes them; fix the refusal or failure and re-run the import."
            }
            """.trimIndent(),
        )
        val partial = report as ChatImportReport.Partial
        assertTrue(partial.message.contains("import failed before completion"))
        assertEquals(4, partial.social!!.stored)
        assertNull(partial.personal)
        assertTrue(partial.recoveryHint.contains("forget_chat_import(source='discord')"))
    }

    @Test fun `plain failure carries the plugin's actionable message`() {
        val report = ChatImportPayloads.parseReport(
            """{"status": "error", "error": "export could not be parsed: corrupt shard 12"}""",
        )
        val failure = report as ChatImportReport.Failure
        assertTrue(failure.message.contains("corrupt shard 12"))
    }

    @Test fun `forget preview and purge results decode`() {
        val forgetPreview = ChatImportPayloads.parseForget(
            """
            {
              "status": "preview",
              "would_purge": {"source": "chatgpt", "records": 13},
              "archive": {"path": "/scratch/upload-1/threads.zip"},
              "consent_hint": "pass consent=true to purge."
            }
            """.trimIndent(),
        )
        assertEquals(ChatImportForget.Kind.PREVIEW, forgetPreview.kind)
        assertEquals(13, forgetPreview.wouldPurgeRecords)
        assertNull(forgetPreview.deleted)

        val purged = ChatImportPayloads.parseForget(
            """
            {
              "status": "purged",
              "source": "chatgpt",
              "deleted": 13,
              "by_kind": {"imported": 9},
              "manifest_updated": true
            }
            """.trimIndent(),
        )
        assertEquals(ChatImportForget.Kind.PURGED, purged.kind)
        assertEquals(13, purged.deleted)
    }

    @Test fun `oversized row lists stay bounded`() {
        val rows = (1..500).joinToString(",") { index ->
            """{"conversation_id": "id-$index", "title": "t", "memory_scope": "personal",
                "dated": true, "is_do_not_remember": false, "excluded": false, "msg_counts": {}}"""
        }
        val preview = ChatImportPayloads.parsePreview(
            """
            {
              "status": "preview", "provider": "chatgpt", "path": "/p", "export_sha": "",
              "conversation_count": 500,
              "date_window": {"earliest": null, "latest": null, "undated": 0},
              "model_eras": {}, "scopes": {"personal": 500, "social": 0},
              "conversations_truncated": true,
              "conversations": [$rows]
            }
            """.trimIndent(),
        )
        assertEquals(ChatImportPayloads.MAX_PREVIEW_ROWS, preview.rows.size)
        assertEquals(true, preview.truncated)
    }

    private fun assertFails(block: () -> Unit): Exception {
        try {
            block()
        } catch (error: Exception) {
            return error
        }
        throw AssertionError("expected the decode to fail")
    }
}
