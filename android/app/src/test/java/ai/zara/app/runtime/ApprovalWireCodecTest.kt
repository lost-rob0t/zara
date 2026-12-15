package ai.zara.app.runtime

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertThrows
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * ZARA/1 wire contract for the approval + file-access authority channel
 * (desktop slice 26 encoders mirrored on Android): `tool.approve`,
 * `approval.policy`, `approval.always`, `approval.always.clear`,
 * `approval.inputs`, `file.access`, plus the receipt acknowledgements they
 * trigger. The clear pair mirrors the frozen desktop slice (#526); the
 * Android revoke surface that submits it arrives with the UI slice.
 */
class ApprovalWireCodecTest {

    // Encoders -----------------------------------------------------------------

    @Test fun `tool approve encodes session-scoped run id`() {
        val frames = ZaraTextCodec.encodeToolApprove("req-1", "session-1", "run-1", 10L)
        assertEquals(
            "{\"body\":{\"tool_run_id\":\"run-1\"},\"id\":\"req-1\",\"payload_count\":0," +
                "\"session_id\":\"session-1\",\"timestamp_ns\":10,\"type\":\"tool.approve\"}",
            frames[1].decodeToString(),
        )
    }

    @Test fun `tool approve rejects empty or malformed run ids`() {
        assertThrows(IllegalArgumentException::class.java) {
            ZaraTextCodec.encodeToolApprove("req-1", "session-1", "", 10L)
        }
        assertThrows(IllegalArgumentException::class.java) {
            ZaraTextCodec.encodeToolApprove("req-1", "session-1", "run 1", 10L)
        }
        assertThrows(IllegalArgumentException::class.java) {
            ZaraTextCodec.encodeToolApprove("req-1", "", "run-1", 10L)
        }
    }

    @Test fun `approval policy fetch sends an empty body with conversation scope`() {
        val frames = ZaraTextCodec.encodeApprovalPolicy("req-2", "session-1", "conversation-1", null, 11L)
        assertEquals(
            "{\"body\":{},\"conversation_id\":\"conversation-1\",\"id\":\"req-2\",\"payload_count\":0," +
                "\"session_id\":\"session-1\",\"timestamp_ns\":11,\"type\":\"approval.policy\"}",
            frames[1].decodeToString(),
        )
    }

    @Test fun `approval policy set sends the closed ask and allow_all vocabulary`() {
        val ask = ZaraTextCodec.encodeApprovalPolicy("req-3", "session-1", "conversation-1", "ask", 12L)
        assertTrue(ask[1].decodeToString().contains("\"body\":{\"policy\":\"ask\"}"))
        val allowAll = ZaraTextCodec.encodeApprovalPolicy("req-4", "session-1", "conversation-1", "allow_all", 13L)
        assertTrue(allowAll[1].decodeToString().contains("\"body\":{\"policy\":\"allow_all\"}"))
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeApprovalPolicy("req-5", "session-1", "conversation-1", "chaos", 14L)
        }
        assertThrows(IllegalArgumentException::class.java) {
            ZaraTextCodec.encodeApprovalPolicy("req-6", "session-1", "", "ask", 15L)
        }
    }

    @Test fun `approval always sends tool name and optional run id`() {
        val withoutRun = ZaraTextCodec.encodeApprovalAlways(
            "req-7", "session-1", "conversation-1", "bash", null, 16L,
        )
        assertEquals(
            "{\"body\":{\"tool_name\":\"bash\"},\"conversation_id\":\"conversation-1\",\"id\":\"req-7\"," +
                "\"payload_count\":0,\"session_id\":\"session-1\",\"timestamp_ns\":16,\"type\":\"approval.always\"}",
            withoutRun[1].decodeToString(),
        )
        val withRun = ZaraTextCodec.encodeApprovalAlways(
            "req-8", "session-1", "conversation-1", "bash", "run-1", 17L,
        )
        assertEquals(
            "{\"body\":{\"tool_name\":\"bash\",\"tool_run_id\":\"run-1\"},\"conversation_id\":\"conversation-1\"," +
                "\"id\":\"req-8\",\"payload_count\":0,\"session_id\":\"session-1\",\"timestamp_ns\":17," +
                "\"type\":\"approval.always\"}",
            withRun[1].decodeToString(),
        )
    }

    @Test fun `approval always rejects blank or oversized tool names`() {
        assertThrows(IllegalArgumentException::class.java) {
            ZaraTextCodec.encodeApprovalAlways("req-9", "session-1", "conversation-1", "  ", null, 18L)
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeApprovalAlways(
                "req-10", "session-1", "conversation-1", "bash\u0007", null, 19L,
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeApprovalAlways(
                "req-11", "session-1", "conversation-1", "x".repeat(257), null, 20L,
            )
        }
    }

    @Test fun `approval inputs sends only the run id`() {
        val frames = ZaraTextCodec.encodeApprovalInputs("req-12", "session-1", "run-1", 21L)
        assertEquals(
            "{\"body\":{\"tool_run_id\":\"run-1\"},\"id\":\"req-12\",\"payload_count\":0," +
                "\"session_id\":\"session-1\",\"timestamp_ns\":21,\"type\":\"approval.inputs\"}",
            frames[1].decodeToString(),
        )
        assertFalse(frames[1].decodeToString().contains("conversation_id"))
    }

    @Test fun `file access fetch and set use the closed mode vocabulary`() {
        val fetch = ZaraTextCodec.encodeFileAccess("req-13", "session-1", "conversation-1", null, 22L)
        assertEquals(
            "{\"body\":{},\"conversation_id\":\"conversation-1\",\"id\":\"req-13\",\"payload_count\":0," +
                "\"session_id\":\"session-1\",\"timestamp_ns\":22,\"type\":\"file.access\"}",
            fetch[1].decodeToString(),
        )
        val set = ZaraTextCodec.encodeFileAccess("req-14", "session-1", "conversation-1", "sandbox", 23L)
        assertTrue(set[1].decodeToString().contains("\"body\":{\"mode\":\"sandbox\"}"))
        for (mode in listOf("readonly", "ask", "sandbox", "full")) {
            ZaraTextCodec.encodeFileAccess("req-x", "session-1", "conversation-1", mode, 24L)
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeFileAccess("req-15", "session-1", "conversation-1", "yolo", 25L)
        }
    }

    // Acknowledgement decoders -------------------------------------------------

    @Test fun `plain approval acknowledgements decode with reply correlation`() {
        val approved = ZaraTextCodec.decode(
            frames(
                "{\"id\":\"ack-1\",\"payload_count\":0,\"reply_to\":\"req-1\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":5,\"type\":\"tool.approve.accepted\"}",
            )
        )
        assertEquals(
            TextServerMessage.CommandAcknowledged(
                id = "ack-1", replyTo = "req-1", sessionId = "session-1",
            ),
            approved,
        )

        val always = ZaraTextCodec.decode(
            frames(
                "{\"conversation_id\":\"conversation-1\",\"id\":\"ack-2\",\"payload_count\":0," +
                    "\"reply_to\":\"req-2\",\"session_id\":\"session-1\",\"timestamp_ns\":6," +
                    "\"type\":\"approval.always.accepted\"}",
            )
        )
        assertEquals(
            TextServerMessage.CommandAcknowledged(
                id = "ack-2", replyTo = "req-2", sessionId = "session-1",
            ),
            always,
        )
    }

    @Test fun `plain approval acknowledgements reject bodies and turn correlation`() {
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"body\":{\"extra\":1},\"id\":\"ack-1\",\"payload_count\":0,\"reply_to\":\"req-1\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":5,\"type\":\"tool.approve.accepted\"}",
                )
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"id\":\"ack-1\",\"payload_count\":0,\"reply_to\":\"req-1\",\"seq\":1," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":5,\"type\":\"tool.approve.accepted\"}",
                )
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"id\":\"ack-1\",\"payload_count\":0,\"session_id\":\"session-1\"," +
                        "\"timestamp_ns\":5,\"type\":\"tool.approve.accepted\"}",
                )
            )
        }
    }

    @Test fun `approval policy receipt decodes policy with allowed tools`() {
        val receipt = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"allowed_tools\":[\"bash\",\"web_search\"],\"conversation_id\":\"conversation-1\"," +
                    "\"policy\":\"allow_all\"},\"conversation_id\":\"conversation-1\",\"id\":\"ack-3\"," +
                    "\"payload_count\":0,\"reply_to\":\"req-3\",\"session_id\":\"session-1\",\"timestamp_ns\":7," +
                    "\"type\":\"approval.policy.accepted\"}",
            )
        ) as TextServerMessage.ApprovalPolicyAccepted
        assertEquals("req-3", receipt.replyTo)
        assertEquals("conversation-1", receipt.conversationId)
        assertEquals("allow_all", receipt.policy)
        assertEquals(listOf("bash", "web_search"), receipt.allowedTools)
    }

    @Test fun `approval policy receipt rejects invalid bodies`() {
        assertThrows(ZaraWireException::class.java) {
            decodePolicyAck("{\"allowed_tools\":[],\"conversation_id\":\"c\",\"policy\":\"chaos\"}")
        }
        assertThrows(ZaraWireException::class.java) {
            decodePolicyAck("{\"allowed_tools\":[],\"conversation_id\":\"c\"}")
        }
        assertThrows(ZaraWireException::class.java) {
            decodePolicyAck("{\"allowed_tools\":\"bash\",\"conversation_id\":\"c\",\"policy\":\"ask\"}")
        }
        assertThrows(ZaraWireException::class.java) {
            decodePolicyAck("{\"allowed_tools\":[\"\"],\"conversation_id\":\"c\",\"policy\":\"ask\"}")
        }
        assertThrows(ZaraWireException::class.java) {
            decodePolicyAck(
                "{\"allowed_tools\":[],\"conversation_id\":\"c\",\"policy\":\"ask\",\"extra\":1}",
            )
        }
    }

    @Test fun `approval inputs receipt decodes tool name with inputs preview`() {
        val receipt = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"inputs\":\"{\\\"command\\\":\\\"ls\\\"}\",\"tool_name\":\"bash\"}," +
                    "\"id\":\"ack-4\",\"payload_count\":0,\"reply_to\":\"req-4\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":8,\"type\":\"approval.inputs.accepted\"}",
            )
        ) as TextServerMessage.ApprovalInputsAccepted
        assertEquals("req-4", receipt.replyTo)
        assertEquals("bash", receipt.toolName)
        assertEquals("{\"command\":\"ls\"}", receipt.inputs)
    }

    @Test fun `approval inputs receipt rejects conversation scope and malformed bodies`() {
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"body\":{\"inputs\":\"x\",\"tool_name\":\"bash\"},\"conversation_id\":\"c\"," +
                        "\"id\":\"ack-4\",\"payload_count\":0,\"reply_to\":\"req-4\"," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":8,\"type\":\"approval.inputs.accepted\"}",
                )
            )
        }
        assertThrows(ZaraWireException::class.java) {
            decodeInputsAck("{\"tool_name\":\"bash\"}")
        }
        assertThrows(ZaraWireException::class.java) {
            decodeInputsAck("{\"inputs\":\"x\"}")
        }
        assertThrows(ZaraWireException::class.java) {
            decodeInputsAck("{\"inputs\":\"x\",\"tool_name\":\"bash\",\"extra\":1}")
        }
    }

    @Test fun `file access receipt decodes conversation mode and revision`() {
        val receipt = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"conversation_id\":\"conversation-1\",\"mode\":\"sandbox\",\"revision\":3}," +
                    "\"conversation_id\":\"conversation-1\",\"id\":\"ack-5\",\"payload_count\":0," +
                    "\"reply_to\":\"req-5\",\"session_id\":\"session-1\",\"timestamp_ns\":9," +
                    "\"type\":\"file.access.accepted\"}",
            )
        ) as TextServerMessage.FileAccessAccepted
        assertEquals("req-5", receipt.replyTo)
        assertEquals("conversation-1", receipt.conversationId)
        assertEquals("sandbox", receipt.mode)
        assertEquals(3L, receipt.revision)
    }

    @Test fun `file access receipt rejects invalid modes and revisions`() {
        assertThrows(ZaraWireException::class.java) {
            decodeFileAccessAck("{\"conversation_id\":\"c\",\"mode\":\"yolo\",\"revision\":1}")
        }
        assertThrows(ZaraWireException::class.java) {
            decodeFileAccessAck("{\"conversation_id\":\"c\",\"mode\":\"sandbox\",\"revision\":-1}")
        }
        assertThrows(ZaraWireException::class.java) {
            decodeFileAccessAck("{\"conversation_id\":\"c\",\"mode\":\"sandbox\"}")
        }
        assertThrows(ZaraWireException::class.java) {
            decodeFileAccessAck("{\"conversation_id\":\"\",\"mode\":\"sandbox\",\"revision\":1}")
        }
    }

    private fun decodePolicyAck(body: String): TextServerMessage = ZaraTextCodec.decode(
        frames(
            "{\"body\":$body,\"conversation_id\":\"c\",\"id\":\"ack\",\"payload_count\":0," +
                "\"reply_to\":\"req\",\"session_id\":\"session-1\",\"timestamp_ns\":7," +
                "\"type\":\"approval.policy.accepted\"}",
        )
    )

    private fun decodeInputsAck(body: String): TextServerMessage = ZaraTextCodec.decode(
        frames(
            "{\"body\":$body,\"id\":\"ack\",\"payload_count\":0,\"reply_to\":\"req\"," +
                "\"session_id\":\"session-1\",\"timestamp_ns\":8,\"type\":\"approval.inputs.accepted\"}",
        )
    )

    private fun decodeFileAccessAck(body: String): TextServerMessage = ZaraTextCodec.decode(
        frames(
            "{\"body\":$body,\"conversation_id\":\"c\",\"id\":\"ack\",\"payload_count\":0," +
                "\"reply_to\":\"req\",\"session_id\":\"session-1\",\"timestamp_ns\":9," +
                "\"type\":\"file.access.accepted\"}",
        )
    )

    @Test fun `approval always clear sends the closed tool name body`() {
        val frames = ZaraTextCodec.encodeApprovalAlwaysClear(
            "req-16", "session-1", "conversation-1", "bash", 26L,
        )
        assertEquals(
            "{\"body\":{\"tool_name\":\"bash\"},\"conversation_id\":\"conversation-1\",\"id\":\"req-16\"," +
                "\"payload_count\":0,\"session_id\":\"session-1\",\"timestamp_ns\":26," +
                "\"type\":\"approval.always.clear\"}",
            frames[1].decodeToString(),
        )
    }

    @Test fun `approval always clear rejects blank or oversized tool names`() {
        assertThrows(IllegalArgumentException::class.java) {
            ZaraTextCodec.encodeApprovalAlwaysClear("req-17", "session-1", "conversation-1", "  ", 27L)
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeApprovalAlwaysClear(
                "req-18", "session-1", "conversation-1", "bash\u0007", 28L,
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.encodeApprovalAlwaysClear(
                "req-19", "session-1", "conversation-1", "x".repeat(257), 29L,
            )
        }
        assertThrows(IllegalArgumentException::class.java) {
            ZaraTextCodec.encodeApprovalAlwaysClear("req-20", "", "conversation-1", "bash", 30L)
        }
    }

    @Test fun `approval always clear receipt decodes revocation with fresh policy state`() {
        val receipt = ZaraTextCodec.decode(
            frames(
                "{\"body\":{\"allowed_tools\":[\"web_search\"],\"conversation_id\":\"conversation-1\"," +
                    "\"policy\":\"ask\",\"revoked\":true},\"conversation_id\":\"conversation-1\"," +
                    "\"id\":\"ack-6\",\"payload_count\":0,\"reply_to\":\"req-16\"," +
                    "\"session_id\":\"session-1\",\"timestamp_ns\":31," +
                    "\"type\":\"approval.always.clear.accepted\"}",
            )
        ) as TextServerMessage.ApprovalAlwaysCleared
        assertEquals("req-16", receipt.replyTo)
        assertEquals("conversation-1", receipt.conversationId)
        assertEquals("ask", receipt.policy)
        assertEquals(listOf("web_search"), receipt.allowedTools)
        assertTrue(receipt.revoked)
    }

    @Test fun `approval always clear receipt decodes the no-op revocation`() {
        val receipt = decodeClearAck(
            "{\"allowed_tools\":[\"bash\"],\"conversation_id\":\"conversation-1\"," +
                "\"policy\":\"ask\",\"revoked\":false}",
        ) as TextServerMessage.ApprovalAlwaysCleared
        assertEquals("req", receipt.replyTo)
        assertEquals("bash", receipt.allowedTools.single())
        assertFalse(receipt.revoked)
    }

    @Test fun `approval always clear receipt rejects invalid bodies`() {
        assertThrows(ZaraWireException::class.java) {
            decodeClearAck(
                "{\"allowed_tools\":[],\"conversation_id\":\"c\",\"policy\":\"ask\",\"revoked\":true,\"extra\":1}",
            )
        }
        assertThrows(ZaraWireException::class.java) {
            decodeClearAck("{\"allowed_tools\":[],\"conversation_id\":\"c\",\"policy\":\"ask\"}")
        }
        assertThrows(ZaraWireException::class.java) {
            decodeClearAck(
                "{\"allowed_tools\":[],\"conversation_id\":\"c\",\"policy\":\"ask\",\"revoked\":\"yes\"}",
            )
        }
        assertThrows(ZaraWireException::class.java) {
            decodeClearAck(
                "{\"allowed_tools\":[],\"conversation_id\":\"c\",\"policy\":\"chaos\",\"revoked\":true}",
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"body\":{\"allowed_tools\":[],\"conversation_id\":\"c\",\"policy\":\"ask\",\"revoked\":true}," +
                        "\"id\":\"ack\",\"payload_count\":0,\"reply_to\":\"req\",\"seq\":1," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":7," +
                        "\"type\":\"approval.always.clear.accepted\"}",
                )
            )
        }
        assertThrows(ZaraWireException::class.java) {
            ZaraTextCodec.decode(
                frames(
                    "{\"body\":{\"allowed_tools\":[],\"conversation_id\":\"c\",\"policy\":\"ask\",\"revoked\":true}," +
                        "\"id\":\"ack\",\"payload_count\":0," +
                        "\"session_id\":\"session-1\",\"timestamp_ns\":7," +
                        "\"type\":\"approval.always.clear.accepted\"}",
                )
            )
        }
    }

    private fun decodeClearAck(body: String): TextServerMessage = ZaraTextCodec.decode(
        frames(
            "{\"body\":$body,\"conversation_id\":\"c\",\"id\":\"ack\",\"payload_count\":0," +
                "\"reply_to\":\"req\",\"session_id\":\"session-1\",\"timestamp_ns\":7," +
                "\"type\":\"approval.always.clear.accepted\"}",
        )
    )

    private fun frames(json: String): List<ByteArray> =
        listOf("ZARA/1".encodeToByteArray(), json.encodeToByteArray())
}
