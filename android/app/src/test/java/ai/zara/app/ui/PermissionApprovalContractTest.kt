package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Desktop/android mirroring contract for the approval + permission surfaces
 * (ledger slice 27): an approval card with two decisions and no deny,
 * expandable tool inputs, and a lock+person permission chip scoped to the
 * current chat. Mirrors `t/test_desktop_approval_prompt.py` and
 * `t/test_desktop_permission_menu.py`.
 */
class PermissionApprovalContractTest {

    private val zaraApp = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
    private val mainActivity = File("src/main/java/ai/zara/app/MainActivity.kt").readText()
    private val actor = File("src/main/java/ai/zara/app/runtime/ZaraTextClientActor.kt").readText()

    private val chatSurface = zaraApp.substringAfter("private fun ChatSurface(")
        .substringBefore("private fun TypingIndicator(")
    private val approvalCard = zaraApp.substringAfter("private fun ApprovalCard(")
        .substringBefore("\n@Composable")
    private val permissionChip = zaraApp.substringAfter("private fun PermissionChip(")
        .substringBefore("\n@Composable")
    private val composer = zaraApp.substringAfter("private fun CompactComposer(")
        .substringBefore("private fun ApprovalCard(")

    // Desktop test_desktop_approval_prompt.py ----------------------------------

    @Test fun `approval card renders exactly two decisions with no deny`() {
        assertTrue(zaraApp.contains("testTag(\"zara.approval.card\")"))
        assertTrue(zaraApp.contains("testTag(\"zara.approval.allow-once\")"))
        assertTrue(zaraApp.contains("testTag(\"zara.approval.allow-always\")"))
        assertTrue(approvalCard.contains("Allow once"))
        assertTrue(approvalCard.contains("Always allow"))
        assertFalse(approvalCard.contains("Deny"))
        assertFalse(approvalCard.contains("Reject"))
        assertTrue(approvalCard.contains("contentDescription = \"Allow once \${prompt.toolName}\""))
        assertTrue(approvalCard.contains("contentDescription = \"Always allow \${prompt.toolName}\""))
    }

    @Test fun `approval card expand toggle reveals the fetched inputs`() {
        assertTrue(zaraApp.contains("testTag(\"zara.approval.expand\")"))
        assertTrue(approvalCard.contains("Show tool inputs for \${prompt.toolName}"))
        assertTrue(approvalCard.contains("Hide tool inputs"))
        assertTrue(approvalCard.contains("Inputs not fetched yet"))
        assertTrue(approvalCard.contains("No inputs recorded"))
        assertTrue(chatSurface.contains("onApprovalExpand("))
    }

    @Test fun `expanding a card fetches the inputs once through the wire`() {
        assertTrue(mainActivity.contains("fetchApprovalInputs("))
        assertTrue(mainActivity.contains("expandedApprovalRuns"))
        assertTrue(mainActivity.contains("approvalInputs"))
    }

    @Test fun `pending approvals track the waiting tool event`() {
        assertTrue(mainActivity.contains("TurnActivityBlock.CommandState.Waiting"))
        assertTrue(mainActivity.contains("pendingApprovals"))
        assertTrue(zaraApp.contains("data class ApprovalPrompt("))
    }

    @Test fun `decided rows disable both decisions until the runtime terminal lands`() {
        assertTrue(mainActivity.contains("decidedApprovalRuns"))
        assertTrue(approvalCard.contains("decided"))
        assertTrue(chatSurface.contains("ApprovalCard("))
    }

    @Test fun `allow once submits the tool approve command`() {
        assertTrue(mainActivity.contains("approveTool("))
        assertTrue(mainActivity.contains("allowToolAlways("))
    }

    @Test fun `decision failures surface and re-enable the row`() {
        assertTrue(mainActivity.contains("decidedApprovalRuns = decidedApprovalRuns - prompt.toolRunId"))
        assertTrue(mainActivity.contains("operationError"))
    }

    @Test fun `approval card renders above the composer beside the steering strip`() {
        val stripIndex = chatSurface.indexOf("SteeringQueueStrip(")
        val cardIndex = chatSurface.indexOf("ApprovalCard(")
        val composerIndex = chatSurface.indexOf("CompactComposer(")
        assertTrue(stripIndex in 0 until cardIndex)
        assertTrue(cardIndex < composerIndex)
    }

    // Desktop test_desktop_permission_menu.py ----------------------------------

    @Test fun `lock and person chip sits in the composer action row`() {
        assertTrue(zaraApp.contains("testTag(\"zara.permissions.chip\")"))
        assertTrue(zaraApp.contains("PermissionsIcon"))
        // Chip invocation sits between the voice-mode button and the trailing spacer.
        val voiceMode = composer.indexOf("zara.composer.voice-mode")
        val chipCall = composer.indexOf("PermissionChip(")
        val spacer = composer.indexOf("Spacer(Modifier.weight(1f))")
        assertTrue(voiceMode in 0 until chipCall)
        assertTrue(chipCall < spacer)
    }

    @Test fun `chip menu lists both scoped sections with the desktop labels`() {
        assertTrue(permissionChip.contains("Approvals for this chat"))
        assertTrue(permissionChip.contains("File access for this chat"))
        assertTrue(permissionChip.contains("approvalPolicyItems"))
        assertTrue(permissionChip.contains("fileAccessModeItems"))
        // Desktop label tables: Ask / Allow all and the four file modes verbatim.
        assertTrue(zaraApp.contains("\"ask\" to \"Ask\""))
        assertTrue(zaraApp.contains("\"allow_all\" to \"Allow all\""))
        assertTrue(zaraApp.contains("\"ask\" to \"Prompt before tools with side effects\""))
        assertTrue(zaraApp.contains("\"allow_all\" to \"Allow every command in this chat without asking (YOLO)\""))
        assertTrue(zaraApp.contains("\"readonly\" to \"Read-only\""))
        assertTrue(zaraApp.contains("\"sandbox\" to \"Sandbox\""))
        assertTrue(zaraApp.contains("\"full\" to \"Full access\""))
    }

    @Test fun `chip checkmarks follow the active per-chat scope`() {
        assertTrue(permissionChip.contains("if (approvalPolicy == policy)"))
        assertTrue(permissionChip.contains("if (fileMode == mode)"))
        assertTrue(permissionChip.contains("approvalPolicyItems"))
        assertTrue(permissionChip.contains("fileAccessModeItems"))
    }

    @Test fun `chip accessible name mirrors the desktop summary`() {
        assertTrue(permissionChip.contains("Permissions:"))
        assertTrue(permissionChip.contains("tool(s) always allowed"))
        assertTrue(permissionChip.contains("files:"))
    }

    @Test fun `menu selections apply the per-chat policy and file mode through the wire`() {
        assertTrue(mainActivity.contains("setApprovalPolicy("))
        assertTrue(mainActivity.contains("setFileAccess("))
        assertTrue(mainActivity.contains("fetchApprovalPolicy("))
        assertTrue(mainActivity.contains("fetchFileAccess("))
    }

    @Test fun `policy mutations are optimistic and revert on failure`() {
        assertTrue(mainActivity.contains("approvalPolicies = approvalPolicies +"))
        assertTrue(mainActivity.contains("approvalPolicies = approvalPolicies + (conversationId to previousPolicy)"))
        assertTrue(mainActivity.contains("fileModes = fileModes +"))
    }

    @Test fun `permission state is cached per conversation with seeded defaults`() {
        assertTrue(mainActivity.contains("approvalPolicies[conversationId] ?: \"ask\""))
        assertTrue(mainActivity.contains("fileModes[conversationId] ?: \"sandbox\""))
    }

    @Test fun `switching conversations re-syncs the scoped state`() {
        assertTrue(mainActivity.contains("primeApprovalScope("))
    }

    @Test fun `chip hides honestly without the remote authority channel`() {
        assertTrue(chatSurface.contains("permissionsAvailable"))
        assertTrue(permissionChip.contains("if (!available) return"))
    }

    @Test fun `actor exposes the decision and policy command surface`() {
        assertTrue(actor.contains("fun approveTool("))
        assertTrue(actor.contains("fun allowToolAlways("))
        assertTrue(actor.contains("fun setApprovalPolicy("))
        assertTrue(actor.contains("fun fetchApprovalPolicy("))
        assertTrue(actor.contains("fun fetchApprovalInputs("))
        assertTrue(actor.contains("fun fetchFileAccess("))
        assertTrue(actor.contains("fun setFileAccess("))
    }
}
