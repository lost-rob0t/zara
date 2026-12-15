package ai.zara.app.ui

import java.io.File
import org.junit.Assert.assertTrue
import org.junit.Test

/**
 * Source contract for the provider gadget in the composer row (issue #619):
 * the chip slot exists, remote mode drives the daemon catalog, and
 * local/symbolic modes stay honest about on-device models.
 */
class ProviderGadgetContractTest {

    private val zaraApp = File("src/main/java/ai/zara/app/ui/ZaraApp.kt").readText()
    private val composer = zaraApp
        .substringAfter("private fun CompactComposer(")
        .substringBefore("private fun ApprovalCard(")
    private val chip = zaraApp
        .substringAfter("private fun ProviderGadgetChip(")
        .substringBefore("private val ProviderChipIcon")
    private val mainActivity = File("src/main/java/ai/zara/app/MainActivity.kt").readText()
    private val codec = File("src/main/java/ai/zara/app/runtime/ZaraTextCodec.kt").readText()
    private val controller =
        File("src/main/java/ai/zara/app/runtime/AndroidTextSessionController.kt").readText()
    private val actor = File("src/main/java/ai/zara/app/runtime/ZaraTextClientActor.kt").readText()
    private val session = File("src/main/java/ai/zara/app/AndroidAppSession.kt").readText()

    @Test fun `composer row carries the provider gadget before the send spacer`() {
        assertTrue(composer.contains("ProviderGadgetChip("))
        assertTrue(composer.indexOf("ProviderGadgetChip(") < composer.indexOf("Spacer(Modifier.weight(1f))"))
        assertTrue(zaraApp.contains("testTag(\"zara.composer.provider\")"))
    }

    @Test fun `gadget is disabled and honest outside remote mode`() {
        assertTrue(chip.contains("remoteMode"))
        assertTrue(chip.contains("provider switching is a remote-runtime capability"))
        assertTrue(chip.contains("localModel"))
    }

    @Test fun `gadget lists providers with models and marks the active one`() {
        assertTrue(chip.contains("catalog.providers.forEach"))
        assertTrue(chip.contains("Model for this session"))
        assertTrue(chip.contains("needs API key"))
        assertTrue(chip.contains("entry.id == activeProvider && model == activeModel"))
    }

    @Test fun `codec carries provider catalog and select in both directions`() {
        assertTrue(codec.contains("fun encodeProviderCatalog("))
        assertTrue(codec.contains("fun encodeProviderSelect("))
        assertTrue(codec.contains("\"provider.catalog\""))
        assertTrue(codec.contains("\"provider.select\""))
        assertTrue(codec.contains("ProviderSelected("))
        assertTrue(codec.contains("ProviderCatalogCompleted("))
        assertTrue(codec.contains("object ZaraProviders"))
    }

    @Test fun `actor and session route provider commands like authority commands`() {
        assertTrue(actor.contains("fun providerCatalog("))
        assertTrue(actor.contains("fun providerSelect("))
        assertTrue(actor.contains("ApprovalReceipt.ProviderSelection("))
        assertTrue(actor.contains("ApprovalReceipt.ProviderCatalog("))
        assertTrue(controller.contains("fun providerCatalog(): CompletableFuture<ApprovalReceipt>"))
        assertTrue(controller.contains("fun providerSelect(provider: String, model: String?"))
        assertTrue(session.contains("fun providerSelect("))
    }

    @Test fun `mainactivity primes the catalog and rolls back failed selections`() {
        assertTrue(mainActivity.contains("primeProviderCatalog()"))
        assertTrue(mainActivity.contains("fun onProviderSelected(provider: String, model: String?)"))
        assertTrue(mainActivity.contains("providerCatalogState = previous"))
        assertTrue(mainActivity.contains("selection.applied"))
        assertTrue(mainActivity.contains("providerCatalog = providerCatalogState"))
        assertTrue(mainActivity.contains("onProviderSelected = ::onProviderSelected"))
    }
}
