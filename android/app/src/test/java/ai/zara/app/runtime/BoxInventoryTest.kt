package ai.zara.app.runtime

import java.io.File
import java.nio.file.Files
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class BoxInventoryTest {

    private fun tempInventoryFile(): File {
        val root = Files.createTempDirectory("zara-box-inventory").toFile()
        return File(root, "box-inventory.bin")
    }

    private fun entry(
        name: String,
        host: String = "box.example",
        user: String? = "operator",
        sshPort: Int = DEFAULT_BOX_SSH_PORT,
        remotePort: Int = DEFAULT_BOX_REMOTE_PORT,
        jump: String? = null,
    ): BoxEntry = BoxEntry.create(
        name = name,
        host = host,
        user = user,
        sshPort = sshPort,
        remotePort = remotePort,
        jump = jump,
    )

    @Test fun `round trip persists boxes sorted with the active selection`() {
        val file = tempInventoryFile()
        val inventory = BoxInventory(file)
        inventory.add(entry("zeta"))
        inventory.add(entry("alpha", host = "alpha.example", remotePort = 17866))
        inventory.setActive("alpha")

        val reloaded = BoxInventory(file)
        assertEquals(listOf("alpha", "zeta"), reloaded.boxes().map { it.name })
        assertEquals("alpha", reloaded.activeBoxName())
        assertEquals("alpha.example", reloaded.activeBox()?.host)
        assertEquals(17866, reloaded.activeBox()?.remotePort)
        assertEquals("operator@alpha.example", reloaded.activeBox()?.sshDestination)
        assertEquals(DEFAULT_BOX_SSH_PORT, reloaded.activeBox()?.sshPort)
    }

    @Test fun `duplicate names are rejected and the store stays intact`() {
        val inventory = BoxInventory(tempInventoryFile())
        inventory.add(entry("dup"))

        try {
            inventory.add(entry("dup", host = "other.example"))
            throw AssertionError("duplicate box name was accepted")
        } catch (expected: IllegalArgumentException) {
            assertTrue(expected.message!!.contains("already exists"))
        }
        assertEquals(listOf("dup"), inventory.boxes().map { it.name })
        assertEquals("box.example", inventory.boxes().single().host)
    }

    @Test fun `invalid entries fail closed`() {
        val inventory = BoxInventory(tempInventoryFile())
        val failures = listOf<Pair<String, () -> Unit>>(
            "blank name" to { inventory.add(entry("")) },
            "name with whitespace" to { inventory.add(entry("bad name")) },
            "name starting with punctuation" to { inventory.add(entry("-ok")) },
            "name with slash" to { inventory.add(entry("bad/name")) },
            "blank host" to { inventory.add(entry("ok", host = "  ")) },
            "host with whitespace" to { inventory.add(entry("ok", host = "box example")) },
            "host embedding credentials" to { inventory.add(entry("ok", host = "op@box.example")) },
            "blank user" to { inventory.add(entry("ok", user = " ")) },
            "user embedding credentials" to { inventory.add(entry("ok", user = "op:secret")) },
            "ssh port zero" to { inventory.add(entry("ok", sshPort = 0)) },
            "ssh port too large" to { inventory.add(entry("ok", sshPort = 70_000)) },
            "remote port zero" to { inventory.add(entry("ok", remotePort = 0)) },
            "remote port too large" to { inventory.add(entry("ok", remotePort = 65_536)) },
            "jump with whitespace" to { inventory.add(entry("ok", jump = "jump host")) },
        )
        for ((label, attempt) in failures) {
            try {
                attempt()
                throw AssertionError("invalid box accepted: $label")
            } catch (expected: IllegalArgumentException) {
                assertFalse(expected.message.isNullOrBlank())
            }
        }
        assertTrue(inventory.boxes().isEmpty())
    }

    @Test fun `active selection validates existence and removal clears it`() {
        val inventory = BoxInventory(tempInventoryFile())
        inventory.add(entry("one"))
        inventory.add(entry("two"))
        inventory.setActive("one")

        try {
            inventory.setActive("missing")
            throw AssertionError("active selection accepted an unknown box")
        } catch (expected: IllegalArgumentException) {
            assertTrue(expected.message!!.contains("no box named"))
        }
        assertEquals("one", inventory.activeBoxName())

        inventory.remove("one")
        assertNull(inventory.activeBoxName())
        assertEquals(listOf("two"), inventory.boxes().map { it.name })

        inventory.setActive("two")
        try {
            inventory.remove("three")
            throw AssertionError("removal accepted an unknown box")
        } catch (expected: IllegalArgumentException) {
            assertTrue(expected.message!!.contains("no box named"))
        }
        assertEquals("two", inventory.activeBoxName())
    }

    @Test fun `missing store yields no boxes so the legacy direct endpoint survives`() {
        val inventory = BoxInventory(tempInventoryFile())
        assertTrue(inventory.boxes().isEmpty())
        assertNull(inventory.activeBoxName())
    }

    @Test fun `corrupt store fails closed to an empty inventory`() {
        val root = Files.createTempDirectory("zara-box-inventory-corrupt").toFile()
        val file = File(root, "box-inventory.bin")
        file.writeText("not-zara-boxes")
        assertTrue(BoxInventory(file).boxes().isEmpty())
        assertNull(BoxInventory(file).activeBoxName())

        file.writeBytes(ByteArray(70_000) { 0x41 })
        assertTrue(BoxInventory(file).boxes().isEmpty())
    }
}
