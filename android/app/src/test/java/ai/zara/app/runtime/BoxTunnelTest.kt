package ai.zara.app.runtime

import com.jcraft.jsch.JSch
import com.jcraft.jsch.Session
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class BoxTunnelTest {

    private class FakeTunnelSession : TunnelSession {
        val calls = mutableListOf<String>()
        var failForward: Exception? = null
        var failConnect: Exception? = null
        var connectedNow = false

        override fun openLocalForward(
            bindAddress: String,
            bindPort: Int,
            targetAddress: String,
            targetPort: Int,
        ): Int {
            calls += "forward:$bindAddress:$bindPort:$targetAddress:$targetPort"
            failForward?.let { throw it }
            return 43_111
        }

        override fun connect(timeoutMillis: Int) {
            calls += "connect:$timeoutMillis"
            failConnect?.let { throw it }
            connectedNow = true
        }

        override val connected: Boolean get() = connectedNow

        override fun disconnect() {
            calls += "disconnect"
            connectedNow = false
        }
    }

    private fun tunnelWith(session: TunnelSession): BoxTunnel = BoxTunnel(
        entry = BoxEntry.create("lab", "lab.example", user = "operator", remotePort = 17865),
        sessionFactory = TunnelSessionFactory { _ -> session },
    )

    @Test fun `start opens the loopback forward and maps the assigned endpoint`() {
        val session = FakeTunnelSession()
        val tunnel = tunnelWith(session)

        tunnel.start()

        assertEquals(
            listOf("forward:127.0.0.1:0:127.0.0.1:17865", "connect:10000"),
            session.calls,
        )
        assertTrue(tunnel.isUp())
        assertEquals("tcp://127.0.0.1:43111", tunnel.assignedEndpoint())
    }

    @Test fun `forward failure stops the session and hides the endpoint`() {
        val session = FakeTunnelSession().apply {
            failForward = IllegalStateException("forward rejected")
        }
        val tunnel = tunnelWith(session)

        try {
            tunnel.start()
            throw AssertionError("forward failure was accepted")
        } catch (expected: BoxTunnelException) {
            assertTrue(expected.message!!.contains("lab"))
        }
        assertEquals(listOf("forward:127.0.0.1:0:127.0.0.1:17865", "disconnect"), session.calls)
        assertFalse(tunnel.isUp())
        assertNull(tunnel.assignedEndpoint())
    }

    @Test fun `connect failure stops the session and hides the endpoint`() {
        val session = FakeTunnelSession().apply {
            failConnect = IllegalStateException("auth fail")
        }
        val tunnel = tunnelWith(session)

        try {
            tunnel.start()
            throw AssertionError("connect failure was accepted")
        } catch (expected: BoxTunnelException) {
            assertTrue(expected.message!!.contains("lab"))
        }
        assertEquals(listOf("forward:127.0.0.1:0:127.0.0.1:17865", "connect:10000", "disconnect"), session.calls)
        assertFalse(tunnel.isUp())
        assertNull(tunnel.assignedEndpoint())
    }

    @Test fun `starting a running tunnel is rejected`() {
        val session = FakeTunnelSession()
        val tunnel = tunnelWith(session)
        tunnel.start()

        try {
            tunnel.start()
            throw AssertionError("double start was accepted")
        } catch (expected: IllegalStateException) {
            assertTrue(expected.message!!.contains("already running"))
        }
        assertTrue(tunnel.isUp())
    }

    @Test fun `stop disconnects once and is idempotent`() {
        val session = FakeTunnelSession()
        val tunnel = tunnelWith(session)
        tunnel.start()

        tunnel.stop()
        tunnel.stop()

        assertEquals(1, session.calls.count { it == "disconnect" })
        assertFalse(tunnel.isUp())
        assertNull(tunnel.assignedEndpoint())
    }

    @Test fun `stop without start is a no-op`() {
        val session = FakeTunnelSession()
        val tunnel = tunnelWith(session)

        tunnel.stop()

        assertTrue(session.calls.isEmpty())
        assertFalse(tunnel.isUp())
    }

    @Test fun `endpoint hides when the session drops without an explicit stop`() {
        val session = FakeTunnelSession()
        val tunnel = tunnelWith(session)
        tunnel.start()

        session.connectedNow = false

        assertFalse(tunnel.isUp())
        assertNull(tunnel.assignedEndpoint())
    }

    @Test fun `jsch session factory composes alive config for the box`() {
        var opened: Session? = null
        val factory = JschTunnelSessionFactory { jsch, entry ->
            jsch.getSession(entry.user, entry.host, entry.sshPort).also { opened = it }
        }

        factory.open(
            BoxEntry.create("lab", "lab.example", user = "operator", sshPort = 2222, remotePort = 17865),
        )

        val session = opened!!
        assertEquals("operator", session.userName)
        assertEquals("lab.example", session.host)
        assertEquals(2222, session.port)
        assertEquals("no", session.getConfig("StrictHostKeyChecking"))
        assertEquals(15_000, session.serverAliveInterval)
        assertEquals(3, session.serverAliveCountMax)
    }

    @Test fun `registry starts replaces and stops tunnels by name`() {
        val first = FakeTunnelSession()
        val second = FakeTunnelSession()
        var turn = 0
        val registry = BoxTunnelRegistry(
            TunnelSessionFactory { _ -> if (turn++ == 0) first else second },
        )
        val entry = BoxEntry.create("lab", "lab.example")

        val endpoint = registry.start("lab", entry)
        assertEquals("tcp://127.0.0.1:43111", endpoint)
        assertEquals(setOf("lab"), registry.activeNames())

        registry.start("lab", entry)
        assertEquals(1, first.calls.count { it == "disconnect" })
        assertEquals(setOf("lab"), registry.activeNames())

        assertTrue(registry.stop("lab"))
        assertEquals(1, second.calls.count { it == "disconnect" })
        assertTrue(registry.activeNames().isEmpty())
        assertFalse(registry.stop("lab"))
        assertFalse(registry.stop("never"))
    }
}
