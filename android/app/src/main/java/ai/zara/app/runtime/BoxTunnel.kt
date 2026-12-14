package ai.zara.app.runtime

import com.jcraft.jsch.JSch
import com.jcraft.jsch.Session

const val DEFAULT_TUNNEL_CONNECT_TIMEOUT_MILLIS = 10_000

private const val TUNNEL_BIND_ADDRESS = "127.0.0.1"
private const val TUNNEL_ALIVE_INTERVAL_MILLIS = 15_000
private const val TUNNEL_ALIVE_COUNT_MAX = 3

class BoxTunnelException(message: String, cause: Throwable? = null) :
    RuntimeException(message, cause)

/**
 * Session seam for [BoxTunnel]. It exists so tunnel lifecycle tests run
 * offline against a fake; the production implementation is [JschTunnelSession].
 */
interface TunnelSession {
    fun openLocalForward(
        bindAddress: String,
        bindPort: Int,
        targetAddress: String,
        targetPort: Int,
    ): Int

    fun connect(timeoutMillis: Int)
    val connected: Boolean
    fun disconnect()
}

fun interface TunnelSessionFactory {
    fun open(entry: BoxEntry): TunnelSession
}

internal class JschTunnelSession(private val session: Session) : TunnelSession {
    private var boundPort = 0

    override fun openLocalForward(
        bindAddress: String,
        bindPort: Int,
        targetAddress: String,
        targetPort: Int,
    ): Int {
        val assigned = session.setPortForwardingL(bindAddress, bindPort, targetAddress, targetPort)
        boundPort = assigned
        return assigned
    }

    override fun connect(timeoutMillis: Int) {
        session.connect(timeoutMillis)
    }

    override val connected: Boolean get() = session.isConnected

    override fun disconnect() {
        try {
            if (boundPort > 0) {
                session.delPortForwardingL(TUNNEL_BIND_ADDRESS, boundPort)
            }
        } catch (_: Exception) {
        }
        session.disconnect()
    }
}

class JschTunnelSessionFactory(
    private val sessionOpener: (JSch, BoxEntry) -> Session = { jsch, entry ->
        jsch.getSession(entry.user, entry.host, entry.sshPort)
    },
) : TunnelSessionFactory {
    override fun open(entry: BoxEntry): TunnelSession {
        val session = sessionOpener(JSch(), entry)
        session.setConfig("StrictHostKeyChecking", "no")
        session.serverAliveInterval = TUNNEL_ALIVE_INTERVAL_MILLIS
        session.serverAliveCountMax = TUNNEL_ALIVE_COUNT_MAX
        return JschTunnelSession(session)
    }
}

/**
 * Managed JSch SSH local-port-forward tunnel for one [BoxEntry], the Android
 * counterpart of the desktop `zara/remote/boxes.py` `BoxTunnel`. `start()` opens
 * `127.0.0.1:<auto> -> 127.0.0.1:<remotePort>` over `user@host:sshPort` with a
 * bounded connect timeout, and [assignedEndpoint] maps the JSch-assigned
 * forward to the `tcp://127.0.0.1:<port>` endpoint the existing ZMQ client
 * connects to. `stop()` deletes the forward and disconnects and is idempotent.
 *
 * The tunnel provides SSH reachability ONLY. The daemon conversation stays
 * end-to-end ZARA/1 over ZeroMQ with CURVE/ZAP: enrollment and server key
 * pinning apply to the tunneled endpoint exactly as to a direct one, the
 * tunnel never terminates or inspects daemon traffic, and no passwords or keys
 * are stored or logged here — authentication relies on the key material the
 * JSch runtime is configured with. SSH host keys are not verified: Android has
 * no known_hosts infrastructure, a hostile SSH endpoint cannot read or alter
 * the end-to-end CURVE traffic (only deny reachability), and the daemon-side
 * enrollment pin is the trust anchor.
 */
class BoxTunnel(
    val entry: BoxEntry,
    private val sessionFactory: TunnelSessionFactory = JschTunnelSessionFactory(),
    private val connectTimeoutMillis: Int = DEFAULT_TUNNEL_CONNECT_TIMEOUT_MILLIS,
) {
    private val lock = Any()
    private var session: TunnelSession? = null
    private var assignedPort: Int? = null

    fun start() {
        synchronized(lock) {
            check(session == null) { "tunnel for box '${entry.name}' is already running" }
            val opened = try {
                sessionFactory.open(entry)
            } catch (error: Exception) {
                throw BoxTunnelException(
                    "tunnel for box '${entry.name}' could not be opened",
                    error,
                )
            }
            val port = try {
                opened.openLocalForward(TUNNEL_BIND_ADDRESS, 0, TUNNEL_BIND_ADDRESS, entry.remotePort)
            } catch (error: Exception) {
                opened.disconnect()
                throw BoxTunnelException(
                    "tunnel forward for box '${entry.name}' failed",
                    error,
                )
            }
            try {
                opened.connect(connectTimeoutMillis)
            } catch (error: Exception) {
                opened.disconnect()
                throw BoxTunnelException(
                    "tunnel for box '${entry.name}' failed to connect within $connectTimeoutMillis ms",
                    error,
                )
            }
            session = opened
            assignedPort = port
        }
    }

    fun assignedEndpoint(): String? = synchronized(lock) {
        val opened = session
        val port = assignedPort
        if (opened != null && port != null && opened.connected) {
            String.format("tcp://127.0.0.1:%d", port)
        } else {
            null
        }
    }

    fun isUp(): Boolean = synchronized(lock) { session?.connected == true }

    fun stop() {
        synchronized(lock) {
            val opened = session
            session = null
            assignedPort = null
            opened?.disconnect()
        }
    }
}

/**
 * Process-local registry of running tunnels keyed by box name, mirroring the
 * desktop running-tunnel registry. Starting a name replaces any tunnel
 * already running for it.
 */
class BoxTunnelRegistry(
    private val sessionFactory: TunnelSessionFactory = JschTunnelSessionFactory(),
) {
    private val lock = Any()
    private val tunnels = mutableMapOf<String, BoxTunnel>()

    fun activeNames(): Set<String> = synchronized(lock) { tunnels.keys.toSet() }

    fun start(name: String, entry: BoxEntry): String = synchronized(lock) {
        val previous = tunnels.remove(name)
        previous?.stop()
        val tunnel = BoxTunnel(entry, sessionFactory)
        tunnel.start()
        tunnels[name] = tunnel
        tunnel.assignedEndpoint() ?: throw BoxTunnelException(
            "tunnel for box '$name' stopped forwarding immediately",
        )
    }

    fun stop(name: String): Boolean {
        val tunnel = synchronized(lock) { tunnels.remove(name) } ?: return false
        tunnel.stop()
        return true
    }

    fun stopAll() {
        synchronized(lock) {
            tunnels.values.forEach { it.stop() }
            tunnels.clear()
        }
    }
}
