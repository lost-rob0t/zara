package ai.zara.app.runtime

import java.io.BufferedInputStream
import java.io.BufferedOutputStream
import java.io.DataInputStream
import java.io.DataOutputStream
import java.io.File
import java.io.FileInputStream
import java.io.FileOutputStream
import java.nio.file.AtomicMoveNotSupportedException
import java.nio.file.Files
import java.nio.file.StandardCopyOption

const val DEFAULT_BOX_SSH_PORT = 22
const val DEFAULT_BOX_REMOTE_PORT = 17865

private const val BOX_STORE_MAGIC = 0x5A415242
private const val BOX_STORE_VERSION = 1
private const val MAX_BOX_STORE_BYTES = 64 * 1024
private const val MAX_BOX_NAME_BYTES = 64
private const val MAX_BOX_HOST_BYTES = 255
private const val MAX_BOX_USER_BYTES = 128
private const val MAX_BOX_JUMP_BYTES = 255

/**
 * One operator-named SSH host running a ZARA/1 daemon, mirroring the desktop
 * `zara/remote/boxes.py` `Box` record. The tunnel an entry drives is SSH
 * reachability only; the daemon conversation stays end-to-end CURVE/ZAP and
 * the stored fields carry no credentials, keys, or passwords.
 */
data class BoxEntry private constructor(
    val name: String,
    val host: String,
    val user: String?,
    val sshPort: Int,
    val remotePort: Int,
    val jump: String?,
) {
    val sshDestination: String get() = if (user != null) "$user@$host" else host

    companion object {
        fun create(
            name: String,
            host: String,
            user: String? = null,
            sshPort: Int = DEFAULT_BOX_SSH_PORT,
            remotePort: Int = DEFAULT_BOX_REMOTE_PORT,
            jump: String? = null,
        ): BoxEntry {
            require(name.isNotBlank()) { "box name is required" }
            require(name.length <= MAX_BOX_NAME_BYTES) { "box name exceeds maximum length $MAX_BOX_NAME_BYTES" }
            require(isBoxName(name)) {
                "box name may only contain letters, digits, '.', '_' and '-' and must start with a letter or digit"
            }
            require(host.isNotBlank()) { "box host is required" }
            require(host.length <= MAX_BOX_HOST_BYTES) { "box host exceeds maximum length $MAX_BOX_HOST_BYTES" }
            require(host.none { it.isWhitespace() }) { "box host must not contain whitespace" }
            require(host.none { it.code == 0 }) { "box host must not contain NUL" }
            require(host.none { it == '@' }) { "box host must not embed credentials; use the user field" }
            user?.let {
                require(it.isNotBlank()) { "box user must not be blank" }
                require(it.length <= MAX_BOX_USER_BYTES) { "box user exceeds maximum length $MAX_BOX_USER_BYTES" }
                require(it.none { character -> character.isWhitespace() }) { "box user must not contain whitespace" }
                require(it.none { character -> character.code == 0 }) { "box user must not contain NUL" }
                require(it.none { character -> character == ':' }) { "box user must not embed credentials" }
            }
            require(sshPort in 1..65535) { "box sshPort must be between 1 and 65535" }
            require(remotePort in 1..65535) { "box remotePort must be between 1 and 65535" }
            jump?.let {
                require(it.isNotBlank()) { "box jump must not be blank" }
                require(it.length <= MAX_BOX_JUMP_BYTES) { "box jump exceeds maximum length $MAX_BOX_JUMP_BYTES" }
                require(it.none { character -> character.isWhitespace() }) { "box jump must not contain whitespace" }
                require(it.none { character -> character.code == 0 }) { "box jump must not contain NUL" }
            }
            return BoxEntry(name, host, user, sshPort, remotePort, jump)
        }

        private fun isBoxName(value: String): Boolean {
            fun allowed(character: Char) = character in 'A'..'Z' ||
                character in 'a'..'z' ||
                character in '0'..'9' ||
                character == '.' ||
                character == '_' ||
                character == '-'

            val first = value.first()
            val startsWithLetterOrDigit = first in 'A'..'Z' ||
                first in 'a'..'z' ||
                first in '0'..'9'
            return startsWithLetterOrDigit && value.drop(1).all { allowed(it) }
        }
    }
}

private data class BoxInventoryState(
    val boxes: List<BoxEntry>,
    val activeName: String?,
) {
    val active: BoxEntry? get() = boxes.firstOrNull { it.name == activeName }
}

/**
 * Durable inventory of named SSH boxes with one active selection, persisted in
 * the same atomic temp-file binary convention as [ClientStateStore]. A missing
 * or corrupt store loads as an empty inventory; a previously stored direct
 * [ServerProfile] stays the configured direct endpoint and no box entry is
 * fabricated from it, so existing users never lose their current connection.
 */
class BoxInventory(private val file: File) {

    fun boxes(): List<BoxEntry> = load().boxes
    fun activeBoxName(): String? = load().activeName
    fun activeBox(): BoxEntry? = load().active

    fun add(entry: BoxEntry) {
        val state = load()
        if (state.boxes.any { it.name == entry.name }) {
            throw IllegalArgumentException("a box named '${entry.name}' already exists")
        }
        save(state.copy(boxes = (state.boxes + entry).sortedBy { it.name }))
    }

    fun remove(name: String) {
        val state = load()
        if (state.boxes.none { it.name == name }) {
            throw IllegalArgumentException("no box named '$name'")
        }
        save(
            state.copy(
                boxes = state.boxes.filterNot { it.name == name },
                activeName = state.activeName?.takeIf { it != name },
            ),
        )
    }

    fun setActive(name: String) {
        val state = load()
        if (state.boxes.none { it.name == name }) {
            throw IllegalArgumentException("no box named '$name'")
        }
        save(state.copy(activeName = name))
    }

    private fun load(): BoxInventoryState {
        if (!file.exists() || file.length() !in 1..MAX_BOX_STORE_BYTES.toLong()) {
            return BoxInventoryState(emptyList(), null)
        }
        return try {
            DataInputStream(BufferedInputStream(FileInputStream(file))).use { input ->
                require(input.readInt() == BOX_STORE_MAGIC)
                require(input.readInt() == BOX_STORE_VERSION)
                val count = input.readInt()
                require(count in 0..512)
                val boxes = mutableListOf<BoxEntry>()
                repeat(count) {
                    val name = readString(input, MAX_BOX_NAME_BYTES)
                    val host = readString(input, MAX_BOX_HOST_BYTES)
                    val user = if (input.readBoolean()) readString(input, MAX_BOX_USER_BYTES) else null
                    val sshPort = input.readInt()
                    val remotePort = input.readInt()
                    val jump = if (input.readBoolean()) readString(input, MAX_BOX_JUMP_BYTES) else null
                    boxes += BoxEntry.create(name, host, user, sshPort, remotePort, jump)
                }
                val activeName = if (input.readBoolean()) readString(input, MAX_BOX_NAME_BYTES) else null
                require(input.read() == -1)
                BoxInventoryState(boxes, activeName)
            }
        } catch (_: Exception) {
            BoxInventoryState(emptyList(), null)
        }
    }

    private fun save(state: BoxInventoryState) {
        val directory = file.absoluteFile.parentFile
            ?: throw IllegalStateException("box inventory path has no parent directory")
        check(directory.exists() || directory.mkdirs()) {
            "box inventory directory could not be created"
        }
        val temp = Files.createTempFile(
            directory.toPath(),
            ".${file.name}.",
            ".tmp",
        ).toFile()
        try {
            FileOutputStream(temp).use { raw ->
                DataOutputStream(BufferedOutputStream(raw)).use { output ->
                    output.writeInt(BOX_STORE_MAGIC)
                    output.writeInt(BOX_STORE_VERSION)
                    output.writeInt(state.boxes.size)
                    state.boxes.forEach { entry ->
                        writeString(output, entry.name, MAX_BOX_NAME_BYTES)
                        writeString(output, entry.host, MAX_BOX_HOST_BYTES)
                        output.writeBoolean(entry.user != null)
                        entry.user?.let { writeString(output, it, MAX_BOX_USER_BYTES) }
                        output.writeInt(entry.sshPort)
                        output.writeInt(entry.remotePort)
                        output.writeBoolean(entry.jump != null)
                        entry.jump?.let { writeString(output, it, MAX_BOX_JUMP_BYTES) }
                    }
                    output.writeBoolean(state.activeName != null)
                    state.activeName?.let { writeString(output, it, MAX_BOX_NAME_BYTES) }
                    output.flush()
                    raw.fd.sync()
                }
            }
            replace(temp, file)
        } finally {
            if (temp.exists()) temp.delete()
        }
    }

    private fun writeString(output: DataOutputStream, value: String, maximum: Int) {
        val encoded = value.encodeToByteArray()
        require(encoded.isNotEmpty() && encoded.size <= maximum)
        output.writeInt(encoded.size)
        output.write(encoded)
    }

    private fun readString(input: DataInputStream, maximum: Int): String {
        val size = input.readInt()
        require(size in 1..maximum)
        val encoded = ByteArray(size)
        input.readFully(encoded)
        return encoded.decodeToString(throwOnInvalidSequence = true)
    }

    private fun replace(source: File, destination: File) {
        try {
            Files.move(
                source.toPath(),
                destination.toPath(),
                StandardCopyOption.ATOMIC_MOVE,
                StandardCopyOption.REPLACE_EXISTING,
            )
        } catch (_: AtomicMoveNotSupportedException) {
            Files.move(source.toPath(), destination.toPath(), StandardCopyOption.REPLACE_EXISTING)
        }
    }
}
