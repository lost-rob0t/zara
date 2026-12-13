package ai.zara.app.watch

import android.content.Context
import java.io.File
import java.io.FileOutputStream
import java.net.HttpURLConnection
import java.net.URL
import java.security.MessageDigest

class WearApkRepository(
    private val context: Context,
) {
    fun download(onProgress: (Long, Long) -> Unit): File {
        val (apkUrl, checksumUrl) = channelUrls()
        val expected = readText(checksumUrl).trim().split(Regex("\\s+")).firstOrNull()
            ?: error("Wear APK checksum is empty")
        require(expected.matches(Regex("[0-9a-fA-F]{64}"))) { "Wear APK checksum is invalid" }

        val target = File(context.cacheDir, "zara-wear.apk")
        val partial = File(context.cacheDir, "zara-wear.apk.part")
        partial.delete()

        val connection = open(apkUrl)
        try {
            val total = connection.contentLengthLong
            connection.inputStream.use { input ->
                FileOutputStream(partial).use { output ->
                    val buffer = ByteArray(64 * 1024)
                    var written = 0L
                    while (true) {
                        val read = input.read(buffer)
                        if (read < 0) break
                        if (read == 0) continue
                        output.write(buffer, 0, read)
                        written += read
                        onProgress(written, total)
                    }
                }
            }
        } finally {
            connection.disconnect()
        }

        val actual = sha256(partial)
        if (!actual.equals(expected, ignoreCase = true)) {
            partial.delete()
            error("Wear APK checksum mismatch")
        }
        target.delete()
        if (!partial.renameTo(target)) {
            partial.copyTo(target, overwrite = true)
            partial.delete()
        }
        return target
    }

    /**
     * Fleet-matched channel (rage/566): the debug fleet installs the rolling
     * master watch APK from the latest channel; the release fleet installs
     * the release-signed watch APK for the current stable version, resolved
     * through the hub's current manifest pointer.
     */
    private fun channelUrls(): Pair<String, String> {
        return if (ai.zara.fleet.FleetIdentity.IS_DEBUG_FLEET) {
            Pair(
                "$HUB_BASE/apk/latest/zara-wear-latest.apk",
                "$HUB_BASE/apk/latest/zara-wear-latest.apk.sha256",
            )
        } else {
            val version = readText("$HUB_BASE/apk/stable/current.manifest.txt")
                .lineSequence()
                .map(String::trim)
                .filter { it.isNotEmpty() && !it.startsWith("#") }
                .firstOrNull { it.startsWith("version_name=") }
                ?.substringAfter("version_name=")
                ?.takeIf(String::isNotBlank)
                ?: error("Stable channel manifest carries no version_name")
            Pair(
                "$HUB_BASE/apk/stable/$version/zara-wear-$version.apk",
                "$HUB_BASE/apk/stable/$version/zara-wear-$version.apk.sha256",
            )
        }
    }

    private fun readText(url: String): String {
        val connection = open(url)
        return try {
            connection.inputStream.bufferedReader().use { it.readText() }
        } finally {
            connection.disconnect()
        }
    }

    private fun open(url: String): HttpURLConnection {
        val connection = URL(url).openConnection() as HttpURLConnection
        connection.connectTimeout = 15_000
        connection.readTimeout = 30_000
        connection.instanceFollowRedirects = true
        connection.setRequestProperty("User-Agent", "Zara-Android")
        connection.connect()
        if (connection.responseCode !in 200..299) {
            val code = connection.responseCode
            connection.disconnect()
            error("Wear APK download failed with HTTP $code")
        }
        return connection
    }

    private fun sha256(file: File): String {
        val digest = MessageDigest.getInstance("SHA-256")
        file.inputStream().use { input ->
            val buffer = ByteArray(64 * 1024)
            while (true) {
                val read = input.read(buffer)
                if (read < 0) break
                if (read > 0) digest.update(buffer, 0, read)
            }
        }
        return digest.digest().joinToString("") { "%02x".format(it) }
    }

    companion object {
        const val HUB_BASE = "https://zara.starintel.actor"
    }
}
