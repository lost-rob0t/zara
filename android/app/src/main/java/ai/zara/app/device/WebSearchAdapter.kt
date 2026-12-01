package ai.zara.app.device

import java.net.URLEncoder

interface WebSearchLauncher {
    fun isAvailable(alias: String): Boolean
    fun open(alias: String, url: String)
}

class WebSearchAdapter(
    private val launcher: WebSearchLauncher,
) {
    val requiresSpecialAccess: Boolean = false

    fun isAvailable(): Boolean = try {
        AndroidAppAliases.webSearchable.any(launcher::isAvailable)
    } catch (_: Throwable) {
        false
    }

    fun execute(arguments: DeviceActionArguments.WebSearch): DeviceActionResult {
        val alias = arguments.app.trim().lowercase()
        val query = arguments.query.trim()
        if (alias !in AndroidAppAliases.webSearchable || query.isEmpty() || query.encodeToByteArray().size > 512) {
            return DeviceActionResult.Error(DeviceActionErrorCode.InvalidArguments)
        }
        val available = try {
            launcher.isAvailable(alias)
        } catch (_: SecurityException) {
            return DeviceActionResult.Error(DeviceActionErrorCode.PermissionDenied)
        } catch (_: Throwable) {
            return DeviceActionResult.Error(DeviceActionErrorCode.Failed)
        }
        if (!available) return DeviceActionResult.Error(DeviceActionErrorCode.Unavailable)

        return try {
            launcher.open(alias, searchUrl(query))
            DeviceActionResult.Completed
        } catch (_: SecurityException) {
            DeviceActionResult.Error(DeviceActionErrorCode.PermissionDenied)
        } catch (_: Throwable) {
            DeviceActionResult.Error(DeviceActionErrorCode.Failed)
        }
    }

    companion object {
        fun searchUrl(query: String): String =
            OpenUriPolicy.normalize(
                "https://www.google.com/search?q=" +
                    URLEncoder.encode(query, "UTF-8").replace("+", "%20"),
            )
    }
}
