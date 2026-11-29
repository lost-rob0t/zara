package ai.zara.app.device

import android.content.ActivityNotFoundException
import android.content.Context
import android.content.Intent
import android.net.Uri

class AndroidWebSearchLauncher(
    context: Context,
) : WebSearchLauncher {
    private val appContext = context.applicationContext
    private val packageManager = appContext.packageManager

    override fun isAvailable(alias: String): Boolean =
        AndroidAppAliases.packageCandidates(alias).any { packageName ->
            packageManager.getLaunchIntentForPackage(packageName) != null
        }

    override fun open(alias: String, url: String) {
        val packageName = AndroidAppAliases.packageCandidates(alias)
            .firstOrNull { packageManager.getLaunchIntentForPackage(it) != null }
            ?: throw ActivityNotFoundException("reviewed browser alias is unavailable")

        val intent = Intent(Intent.ACTION_VIEW, Uri.parse(url)).apply {
            setPackage(packageName)
            addCategory(Intent.CATEGORY_BROWSABLE)
            addFlags(Intent.FLAG_ACTIVITY_NEW_TASK)
        }
        if (intent.resolveActivity(packageManager) == null) {
            throw ActivityNotFoundException("reviewed browser does not expose a view surface")
        }
        appContext.startActivity(intent)
    }
}
