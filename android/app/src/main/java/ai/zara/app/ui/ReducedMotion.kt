package ai.zara.app.ui

import android.content.Context
import android.provider.Settings

/** Reduced-motion signal: users who remove system animations get the reduced-glow theme fallback. */
object ReducedMotion {

    fun isReduced(context: Context): Boolean {
        val resolver = context.contentResolver
        val animator = Settings.Global.getFloat(
            resolver,
            Settings.Global.ANIMATOR_DURATION_SCALE,
            1f,
        )
        val transition = Settings.Global.getFloat(
            resolver,
            Settings.Global.TRANSITION_ANIMATION_SCALE,
            1f,
        )
        return animator == 0f || transition == 0f
    }
}
