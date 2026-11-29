package ai.zara.app.assistant

import ai.zara.ui.voice.OrbState
import android.animation.ValueAnimator
import android.content.Context
import android.graphics.Canvas
import android.graphics.Color
import android.graphics.Paint
import android.util.AttributeSet
import android.view.animation.LinearInterpolator

/**
 * Classic-View speaking orb for the assistant-role overlay window. Mirrors the
 * in-app orb states without pulling Compose into the overlay surface.
 */
class VoiceOrbView(
    context: Context,
    attrs: AttributeSet? = null,
) : android.view.View(context, attrs) {

    var state: OrbState = OrbState.Idle
        private set

    var reducedGlow: Boolean = false

    private val glowPaint = Paint(Paint.ANTI_ALIAS_FLAG)
    private val ringPaint = Paint(Paint.ANTI_ALIAS_FLAG).apply { style = Paint.Style.STROKE }
    private val corePaint = Paint(Paint.ANTI_ALIAS_FLAG)
    private val centerPaint = Paint(Paint.ANTI_ALIAS_FLAG)
    private var breath = 0.82f
    private var animator: ValueAnimator? = null

    init {
        contentDescription = VoiceOrbPalette.description(state)
        startPulsing()
    }

    fun setState(next: OrbState) {
        if (next == state) return
        state = next
        contentDescription = VoiceOrbPalette.description(state)
        startPulsing()
        invalidate()
    }

    private fun startPulsing() {
        animator?.cancel()
        val from = breath
        val to = if (breath >= 1f) 0.82f else 1f
        animator = ValueAnimator.ofFloat(from, to).apply {
            duration = (VoiceOrbPalette.pulseMillis(state) * (kotlin.math.abs(to - from))).toLong().coerceAtLeast(80)
            interpolator = LinearInterpolator()
            repeatCount = ValueAnimator.INFINITE
            repeatMode = ValueAnimator.REVERSE
            addUpdateListener {
                breath = it.animatedValue as Float
                invalidate()
            }
            start()
        }
    }

    override fun onDraw(canvas: Canvas) {
        super.onDraw(canvas)
        val theme = VoiceOrbPalette.of(state, reducedGlow)
        val centerX = width / 2f
        val centerY = height / 2f
        val radius = minOf(width, height) / 2f
        val scale = breath

        if (theme.glowAlpha > 0f) {
            glowPaint.color = theme.glow
            glowPaint.alpha = (theme.glowAlpha * 255).toInt()
            canvas.drawCircle(centerX, centerY, radius, glowPaint)
        }
        ringPaint.color = theme.ring
        ringPaint.strokeWidth = radius * 0.036f
        canvas.drawCircle(centerX, centerY, radius * 0.92f * scale, ringPaint)
        corePaint.shader = null
        corePaint.color = theme.core
        corePaint.alpha = 210
        canvas.drawCircle(centerX, centerY, radius * 0.72f * scale, corePaint)
        centerPaint.color = Color.WHITE
        centerPaint.alpha = 215
        canvas.drawCircle(centerX, centerY, radius * 0.09f * scale, centerPaint)
    }

    override fun onDetachedFromWindow() {
        animator?.cancel()
        super.onDetachedFromWindow()
    }
}

/** Palette for [VoiceOrbView]; defaults mirror the Outrun token theme. */
data class VoiceOrbPalette(
    val ring: Int,
    val core: Int,
    val glow: Int,
    val glowAlpha: Float,
) {
    companion object {
        private const val BORDER_ACTIVE = 0xFF775CFF.toInt()
        private const val ACCENT_CYAN = 0xFF00D7FF.toInt()
        private const val SECONDARY = 0xFF16D9FF.toInt()
        private const val FOCUS = 0xFFB56DFF.toInt()
        private const val ACCENT_MAGENTA = 0xFFF000FF.toInt()
        private const val ERROR = 0xFFFF6B8B.toInt()
        private const val TEXT_MUTED = 0xFF8D9DBA.toInt()
        private const val AMBIENT_GLOW = 0xFF3A0D5E.toInt()

        fun of(state: OrbState, reducedGlow: Boolean): VoiceOrbPalette {
            val (ring, core) = when (state) {
                OrbState.Idle -> BORDER_ACTIVE to TEXT_MUTED
                OrbState.Listening -> ACCENT_CYAN to ACCENT_CYAN
                OrbState.Transcribing -> SECONDARY to SECONDARY
                OrbState.Thinking -> FOCUS to FOCUS
                OrbState.Speaking -> ACCENT_MAGENTA to ACCENT_MAGENTA
                OrbState.Error -> ERROR to ERROR
            }
            return VoiceOrbPalette(
                ring = ring,
                core = core,
                glow = AMBIENT_GLOW,
                glowAlpha = if (reducedGlow) 0f else 0.55f,
            )
        }

        fun pulseMillis(state: OrbState): Int = when (state) {
            OrbState.Idle -> 2_600
            OrbState.Listening -> 850
            OrbState.Transcribing -> 1_100
            OrbState.Thinking -> 1_400
            OrbState.Speaking -> 600
            OrbState.Error -> 1_900
        }

        fun description(state: OrbState): String = when (state) {
            OrbState.Idle -> "Voice idle"
            OrbState.Listening -> "Listening"
            OrbState.Transcribing -> "Transcribing"
            OrbState.Thinking -> "Thinking"
            OrbState.Speaking -> "Speaking"
            OrbState.Error -> "Voice error"
        }
    }
}
