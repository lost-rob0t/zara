package ai.zara.ui.voice

import ai.zara.ui.theme.ZaraSemanticTokens
import androidx.compose.animation.core.LinearEasing
import androidx.compose.animation.core.RepeatMode
import androidx.compose.animation.core.animateFloat
import androidx.compose.animation.core.infiniteRepeatable
import androidx.compose.animation.core.rememberInfiniteTransition
import androidx.compose.animation.core.tween
import androidx.compose.foundation.Canvas
import androidx.compose.foundation.layout.size
import androidx.compose.runtime.Composable
import androidx.compose.runtime.getValue
import androidx.compose.ui.Modifier
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.Brush
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.drawscope.Stroke
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp

/** Loop states the orb can render; mirrors the voice loop state machine. */
enum class OrbState {
    Idle,
    Listening,
    Transcribing,
    Thinking,
    Speaking,
    Error,
}

/**
 * Visual contract for one orb state: ring, core and glow colors plus the
 * pulse speed. Pure so themes stay testable without rendering.
 */
data class VoiceOrbTheme(
    val ring: Color,
    val core: Color,
    val glow: Color,
    val glowAlpha: Float,
    val pulseMillis: Int,
    val description: String,
) {
    companion object {
        fun of(
            state: OrbState,
            tokens: ZaraSemanticTokens,
            reducedGlow: Boolean,
        ): VoiceOrbTheme {
            val base = when (state) {
                OrbState.Idle -> OrbColors(tokens.borderActive, tokens.textMuted)
                OrbState.Listening -> OrbColors(tokens.accentCyan, tokens.accentCyan)
                OrbState.Transcribing -> OrbColors(tokens.secondary, tokens.secondary)
                OrbState.Thinking -> OrbColors(tokens.focus, tokens.focus)
                OrbState.Speaking -> OrbColors(tokens.accentMagenta, tokens.accentMagenta)
                OrbState.Error -> OrbColors(tokens.error, tokens.error)
            }
            return VoiceOrbTheme(
                ring = base.ring,
                core = base.core,
                glow = tokens.ambientGlow,
                glowAlpha = if (reducedGlow) 0f else 0.55f,
                pulseMillis = when (state) {
                    OrbState.Idle -> 2_600
                    OrbState.Listening -> 850
                    OrbState.Transcribing -> 1_100
                    OrbState.Thinking -> 1_400
                    OrbState.Speaking -> 600
                    OrbState.Error -> 1_900
                },
                description = when (state) {
                    OrbState.Idle -> "Voice idle"
                    OrbState.Listening -> "Listening"
                    OrbState.Transcribing -> "Transcribing"
                    OrbState.Thinking -> "Thinking"
                    OrbState.Speaking -> "Speaking"
                    OrbState.Error -> "Voice error"
                },
            )
        }

        private data class OrbColors(val ring: Color, val core: Color)
    }
}

fun clampAmplitude(value: Float): Float = value.coerceIn(0f, 1f)

/**
 * The speaking orb: layered rings whose pulse reacts to the loop state and an
 * optional live amplitude. Pure Canvas + tokens, no bitmap assets.
 */
@Composable
fun VoiceOrb(
    state: OrbState,
    tokens: ZaraSemanticTokens,
    reducedGlow: Boolean,
    modifier: Modifier = Modifier,
    size: Dp = 220.dp,
    amplitude: Float = 0f,
) {
    val theme = VoiceOrbTheme.of(state, tokens, reducedGlow)
    val pulse = rememberInfiniteTransition(label = "voice-orb")
    val breath by pulse.animateFloat(
        initialValue = 0.82f,
        targetValue = 1f,
        animationSpec = infiniteRepeatable(
            animation = tween(theme.pulseMillis, easing = LinearEasing),
            repeatMode = RepeatMode.Reverse,
        ),
        label = "voice-orb-breath",
    )
    val live = clampAmplitude(amplitude)

    Canvas(
        modifier = modifier
            .size(size)
            .semantics { contentDescription = theme.description },
    ) {
        val center = Offset(this.size.width / 2f, this.size.height / 2f)
        val radius = this.size.minDimension / 2f
        val scale = breath * (1f + live * 0.14f)

        if (theme.glowAlpha > 0f) {
            drawCircle(
                brush = Brush.radialGradient(
                    colors = listOf(theme.glow.copy(alpha = theme.glowAlpha), Color.Transparent),
                    center = center,
                    radius = radius,
                ),
                radius = radius,
                center = center,
            )
        }
        drawCircle(
            color = theme.ring.copy(alpha = 0.9f),
            radius = radius * 0.92f * scale,
            center = center,
            style = Stroke(width = this.size.minDimension * 0.018f),
        )
        drawCircle(
            brush = Brush.radialGradient(
                colors = listOf(theme.core.copy(alpha = 0.85f), theme.core.copy(alpha = 0.12f)),
                center = center,
                radius = radius * 0.72f * scale,
            ),
            radius = radius * 0.72f * scale,
            center = center,
        )
        drawCircle(
            color = Color.White.copy(alpha = 0.85f),
            radius = radius * 0.09f * (1f + live * 0.6f) * scale,
            center = center,
        )
    }
}
