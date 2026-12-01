package ai.zara.app.voice

import android.os.Handler
import android.os.Looper
import android.speech.RecognitionListener
import android.speech.SpeechRecognizer

/** Platform seam for dictation so the controller stays pure and testable. */
interface DictationEngine {
    fun start(listener: DictationListener): Boolean
    fun stop()
    fun cancel()
}

interface DictationListener {
    fun onPartial(text: String)
    fun onFinal(text: String)
    fun onError(message: String)
}

/**
 * Mic-button dictation: speech is transcribed into the chat draft, never sent.
 * The engine is toggled; partial results type live, final results complete the
 * session.
 */
class DictationController(
    private val engine: DictationEngine,
    private val onActiveChanged: (Boolean) -> Unit = {},
) {

    var active: Boolean = false
        private set

    var draft: String = ""
        private set

    var error: String? = null
        private set

    private var baseDraft: String = ""
    private var partial: String? = null

    fun start(currentDraft: String): Boolean {
        if (active) return true
        baseDraft = currentDraft
        draft = currentDraft
        error = null
        val started = engine.start(
            object : DictationListener {
                override fun onPartial(text: String) = this@DictationController.onPartial(text)
                override fun onFinal(text: String) = this@DictationController.onFinal(text)
                override fun onError(message: String) = this@DictationController.onError(message)
            },
        )
        if (started) {
            active = true
            onActiveChanged(true)
        }
        return started
    }

    fun stop(): String {
        if (!active) return draft
        active = false
        onActiveChanged(false)
        engine.stop()
        return draft
    }

    fun cancel() {
        if (!active) return
        active = false
        draft = baseDraft
        baseDraft = ""
        partial = null
        onActiveChanged(false)
        engine.cancel()
    }

    fun onPartial(text: String) {
        if (!active) return
        val spoken = text.trim()
        if (spoken.isEmpty()) return
        partial = spoken
        draft = merge(baseDraft, spoken)
    }

    fun onFinal(text: String) {
        if (!active) return
        val spoken = text.trim()
        if (spoken.isNotEmpty()) partial = spoken
        draft = merge(baseDraft, partial.orEmpty())
        active = false
        onActiveChanged(false)
    }

    fun onError(message: String) {
        if (!active) return
        active = false
        error = message.trim()
        onActiveChanged(false)
    }

    private fun merge(base: String, spoken: String): String {
        val baseTrimmed = base.trimEnd()
        val spokenTrimmed = spoken.trim()
        return when {
            spokenTrimmed.isEmpty() -> baseTrimmed
            baseTrimmed.isEmpty() -> spokenTrimmed
            else -> "$baseTrimmed $spokenTrimmed"
        }
    }
}

/**
 * On-device recognizer wrapped behind the dictation seam. Recognition runs on
 * the main looper, matching the platform requirement.
 */
class AndroidSpeechDictationEngine(
    private val recognizerProvider: () -> SpeechRecognizer?,
) : DictationEngine {

    private val handler = Handler(Looper.getMainLooper())
    private var recognizer: SpeechRecognizer? = null

    override fun start(listener: DictationListener): Boolean {
        val speech = recognizerProvider() ?: return false
        recognizer = speech
        speech.setRecognitionListener(object : RecognitionListener {
            override fun onPartialResults(partialResults: android.os.Bundle?) {
                val text = SpeechResultText.bestHypothesis(partialResults)
                if (!text.isNullOrBlank()) listener.onPartial(text)
            }

            override fun onResults(results: android.os.Bundle?) {
                val text = SpeechResultText.bestHypothesis(results)
                if (text.isNullOrBlank()) listener.onError("no speech recognized") else listener.onFinal(text)
            }

            override fun onError(error: Int) {
                listener.onError(SpeechResultText.errorName(error))
            }

            override fun onReadyForSpeech(params: android.os.Bundle?) = Unit
            override fun onBeginningOfSpeech() = Unit
            override fun onRmsChanged(rmsdB: Float) = Unit
            override fun onBufferReceived(buffer: ByteArray?) = Unit
            override fun onEndOfSpeech() = Unit
            override fun onEvent(eventType: Int, params: android.os.Bundle?) = Unit
        })
        val intent = android.content.Intent(android.speech.RecognizerIntent.ACTION_RECOGNIZE_SPEECH).apply {
            putExtra(
                android.speech.RecognizerIntent.EXTRA_LANGUAGE_MODEL,
                android.speech.RecognizerIntent.LANGUAGE_MODEL_FREE_FORM,
            )
            putExtra(android.speech.RecognizerIntent.EXTRA_PARTIAL_RESULTS, true)
            putExtra(android.speech.RecognizerIntent.EXTRA_PREFER_OFFLINE, true)
        }
        return try {
            speech.startListening(intent)
            true
        } catch (error: Exception) {
            listener.onError(error.message ?: "dictation start failed")
            false
        }
    }

    override fun stop() {
        handler.post { recognizer?.stopListening() }
    }

    override fun cancel() {
        handler.post {
            recognizer?.cancel()
        }
    }
}

object SpeechResultText {

    fun bestHypothesis(bundle: android.os.Bundle?): String? {
        val list = bundle?.getStringArrayList(SpeechRecognizer.RESULTS_RECOGNITION) ?: return null
        return list.firstOrNull()
    }

    fun errorName(error: Int): String = when (error) {
        SpeechRecognizer.ERROR_NO_MATCH -> "no speech recognized"
        SpeechRecognizer.ERROR_SPEECH_TIMEOUT -> "no speech recognized"
        SpeechRecognizer.ERROR_INSUFFICIENT_PERMISSIONS -> "microphone permission missing"
        else -> "dictation error $error"
    }
}
