package ai.zara.app.voice

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test

class DictationControllerTest {

    @Test fun `start captures a base draft and partials update the live draft`() {
        val engine = FakeDictationEngine(startOk = true)
        val controller = DictationController(engine)

        assertTrue(controller.start("Draft so far."))
        assertEquals("Draft so far.", controller.draft)

        controller.onPartial("and spoken text")
        assertEquals("Draft so far. and spoken text", controller.draft)
        assertTrue(controller.active)
    }

    @Test fun `partial text merges with blank drafts without double spacing`() {
        val engine = FakeDictationEngine(startOk = true)
        val controller = DictationController(engine)
        controller.start("")

        controller.onPartial("hello world")
        assertEquals("hello world", controller.draft)

        controller.onPartial("")
        assertEquals("hello world", controller.draft)
    }

    @Test fun `final transcript completes the session`() {
        val engine = FakeDictationEngine(startOk = true)
        val controller = DictationController(engine)
        controller.start("Note:")
        controller.onFinal("buy milk")
        assertEquals("Note: buy milk", controller.draft)
        assertFalse(controller.active)
    }

    @Test fun `stopping returns the merged draft and releases the engine`() {
        val engine = FakeDictationEngine(startOk = true)
        val controller = DictationController(engine)
        controller.start("")
        controller.onPartial("one two")
        assertEquals("one two", controller.stop())
        assertFalse(controller.active)
        assertTrue(engine.stopped)
    }

    @Test fun `engine failure keeps the controller inactive`() {
        val engine = FakeDictationEngine(startOk = false)
        val controller = DictationController(engine)
        assertFalse(controller.start("base"))
        assertFalse(controller.active)
        assertNull(controller.error)
    }

    @Test fun `errors surface and release the session`() {
        val engine = FakeDictationEngine(startOk = true)
        val controller = DictationController(engine)
        controller.start("")
        controller.onError(" recognizer busy")
        assertEquals("recognizer busy", controller.error)
        assertFalse(controller.active)
    }

    @Test fun `cancel discards only the spoken part and keeps typed text`() {
        val engine = FakeDictationEngine(startOk = true)
        val controller = DictationController(engine)
        controller.start("keep")
        controller.onPartial("drop")
        controller.cancel()
        assertFalse(controller.active)
        assertEquals("keep", controller.draft)
        assertTrue(engine.cancelled)
    }

    @Test fun `observers see activation and self-completion so ui state cannot desync`() {
        val engine = FakeDictationEngine(startOk = true)
        val states = mutableListOf<Boolean>()
        val controller = DictationController(engine, onActiveChanged = { states += it })

        controller.start("")
        controller.onFinal("buy milk")
        assertEquals(listOf(true, false), states)
    }

    @Test fun `observers see errors release the session`() {
        val engine = FakeDictationEngine(startOk = true)
        val states = mutableListOf<Boolean>()
        val controller = DictationController(engine, onActiveChanged = { states += it })

        controller.start("")
        controller.onError("recognizer busy")
        assertEquals(listOf(true, false), states)
    }

    @Test fun `observers see explicit stop and cancel release the session`() {
        val engine = FakeDictationEngine(startOk = true)
        val states = mutableListOf<Boolean>()
        val controller = DictationController(engine, onActiveChanged = { states += it })

        controller.start("")
        controller.stop()
        controller.start("")
        controller.cancel()
        assertEquals(listOf(true, false, true, false), states)
    }

    @Test fun `failed start never reports activation`() {
        val engine = FakeDictationEngine(startOk = false)
        val states = mutableListOf<Boolean>()
        val controller = DictationController(engine, onActiveChanged = { states += it })

        assertFalse(controller.start("base"))
        assertEquals(emptyList<Boolean>(), states)
    }
}

private class FakeDictationEngine(startOk: Boolean) : DictationEngine {
    private var listener: DictationListener? = null
    var stopped = false
    var cancelled = false
    private val ok = startOk

    override fun start(listener: DictationListener): Boolean {
        if (!ok) return false
        this.listener = listener
        return true
    }

    override fun stop() {
        stopped = true
    }

    override fun cancel() {
        cancelled = true
        listener = null
    }
}
