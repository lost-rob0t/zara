package ai.zara.app.ui

import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

/** Parser unit tests for the Org chat renderer, mirroring t/test_desktop_org_render.py. */
class OrgMarkupTest {

    @Test
    fun `table parses with header row and separator rows skipped`() {
        val nodes = parseOrgDocument("| Name | Count |\n|------+-------|\n| alpha | 2 |")
        assertEquals(listOf<OrgNode>(OrgNode.Table(header = listOf("Name", "Count"), rows = listOf(listOf("alpha", "2")))), nodes)
    }

    @Test
    fun `leading separator row does not become an empty header`() {
        val nodes = parseOrgDocument("|---+---|\n| a | b |\n| 1 | 2 |")
        val table = nodes.single() as OrgNode.Table
        assertEquals(listOf("a", "b"), table.header)
        assertEquals(listOf(listOf("1", "2")), table.rows)
    }

    @Test
    fun `src block captures language and body`() {
        val nodes = parseOrgDocument("#+BEGIN_SRC python\ndef f():\n    return 1\n#+END_SRC")
        assertEquals(listOf<OrgNode>(OrgNode.Code(language = "python", code = "def f():\n    return 1")), nodes)
    }

    @Test
    fun `unterminated src block still yields code`() {
        val nodes = parseOrgDocument("#+BEGIN_SRC kotlin\nval x = 1")
        val code = nodes.single() as OrgNode.Code
        assertEquals("kotlin", code.language)
        assertEquals("val x = 1", code.code)
    }

    @Test
    fun `drawer block is hidden entirely`() {
        val nodes = parseOrgDocument(":PROPERTIES:\n:header-args: :tangle yes\n:END:\n* Result\nvisible")
        assertEquals(listOf<OrgNode>(OrgNode.Heading(level = 1, text = "Result"), OrgNode.Paragraph("visible")), nodes)
    }

    @Test
    fun `unterminated drawer ends at blank line`() {
        val nodes = parseOrgDocument(":PROPERTIES:\n:custom: value\n\nafter")
        assertTrue(nodes.none { it is OrgNode.Preformatted })
        assertEquals(OrgNode.Paragraph("after"), nodes.last())
    }

    @Test
    fun `headings and lists parse by level and marker`() {
        val nodes = parseOrgDocument("* Top\n** Sub\n- bullet one\n- bullet two\n1. first\n2. second")
        assertEquals(
            listOf<OrgNode>(
                OrgNode.Heading(level = 1, text = "Top"),
                OrgNode.Heading(level = 2, text = "Sub"),
                OrgNode.ListBlock(ordered = false, items = listOf("bullet one", "bullet two")),
                OrgNode.ListBlock(ordered = true, items = listOf("first", "second")),
            ),
            nodes,
        )
    }

    @Test
    fun `results block renders preformatted without the verbatim colon`() {
        val nodes = parseOrgDocument("#+RESULTS:\n: line one\n: line two\n\nafter")
        assertEquals(
            listOf<OrgNode>(
                OrgNode.Preformatted("line one\nline two"),
                OrgNode.Paragraph("after"),
            ),
            nodes,
        )
    }

    @Test
    fun `example block renders preformatted with markers excluded`() {
        val nodes = parseOrgDocument("#+BEGIN_EXAMPLE\necho \"<hello>\"\n#+END_EXAMPLE")
        assertEquals(listOf<OrgNode>(OrgNode.Preformatted("echo \"<hello>\"")), nodes)
    }

    @Test
    fun `unknown inline markers pass through as plain text`() {
        val spans = parseOrgInline("a_b_c and x+y+z stay plain")
        assertEquals(listOf(OrgInlineSpan("a_b_c and x+y+z stay plain")), spans)
    }

    @Test
    fun `inline bold italic and code markers parse`() {
        val spans = parseOrgInline("*bold* /em/ ~code~")
        assertEquals(
            listOf(
                OrgInlineSpan("bold", bold = true),
                OrgInlineSpan(" "),
                OrgInlineSpan("em", italic = true),
                OrgInlineSpan(" "),
                OrgInlineSpan("code", code = true),
            ),
            spans,
        )
    }

    @Test
    fun `plain text parses as a single span`() {
        assertEquals(listOf(OrgInlineSpan("no markers")), parseOrgInline("no markers"))
    }

    @Test
    fun `tokenizer colors keywords for known languages`() {
        val tokens = tokenizeOrgCode("def f():\n    return 1", "python")
        assertTrue(tokens.any { it.kind == OrgCodeTokenKind.KEYWORD && it.text == "def" })
        assertTrue(tokens.any { it.kind == OrgCodeTokenKind.KEYWORD && it.text == "return" })
        assertTrue(tokens.any { it.kind == OrgCodeTokenKind.NUMBER && it.text == "1" })
    }

    @Test
    fun `tokenizer stays plain for unknown languages`() {
        val tokens = tokenizeOrgCode("def return", "notalanguage")
        assertEquals(listOf(OrgCodeToken("def return", OrgCodeTokenKind.PLAIN)), tokens)
    }

    @Test
    fun `tokenizer classifies comments and strings`() {
        val tokens = tokenizeOrgCode("# note\nprint(\"hi\")", "python")
        assertTrue(tokens.any { it.kind == OrgCodeTokenKind.COMMENT && it.text == "# note" })
        assertTrue(tokens.any { it.kind == OrgCodeTokenKind.STRING && it.text == "\"hi\"" })
    }
}
