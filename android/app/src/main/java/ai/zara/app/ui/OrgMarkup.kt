package ai.zara.app.ui

import ai.zara.ui.icon.CopyIcon
import androidx.compose.foundation.BorderStroke
import androidx.compose.foundation.horizontalScroll
import androidx.compose.foundation.layout.Arrangement
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.Row
import androidx.compose.foundation.layout.Spacer
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.size
import androidx.compose.foundation.rememberScrollState
import androidx.compose.material3.HorizontalDivider
import androidx.compose.material3.Icon
import androidx.compose.material3.IconButton
import androidx.compose.material3.MaterialTheme
import androidx.compose.material3.Surface
import androidx.compose.material3.Text
import androidx.compose.runtime.Composable
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.text.AnnotatedString
import androidx.compose.ui.text.SpanStyle
import androidx.compose.ui.text.buildAnnotatedString
import androidx.compose.ui.text.font.FontFamily
import androidx.compose.ui.text.font.FontStyle
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.withStyle
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import ai.zara.ui.theme.ZaraSemanticTokens

/**
 * Deterministic Org block parser and renderer mirroring the desktop
 * `zara/desktop/org_markup.py` semantics: headings by asterisk count,
 * bullet/ordered lists, tables with a header row and separator-row skip,
 * src blocks with language capture, example/results blocks as preformatted
 * text, and drawer hiding.
 */
sealed interface OrgNode {
    data class Heading(val level: Int, val text: String) : OrgNode
    data class ListBlock(val ordered: Boolean, val items: List<String>) : OrgNode
    data class Table(val header: List<String>, val rows: List<List<String>>) : OrgNode
    data class Code(val language: String, val code: String) : OrgNode
    data class Preformatted(val text: String) : OrgNode
    data class Paragraph(val text: String) : OrgNode
}

private val ORG_HEADING = Regex("^(\\*{1,6})\\s+(.*)$")
private val ORG_BULLET = Regex("^[-+]\\s+(.*)$")
private val ORG_ORDERED = Regex("^(\\d+)\\.\\s+(.*)$")
private val ORG_TABLE_ROW = Regex("^\\s*\\|(.*)\\|\\s*$")
private val ORG_SEPARATOR_CELL = Regex("^[-+ :]*$")
private val ORG_DRAWER_OPEN = Regex("^:\\w+:$")
private val ORG_DRAWER_CLOSE = Regex("^:END:$", RegexOption.IGNORE_CASE)
private val ORG_BLOCK_DIRECTIVE = Regex("^\\s*#\\+", RegexOption.IGNORE_CASE)
private val ORG_SRC_OPEN = Regex("^\\s*#\\+BEGIN_SRC\\s+(\\S*)", RegexOption.IGNORE_CASE)
private val ORG_SRC_CLOSE = Regex("^\\s*#\\+END_SRC\\s*$", RegexOption.IGNORE_CASE)
private val ORG_EXAMPLE_OPEN = Regex("^\\s*#\\+BEGIN_EXAMPLE\\s*$", RegexOption.IGNORE_CASE)
private val ORG_EXAMPLE_CLOSE = Regex("^\\s*#\\+END_EXAMPLE\\s*$", RegexOption.IGNORE_CASE)
private val ORG_RESULTS = Regex("^\\s*#\\+RESULTS:?\\s*(.*)$", RegexOption.IGNORE_CASE)

/** Parse Org text into renderable blocks. Never throws; falls back to paragraphs. */
fun parseOrgDocument(text: String): List<OrgNode> {
    val nodes = mutableListOf<OrgNode>()
    var drawerOpen = false
    var codeLanguage: String? = null
    val codeLines = mutableListOf<String>()
    var preMode: String? = null
    val preLines = mutableListOf<String>()
    var listOrdered: Boolean? = null
    val listItems = mutableListOf<String>()
    val paragraph = mutableListOf<String>()
    var tableHeader: List<String>? = null
    val tableRows = mutableListOf<List<String>>()

    fun flushList() {
        if (listItems.isNotEmpty()) {
            nodes.add(OrgNode.ListBlock(ordered = listOrdered == true, items = listItems.toList()))
            listItems.clear()
        }
        listOrdered = null
    }

    fun flushParagraph() {
        if (paragraph.isNotEmpty()) {
            nodes.add(OrgNode.Paragraph(paragraph.joinToString("\n")))
            paragraph.clear()
        }
    }

    fun flushTable() {
        if (tableHeader != null || tableRows.isNotEmpty()) {
            nodes.add(OrgNode.Table(header = tableHeader ?: emptyList(), rows = tableRows.toList()))
            tableHeader = null
            tableRows.clear()
        }
    }

    fun flushPre() {
        flushList()
        flushTable()
        flushParagraph()
        if (preLines.isNotEmpty()) {
            nodes.add(OrgNode.Preformatted(preLines.joinToString("\n")))
        }
        preLines.clear()
        preMode = null
    }

    for (raw in text.lines()) {
        val line = raw.trim()
        val isBlank = line.isEmpty()

        if (codeLanguage != null) {
            if (ORG_SRC_CLOSE.matches(raw)) {
                flushPre()
                nodes.add(OrgNode.Code(language = codeLanguage ?: "code", code = codeLines.joinToString("\n")))
                codeLines.clear()
                codeLanguage = null
            } else {
                codeLines.add(raw)
            }
            continue
        }

        if (drawerOpen) {
            if (ORG_DRAWER_CLOSE.matches(line) || isBlank) {
                drawerOpen = false
            }
            continue
        }

        if (preMode == "example") {
            if (ORG_EXAMPLE_CLOSE.matches(raw)) {
                flushPre()
            } else {
                preLines.add(raw.trimEnd())
            }
            continue
        }

        if (preMode == "results") {
            if (isBlank) {
                flushPre()
                continue
            }
            val endsBlock = ORG_HEADING.matchEntire(line) != null ||
                ORG_BLOCK_DIRECTIVE.containsMatchIn(raw) ||
                ORG_DRAWER_OPEN.matches(line)
            if (endsBlock) {
                flushPre()
            } else {
                preLines.add(if (line.startsWith(": ")) line.removePrefix(": ") else line)
                continue
            }
        }

        if (isBlank) {
            flushList()
            flushTable()
            flushParagraph()
            continue
        }

        if (ORG_DRAWER_CLOSE.matches(line)) {
            continue
        }

        if (ORG_DRAWER_OPEN.matches(line)) {
            flushList()
            flushTable()
            flushParagraph()
            drawerOpen = true
            continue
        }

        if (ORG_EXAMPLE_OPEN.matches(raw)) {
            flushPre()
            preMode = "example"
            continue
        }

        if (ORG_EXAMPLE_CLOSE.matches(raw)) {
            continue
        }

        val results = ORG_RESULTS.matchEntire(raw)
        if (results != null) {
            flushPre()
            preMode = "results"
            val seed = results.groupValues[1].trim()
            if (seed.isNotEmpty()) {
                preLines.add(seed)
            }
            continue
        }

        val srcOpen = ORG_SRC_OPEN.find(raw)
        if (srcOpen != null) {
            flushPre()
            codeLanguage = srcOpen.groupValues[1].ifBlank { "code" }
            continue
        }

        val tableRow = ORG_TABLE_ROW.matchEntire(line)
        if (tableRow != null) {
            val cells = tableRow.groupValues[1].split("|").map { it.trim() }
            if (cells.all { ORG_SEPARATOR_CELL.matches(it) }) {
                continue
            }
            flushList()
            flushParagraph()
            if (tableHeader == null) {
                tableHeader = cells
            } else {
                tableRows.add(cells)
            }
            continue
        }

        val heading = ORG_HEADING.matchEntire(line)
        if (heading != null) {
            flushList()
            flushTable()
            flushParagraph()
            nodes.add(OrgNode.Heading(level = heading.groupValues[1].length, text = heading.groupValues[2].trim()))
            continue
        }

        val bullet = ORG_BULLET.matchEntire(line)
        if (bullet != null) {
            flushTable()
            flushParagraph()
            if (listOrdered != false) {
                flushList()
                listOrdered = false
            }
            listItems.add(bullet.groupValues[1])
            continue
        }

        val ordered = ORG_ORDERED.matchEntire(line)
        if (ordered != null) {
            flushTable()
            flushParagraph()
            if (listOrdered != true) {
                flushList()
                listOrdered = true
            }
            listItems.add(ordered.groupValues[2])
            continue
        }

        flushList()
        flushTable()
        paragraph.add(line.trim())
    }

    if (codeLanguage != null) {
        flushPre()
        nodes.add(OrgNode.Code(language = codeLanguage ?: "code", code = codeLines.joinToString("\n")))
    }
    flushPre()
    return nodes
}

data class OrgInlineSpan(
    val text: String,
    val bold: Boolean = false,
    val italic: Boolean = false,
    val code: Boolean = false,
)

private val ORG_INLINE = Regex(
    "(?<![\\w*])\\*([^*\\n]+)\\*(?![\\w*])" +
        "|(?<![\\w/])/([^/\\n]+)/(?![\\w/])" +
        "|(?<![\\w~])~([^~\\n]+)~(?![\\w~])" +
        "|(?<![\\w=])=([^=\\n]+)=(?![\\w=])"
)

/** Split text into inline spans; unknown markers pass through as plain text. */
fun parseOrgInline(text: String): List<OrgInlineSpan> {
    val spans = mutableListOf<OrgInlineSpan>()
    var cursor = 0
    for (match in ORG_INLINE.findAll(text)) {
        if (match.range.first > cursor) {
            spans.add(OrgInlineSpan(text.substring(cursor, match.range.first)))
        }
        val bold = match.groupValues[1]
        val italic = match.groupValues[2]
        val codeTilde = match.groupValues[3]
        val codeEquals = match.groupValues[4]
        when {
            bold.isNotEmpty() -> spans.add(OrgInlineSpan(bold, bold = true))
            italic.isNotEmpty() -> spans.add(OrgInlineSpan(italic, italic = true))
            codeTilde.isNotEmpty() -> spans.add(OrgInlineSpan(codeTilde, code = true))
            codeEquals.isNotEmpty() -> spans.add(OrgInlineSpan(codeEquals, code = true))
        }
        cursor = match.range.last + 1
    }
    if (cursor < text.length) {
        spans.add(OrgInlineSpan(text.substring(cursor)))
    }
    if (spans.isEmpty()) {
        spans.add(OrgInlineSpan(text))
    }
    return spans
}

enum class OrgCodeTokenKind { KEYWORD, STRING, COMMENT, NUMBER, PLAIN }

data class OrgCodeToken(val text: String, val kind: OrgCodeTokenKind)

private val ORG_CODE_TOKEN = Regex(
    "\"[^\"]*\"|'[^']*'|#[^\n]*|//[^\n]*|[A-Za-z_][A-Za-z0-9_]*|[0-9]+(?:\\.[0-9]+)?"
)

private val ORG_CODE_KEYWORDS = mapOf(
    "python" to setOf(
        "def", "class", "return", "if", "elif", "else", "for", "while", "import", "from",
        "as", "with", "try", "except", "finally", "raise", "lambda", "pass", "yield",
        "not", "and", "or", "in", "is", "None", "True", "False", "async", "await",
    ),
    "kotlin" to setOf(
        "fun", "val", "var", "class", "object", "interface", "if", "else", "when", "for",
        "while", "return", "import", "package", "try", "catch", "finally", "throw",
        "private", "public", "internal", "protected", "data", "sealed", "enum",
        "suspend", "override", "companion", "init", "this", "super", "null", "true", "false",
    ),
    "bash" to setOf(
        "if", "then", "elif", "else", "fi", "for", "while", "until", "do", "done",
        "case", "esac", "function", "return", "local", "export", "exit", "echo",
        "cd", "set", "source", "sudo",
    ),
    "json" to setOf("true", "false", "null"),
    "org" to setOf("TODO", "DONE", "NEXT", "WAITING", "CANCELLED"),
)

/** Deterministic keyword-based token classification; unknown languages stay plain. */
fun tokenizeOrgCode(code: String, language: String): List<OrgCodeToken> {
    val keywords = ORG_CODE_KEYWORDS[language.trim().lowercase()]
    if (keywords == null) {
        return if (code.isEmpty()) emptyList() else listOf(OrgCodeToken(code, OrgCodeTokenKind.PLAIN))
    }
    val tokens = mutableListOf<OrgCodeToken>()
    var cursor = 0
    for (match in ORG_CODE_TOKEN.findAll(code)) {
        if (match.range.first > cursor) {
            tokens.add(OrgCodeToken(code.substring(cursor, match.range.first), OrgCodeTokenKind.PLAIN))
        }
        val token = match.value
        val kind = when {
            token.startsWith("\"") || token.startsWith("'") -> OrgCodeTokenKind.STRING
            token.startsWith("#") || token.startsWith("//") -> OrgCodeTokenKind.COMMENT
            token[0].isDigit() -> OrgCodeTokenKind.NUMBER
            token in keywords -> OrgCodeTokenKind.KEYWORD
            else -> OrgCodeTokenKind.PLAIN
        }
        tokens.add(OrgCodeToken(token, kind))
        cursor = match.range.last + 1
    }
    if (cursor < code.length) {
        tokens.add(OrgCodeToken(code.substring(cursor), OrgCodeTokenKind.PLAIN))
    }
    return tokens
}

@Composable
fun OrgDocument(
    nodes: List<OrgNode>,
    onCopyCodeSnippet: (String) -> Boolean,
    modifier: Modifier = Modifier,
) {
    Column(modifier = modifier, verticalArrangement = Arrangement.spacedBy(8.dp)) {
        for (node in nodes) {
            when (node) {
                is OrgNode.Heading -> OrgHeading(node)
                is OrgNode.Paragraph -> OrgParagraph(node)
                is OrgNode.ListBlock -> OrgList(node)
                is OrgNode.Table -> OrgTable(node)
                is OrgNode.Code -> OrgCodeBlock(node, onCopyCodeSnippet)
                is OrgNode.Preformatted -> OrgPreformatted(node)
            }
        }
    }
}

@Composable
private fun OrgInlineText(text: String, modifier: Modifier = Modifier) {
    val tokens = LocalZaraTokens.current
    val spans = parseOrgInline(text)
    val annotated = buildAnnotatedString {
        for (span in spans) {
            when {
                span.bold -> withStyle(SpanStyle(fontWeight = FontWeight.Bold)) { append(span.text) }
                span.italic -> withStyle(SpanStyle(fontStyle = FontStyle.Italic)) {
                    append(span.text)
                }
                span.code -> withStyle(
                    SpanStyle(fontFamily = FontFamily.Monospace, color = tokens.accentCyan)
                ) { append(span.text) }
                else -> append(span.text)
            }
        }
    }
    Text(annotated, modifier = modifier, color = tokens.text, fontSize = 13.sp)
}

@Composable
private fun OrgHeading(node: OrgNode.Heading) {
    val tokens = LocalZaraTokens.current
    val size = when (node.level) {
        1 -> 18.sp
        2 -> 16.sp
        3 -> 14.sp
        else -> 13.sp
    }
    Text(
        node.text,
        color = tokens.text,
        fontSize = size,
        fontWeight = FontWeight.Bold,
    )
}

@Composable
private fun OrgParagraph(node: OrgNode.Paragraph) {
    OrgInlineText(node.text)
}

@Composable
private fun OrgList(node: OrgNode.ListBlock) {
    val tokens = LocalZaraTokens.current
    Column(verticalArrangement = Arrangement.spacedBy(4.dp)) {
        node.items.forEachIndexed { index, item ->
            Row {
                Text(
                    if (node.ordered) "${index + 1}." else "•",
                    color = tokens.textMuted,
                    fontFamily = FontFamily.Monospace,
                    fontSize = 13.sp,
                    modifier = Modifier.padding(end = 8.dp),
                )
                OrgInlineText(item)
            }
        }
    }
}

@Composable
private fun OrgTable(node: OrgNode.Table) {
    val tokens = LocalZaraTokens.current
    Surface(
        color = tokens.surfaceElevated,
        border = BorderStroke(1.dp, tokens.border),
        shape = MaterialTheme.shapes.small,
    ) {
        Column(Modifier.padding(8.dp)) {
            if (node.header.isNotEmpty()) {
                Row {
                    node.header.forEach { cell ->
                        Text(
                            cell,
                            Modifier.weight(1f),
                            color = tokens.text,
                            fontWeight = FontWeight.Bold,
                            fontSize = 11.sp,
                        )
                    }
                }
                HorizontalDivider(
                    Modifier.padding(vertical = 4.dp),
                    color = tokens.border,
                )
            }
            node.rows.forEach { row ->
                Row(Modifier.padding(vertical = 1.dp)) {
                    row.forEach { cell ->
                        Text(cell, Modifier.weight(1f), color = tokens.text, fontSize = 11.sp)
                    }
                }
            }
        }
    }
}

@Composable
private fun OrgCodeBlock(node: OrgNode.Code, onCopyCodeSnippet: (String) -> Boolean) {
    val tokens = LocalZaraTokens.current
    Surface(
        color = tokens.surfaceElevated,
        border = BorderStroke(1.dp, tokens.border),
        shape = MaterialTheme.shapes.small,
    ) {
        Column(Modifier.padding(10.dp)) {
            Row(verticalAlignment = Alignment.CenterVertically) {
                Text(
                    node.language.ifBlank { "code" },
                    color = tokens.textMuted,
                    fontFamily = FontFamily.Monospace,
                    fontSize = 10.sp,
                )
                Spacer(Modifier.weight(1f))
                IconButton(onClick = { onCopyCodeSnippet(node.code) }, modifier = Modifier.size(28.dp)) {
                    Icon(
                        CopyIcon,
                        contentDescription = "Copy code",
                        tint = tokens.textMuted,
                        modifier = Modifier.size(15.dp),
                    )
                }
            }
            OrgCodeText(node.code, node.language, tokens)
        }
    }
}

@Composable
private fun OrgCodeText(code: String, language: String, tokens: ZaraSemanticTokens) {
    val annotated = buildAnnotatedString {
        for (token in tokenizeOrgCode(code, language)) {
            when (token.kind) {
                OrgCodeTokenKind.KEYWORD ->
                    withStyle(SpanStyle(color = tokens.accentMagenta, fontWeight = FontWeight.Bold)) {
                        append(token.text)
                    }
                OrgCodeTokenKind.STRING ->
                    withStyle(SpanStyle(color = tokens.accentCyan)) { append(token.text) }
                OrgCodeTokenKind.NUMBER ->
                    withStyle(SpanStyle(color = tokens.warning)) { append(token.text) }
                OrgCodeTokenKind.COMMENT ->
                    withStyle(SpanStyle(color = tokens.textMuted)) { append(token.text) }
                OrgCodeTokenKind.PLAIN -> append(token.text)
            }
        }
    }
    Text(
        annotated,
        color = tokens.text,
        fontFamily = FontFamily.Monospace,
        fontSize = 11.sp,
        modifier = Modifier.horizontalScroll(rememberScrollState()),
    )
}

@Composable
private fun OrgPreformatted(node: OrgNode.Preformatted) {
    val tokens = LocalZaraTokens.current
    Surface(
        color = tokens.surfaceElevated,
        border = BorderStroke(1.dp, tokens.border),
        shape = MaterialTheme.shapes.small,
    ) {
        Text(
            node.text,
            color = tokens.text,
            fontFamily = FontFamily.Monospace,
            fontSize = 11.sp,
            modifier = Modifier
                .padding(10.dp)
                .horizontalScroll(rememberScrollState()),
        )
    }
}
