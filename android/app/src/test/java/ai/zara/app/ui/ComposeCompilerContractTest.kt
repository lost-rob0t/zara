package ai.zara.app.ui

import java.io.File
import org.junit.Test

/**
 * Cross-module Compose artifact compatibility: a library whose Kotlin sources
 * contain @Composable functions consumed by another module must run the same
 * Compose compiler the consumer runs. Modules compiled only through the AGP
 * built-in Kotlin path get a different Compose compiler build, so generated
 * Composable signatures carry a different stability hash and the consuming
 * module crashes at composition time with NoSuchMethodError.
 */
class ComposeCompilerContractTest {

    private val androidRoot = File("..")

    private fun libraryModules(): List<File> =
        androidRoot.listFiles().orEmpty()
            .filter { it.isDirectory && File(it, "build.gradle.kts").isFile && it.name != "app" }
            .sortedBy { it.name }

    private fun kotlinSources(module: File): List<File> =
        module.walkTopDown()
            .filter { it.isFile && it.extension == "kt" && it.absolutePath.contains("/src/main/") }
            .toList()

    @Test fun `composable library modules pin the shared compose compiler`() {
        val offenders = libraryModules()
            .filter { module -> kotlinSources(module).any { it.readText().contains("@Composable") } }
            .filter { module ->
                val plugins = File(module, "build.gradle.kts").readText()
                    .substringAfter("plugins {").substringBefore("}")
                !plugins.contains("libs.plugins.kotlin.compose")
            }
        check(offenders.isEmpty()) {
            "Library modules with @Composable sources must apply libs.plugins.kotlin.compose " +
                "so Composable signatures match their consumers: ${offenders.map { it.name }}"
        }
    }

    @Test fun `the shared ui library is covered by the contract`() {
        val sharedUi = libraryModules().firstOrNull { it.name == "shared-ui" }
        check(sharedUi != null) { "shared-ui module is missing from the android tree" }
        check(kotlinSources(sharedUi).any { it.readText().contains("@Composable") }) {
            "This contract assumes shared-ui still ships composables; move or update the contract"
        }
    }
}
