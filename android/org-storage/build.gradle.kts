plugins {
    alias(libs.plugins.android.library)
}


// Fleet identity (rage/566): the sync-home authority and permission are
// fleet-suffixed so the side-by-side debug org apps never collide with the
// release provider authority.
val fleetIdSuffix = (providers.gradleProperty("zaraFleetIdSuffix").orNull
    ?: providers.environmentVariable("ZARA_FLEET_ID_SUFFIX").orNull).orEmpty
require(fleetIdSuffix.isEmpty() || fleetIdSuffix.matches(Regex("""\.[a-z][a-z0-9_]*"""))) {
    "Zara fleet id suffix must be empty or a single lowercase DNS label like .debug"
}
val orgHomeAuthority = "ai.zara.org.sync.home" + fleetIdSuffix
val orgHomePermission = "ai.zara.org.permission.ORG_HOME" + fleetIdSuffix

abstract class GenerateFleetIdentity : DefaultTask() {
    @get:OutputDirectory
    abstract val outputDirectory: DirectoryProperty

    @TaskAction
    fun generate() {
        val output = outputDirectory.get().asFile
        output.deleteRecursively()
        val dir = output.resolve("ai/zara/fleet")
        dir.mkdirs()
        dir.resolve("FleetIdentity.kt").writeText(
            """
            |package ai.zara.fleet
            |
            |/** Generated fleet identity (rage/566): canonical ids when the fleet
            | * suffix is empty, suffixed ids for the side-by-side debug fleet. */
            |object FleetIdentity {
            |    val PHONE_APPLICATION_ID: String = "ai.zara.app" + "%SUFFIX%"
            |    val LOCAL_AI_PERMISSION: String = "ai.zara.app" + "%SUFFIX%" + ".permission.LOCAL_AI"
            |    val COMPANION_APPLICATION_ID: String = "ai.zara.llmserve" + "%SUFFIX%"
            |    val ORG_HOME_AUTHORITY: String = "%AUTHORITY%"
            |    val ORG_HOME_PERMISSION: String = "%PERMISSION%"
            |    val IS_DEBUG_FLEET: Boolean = %IS_DEBUG%
            |}
            """.trimMargin()
                .replace("%SUFFIX%", fleetIdSuffix)
                .replace("%AUTHORITY%", orgHomeAuthority)
                .replace("%PERMISSION%", orgHomePermission)
                .replace("%IS_DEBUG%", fleetIdSuffix.isNotEmpty().toString())
        )
    }
}

android {
    namespace = "ai.zara.org.storage"
    compileSdk = 37

    defaultConfig {
        minSdk = 29
    }

    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
}

dependencies {
    implementation(project(":org-core"))
    implementation(libs.documentfile)
    testImplementation(libs.junit)
}

androidComponents {
    onVariants(selector().all()) { variant ->
        val fleetTaskName = "generate${variant.name.replaceFirstChar(Char::uppercaseChar)}FleetIdentity"
        val generateFleet = tasks.register<GenerateFleetIdentity>(fleetTaskName) {
            outputDirectory.convention(
                layout.buildDirectory.dir("generated/fleetIdentity/${variant.name}")
            )
        }
        variant.sources.kotlin?.addGeneratedSourceDirectory(
            generateFleet,
            GenerateFleetIdentity::outputDirectory
        )
    }
}
