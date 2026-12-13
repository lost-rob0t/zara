plugins {
    alias(libs.plugins.android.library)
}


// Fleet identity (rage/566): the sync-home authority and permission are
// fleet-suffixed so the side-by-side debug org apps never collide with the
// release provider authority.
val fleetIdSuffix = (providers.gradleProperty("zaraFleetIdSuffix").orNull
    ?: providers.environmentVariable("ZARA_FLEET_ID_SUFFIX").orNull) ?: ""
require(fleetIdSuffix.isEmpty() || fleetIdSuffix.matches(Regex("""\.[a-z][a-z0-9_]*"""))) {
    "Zara fleet id suffix must be empty or a single lowercase DNS label like .debug"
}
val orgHomeAuthority = "ai.zara.org.sync.home" + fleetIdSuffix
val orgHomePermission = "ai.zara.org.permission.ORG_HOME" + fleetIdSuffix

abstract class GenerateFleetIdentity : DefaultTask() {
    @get:Input
    abstract val fleetSuffix: Property<String>

    @get:OutputDirectory
    abstract val outputDirectory: DirectoryProperty

    @TaskAction
    fun generate() {
        val suffix = fleetSuffix.get()
        val output = outputDirectory.get().asFile
        output.deleteRecursively()
        val dir = output.resolve("ai/zara/fleet")
        dir.mkdirs()
        val phoneApplicationId = "ai.zara.app" + suffix
        val localAiPermission = phoneApplicationId + ".permission.LOCAL_AI"
        val companionApplicationId = "ai.zara.llmserve" + suffix
        val orgHomeAuthority = "ai.zara.org.sync.home" + suffix
        val orgHomePermission = "ai.zara.org.permission.ORG_HOME" + suffix
        val isDebugFleet = suffix.isNotEmpty()
        dir.resolve("FleetIdentity.kt").writeText(
            """
            |package ai.zara.fleet
            |
            |/** Generated fleet identity (rage/566): canonical ids when the fleet
            | * suffix is empty, suffixed ids for the side-by-side debug fleet. */
            |object FleetIdentity {
            |    val PHONE_APPLICATION_ID: String = "$phoneApplicationId"
            |    val LOCAL_AI_PERMISSION: String = "$localAiPermission"
            |    val COMPANION_APPLICATION_ID: String = "$companionApplicationId"
            |    val ORG_HOME_AUTHORITY: String = "$orgHomeAuthority"
            |    val ORG_HOME_PERMISSION: String = "$orgHomePermission"
            |    val IS_DEBUG_FLEET: Boolean = $isDebugFleet
            |}
            """.trimMargin()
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
            fleetSuffix.set(fleetIdSuffix)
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
