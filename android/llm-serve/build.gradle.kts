import java.util.Properties
import org.gradle.api.DefaultTask
import org.gradle.api.provider.Property
import org.gradle.api.file.DirectoryProperty
import org.gradle.api.tasks.Input
import org.gradle.api.tasks.OutputDirectory
import org.gradle.api.tasks.TaskAction

plugins {
    alias(libs.plugins.android.application)
}

fun loadZaraVersionProperties(projectRoot: java.io.File): Properties {
    val versionFile = projectRoot.resolve("../version.properties")
    require(versionFile.isFile) {
        "Canonical Zara version context is missing: " + versionFile.absolutePath
    }
    return Properties().apply {
        versionFile.inputStream().use { load(it) }
    }
}

val zaraVersionProperties = loadZaraVersionProperties(rootProject.projectDir)
val zaraVersionName = requireNotNull(zaraVersionProperties.getProperty("zara.version")) {
    "version.properties is missing zara.version"
}
val zaraAndroidVersionCode =
    zaraVersionProperties.getProperty("android.versionCode")?.toIntOrNull()
        ?: error("version.properties android.versionCode must be an integer")

val debugSigningKeystore = providers.environmentVariable("ZARA_ANDROID_DEBUG_KEYSTORE").orNull
val releaseSigningKeystore = providers.environmentVariable("ZARA_ANDROID_RELEASE_KEYSTORE").orNull
val releaseSigningPassword = providers.environmentVariable("ZARA_ANDROID_RELEASE_KEYSTORE_PASSWORD").orNull
val fleetIdSuffix = (providers.gradleProperty("zaraFleetIdSuffix").orNull
    ?: providers.environmentVariable("ZARA_FLEET_ID_SUFFIX").orNull) ?: ""
require(fleetIdSuffix.isEmpty() || fleetIdSuffix.matches(Regex("""\.[a-z][a-z0-9_]*"""))) {
    "Zara fleet id suffix must be empty or a single lowercase DNS label like .debug"
}
val zaraApplicationLabel = if (fleetIdSuffix.isEmpty()) "Zara LLM Serve" else "Zara LLM Serve Debug"

val adversarySigningKeystore =
    providers.environmentVariable("ZARA_ANDROID_ADVERSARY_KEYSTORE").orNull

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
    namespace = "ai.zara.llmserve"
    compileSdk = 37

    defaultConfig {
        applicationId = "ai.zara.llmserve" + fleetIdSuffix
        minSdk = 29
        targetSdk = 36
        versionCode = zaraAndroidVersionCode
        versionName = zaraVersionName
        manifestPlaceholders["zaraApplicationLabel"] = zaraApplicationLabel
        manifestPlaceholders["zaraLocalAiPermission"] =
            "ai.zara.app" + fleetIdSuffix + ".permission.LOCAL_AI"
    }

    sourceSets {
        getByName("main") {
            kotlin.directories += "../app/src/main/java/ai/zara/app/localai"
        }
    }

    signingConfigs {
        getByName("debug") {
            if (debugSigningKeystore != null) {
                val keyFile = file(debugSigningKeystore)
                require(keyFile.isFile) { "Zara Android debug signing keystore is missing" }
                storeFile = keyFile
                storePassword = "android"
                keyAlias = "androiddebugkey"
                keyPassword = "android"
            }
        }
        create("release") {
            if (releaseSigningKeystore != null) {
                val keyFile = file(releaseSigningKeystore)
                require(keyFile.isFile) { "Zara Android release signing keystore is missing" }
                require(releaseSigningPassword != null) { "Zara Android release keystore password is missing" }
                storeFile = keyFile
                storePassword = releaseSigningPassword
                keyAlias = "zara-release"
                keyPassword = releaseSigningPassword
            }
        }
        create("adversary") {
            if (adversarySigningKeystore != null) {
                val keyFile = file(adversarySigningKeystore)
                require(keyFile.isFile) { "Zara Android adversary test keystore is missing" }
                storeFile = keyFile
                storePassword = "android"
                keyAlias = "adversary"
                keyPassword = "android"
            }
        }
    }

    buildTypes {
        create("adversary") {
            initWith(getByName("debug"))
            applicationIdSuffix = ".adversary"
            versionNameSuffix = "-adversary"
            isDebuggable = true
            signingConfig = signingConfigs.getByName("adversary")
        }
        release {
            isMinifyEnabled = false
        }
    }

    buildTypes {
        release {
            signingConfig = signingConfigs.getByName("release")
        }
    }

    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
}

dependencies {
    implementation(libs.litert.lm.android)
    testImplementation(libs.junit)
    testImplementation(libs.org.json)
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
