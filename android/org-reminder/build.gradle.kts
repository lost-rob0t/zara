import java.util.Properties

plugins {
    alias(libs.plugins.android.application)
    alias(libs.plugins.kotlin.compose)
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
require(zaraVersionName.matches(Regex(
    """^(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)(-[0-9A-Za-z.-]+)?(\+[0-9A-Za-z.-]+)?$"""
))) {
    "version.properties zara.version must be SemVer"
}
require(zaraAndroidVersionCode in 1..2100000000) {
    "version.properties android.versionCode is outside Android's valid range"
}

val debugSigningKeystore = providers.environmentVariable("ZARA_ANDROID_DEBUG_KEYSTORE").orNull
val releaseSigningKeystore = providers.environmentVariable("ZARA_ANDROID_RELEASE_KEYSTORE").orNull
val releaseSigningPassword = providers.environmentVariable("ZARA_ANDROID_RELEASE_KEYSTORE_PASSWORD").orNull
val fleetIdSuffix = (providers.gradleProperty("zaraFleetIdSuffix").orNull
    ?: providers.environmentVariable("ZARA_FLEET_ID_SUFFIX").orNull).orEmpty
require(fleetIdSuffix.isEmpty() || fleetIdSuffix.matches(Regex("""\.[a-z][a-z0-9_]*"""))) {
    "Zara fleet id suffix must be empty or a single lowercase DNS label like .debug"
}
val zaraApplicationLabel = if (fleetIdSuffix.isEmpty()) "Org Reminder" else "Org Reminder Debug"


android {
    namespace = "ai.zara.org.reminder"
    compileSdk = 37

    defaultConfig {
        applicationId = "ai.zara.org.reminder" + fleetIdSuffix
        minSdk = 29
        targetSdk = 36
        versionCode = zaraAndroidVersionCode
        versionName = zaraVersionName
        manifestPlaceholders["zaraApplicationLabel"] = zaraApplicationLabel
        manifestPlaceholders["zaraOrgHomeAuthority"] =
            "ai.zara.org.sync.home" + fleetIdSuffix
        manifestPlaceholders["zaraOrgHomePermission"] =
            "ai.zara.org.permission.ORG_HOME" + fleetIdSuffix
    }

    buildFeatures { compose = true }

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
    implementation(project(":org-surfaces"))
    implementation(platform(libs.compose.bom))
    implementation(libs.activity.compose)
    implementation(libs.compose.ui)
    implementation(libs.compose.material3)
    implementation(libs.compose.ui.tooling.preview)
    testImplementation(libs.junit)
}
