plugins {
    id("com.android.application")
}

android {
    namespace = "com.almightylisp.bolt.sample"
    compileSdk = 36
    defaultConfig {
        applicationId = "com.almightylisp.bolt.sample"
        minSdk = 31
        targetSdk = 36
        versionCode = 1
        versionName = "0.1"
        testInstrumentationRunner = "androidx.test.runner.AndroidJUnitRunner"
    }
    // What build.sh puts there for the app to carry.
    sourceSets["main"].assets.directories.add("../../../build/android/assets")
    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
}

dependencies {
    implementation(project(":boltkit"))
    androidTestImplementation("androidx.test:runner:1.7.0")
    androidTestImplementation("androidx.test.ext:junit:1.3.0")
    androidTestImplementation("androidx.test.uiautomator:uiautomator:2.4.1")
}
