plugins {
    id("com.android.library")
}

android {
    namespace = "com.almightylisp.bolt"
    compileSdk = 36
    defaultConfig {
        minSdk = 31
        consumerProguardFiles("consumer-rules.pro")
    }
    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
    // libboltkit.so and libecl.so, which native/android/build.sh makes. An app built from elsewhere
    // says where its own are, with the property bolt.jniLibs.
    sourceSets["main"].jniLibs.directories.add(
        providers.gradleProperty("bolt.jniLibs").getOrElse("../../../build/android/jniLibs"),
    )
}
