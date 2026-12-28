plugins {
    id("com.android.library")
}

android {
    namespace = "com.almightylisp.bolt"
    compileSdk = 36
    defaultConfig {
        minSdk = 31
    }
    compileOptions {
        sourceCompatibility = JavaVersion.VERSION_17
        targetCompatibility = JavaVersion.VERSION_17
    }
    // libboltkit.so and libecl.so, which native/android/build.sh makes.
    sourceSets["main"].jniLibs.directories.add("../../../build/android/jniLibs")
}
