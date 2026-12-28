plugins {
    id("com.android.application") version "9.5.3" apply false
    id("com.android.library") version "9.5.3" apply false
}

// What is built goes with the rest of the build, out of the sources.
allprojects {
    layout.buildDirectory.set(rootDir.resolve("../../build/android/gradle/${project.name}"))
}
