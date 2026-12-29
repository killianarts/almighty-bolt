package com.almightylisp.bolt

import android.content.Context
import android.content.res.AssetManager
import java.io.File

/** Where in the package's assets the app's own files are (bolt:resource). */
private const val ASSETS = "bolt-resources"

/**
 * The app's own files, unpacked where the library can open them: assets are inside the package's
 * zip, and the library reads files. Once for each install of the app, into a directory of its own,
 * and the directories of installs before are cleared.
 */
internal fun unpackResources(context: Context): File {
    val info = context.packageManager.getPackageInfo(context.packageName, 0)
    val root = File(context.filesDir, "resources")
    val target = File(root, "${info.longVersionCode}-${info.lastUpdateTime}")
    if (!target.isDirectory) {
        // Unpacked beside it and then renamed, so that half a copy is never taken for a whole one.
        val part = File(root, "part")
        part.deleteRecursively()
        part.mkdirs()
        context.assets.list(ASSETS).orEmpty().forEach {
            unpack(context.assets, "$ASSETS/$it", File(part, it))
        }
        check(part.renameTo(target)) { "The app's files could not be put in $target" }
        root.listFiles()?.filter { it != target }?.forEach { it.deleteRecursively() }
    }
    return target
}

/** The asset at [path], a file or a directory of them, copied to [to]. */
private fun unpack(assets: AssetManager, path: String, to: File) {
    val inside = assets.list(path).orEmpty()
    if (inside.isEmpty()) {
        assets.open(path).use { from -> to.outputStream().use { from.copyTo(it) } }
    } else {
        to.mkdirs()
        inside.forEach { unpack(assets, "$path/$it", File(to, it)) }
    }
}
