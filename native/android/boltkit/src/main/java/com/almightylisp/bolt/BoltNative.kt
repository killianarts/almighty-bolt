package com.almightylisp.bolt

import android.view.Surface

/** What libboltkit.so does (jni/shell.c). Everything is to be called on the main thread. */
object BoltNative {
    init {
        System.loadLibrary("boltkit")
    }

    external fun start(home: ByteArray, temporary: ByteArray)
    external fun resources(directory: ByteArray)
    external fun create(view: BoltView, app: ByteArray, scale: Float): Int
    external fun destroy(host: Int)
    external fun surface(surface: Surface?)
    external fun draw()
    external fun resize(host: Int, width: Float, height: Float, scale: Float)
    external fun insets(host: Int, top: Float, right: Float, bottom: Float, left: Float, keyboard: Float)
    external fun traits(host: Int, dark: Boolean, fontScale: Float, reducedMotion: Boolean, highContrast: Boolean)
    external fun touch(host: Int, phase: Int, id: Int, x: Float, y: Float, kind: Int, pressure: Float)
    external fun key(host: Int, down: Boolean, key: Int, modifiers: Int)
    external fun text(host: Int, string: ByteArray)
    external fun textEdit(
        host: Int, revision: Int, start: Int, end: Int, string: ByteArray,
        selectionStart: Int, selectionEnd: Int,
    )
    external fun composition(host: Int, kind: Int, string: ByteArray, selectionStart: Int, selectionLength: Int)
    external fun back(host: Int, phase: Int, progress: Float, edge: Int)
    external fun lifecycle(host: Int, state: Int)
    external fun answer(host: Int, token: Int, answer: ByteArray?)

    external fun devReload(directory: ByteArray): Int

    /** How many frames have been made since the process started. */
    external fun frameCount(): Long
    external fun nodes(host: Int): Array<BoltNode?>
    external fun perform(host: Int, id: Int, action: Int, string: ByteArray): Boolean
}

/** One thing on the screen, for the screen reader (bolt_a11y_node). Made by native code. */
class BoltNode(
    @JvmField val id: Int,
    @JvmField val parent: Int,
    role: ByteArray,
    label: ByteArray,
    value: ByteArray,
    @JvmField val flags: Int,
    @JvmField val x: Float,
    @JvmField val y: Float,
    @JvmField val width: Float,
    @JvmField val height: Float,
) {
    @JvmField val role = String(role, Charsets.UTF_8)
    @JvmField val label = String(label, Charsets.UTF_8)
    @JvmField val value = String(value, Charsets.UTF_8)

    val enabled get() = flags and 1 != 0
    val focused get() = flags and 2 != 0
    val selected get() = flags and 4 != 0
    val expanded get() = flags and 8 != 0
    val collapsed get() = flags and 16 != 0
}
