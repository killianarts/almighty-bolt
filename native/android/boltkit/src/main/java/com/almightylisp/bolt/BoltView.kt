package com.almightylisp.bolt

import android.app.Activity
import android.app.UiModeManager
import android.content.ClipData
import android.content.ClipboardManager
import android.content.Context
import android.content.Intent
import android.content.res.Configuration
import android.net.Uri
import android.os.Build
import android.os.Handler
import android.os.Looper
import android.provider.OpenableColumns
import android.provider.Settings
import android.text.InputType
import android.view.HapticFeedbackConstants
import android.view.KeyEvent
import android.view.MotionEvent
import android.view.SurfaceHolder
import android.view.SurfaceView
import android.view.View
import android.view.WindowInsets
import android.view.WindowInsetsAnimation
import android.view.WindowInsetsController
import android.view.accessibility.AccessibilityNodeProvider
import android.view.inputmethod.EditorInfo
import android.view.inputmethod.InputConnection
import android.view.inputmethod.InputMethodManager
import android.window.BackEvent
import android.window.OnBackAnimationCallback
import android.window.OnBackInvokedCallback
import android.window.OnBackInvokedDispatcher
import java.io.File
import kotlin.math.abs
import kotlin.math.max

/**
 * A view that runs the app registered as [appName]. It is to fill its window, which is to let it
 * draw behind the system's bars (BoltActivity does). One is open at a time; [close] it when done.
 */
class BoltView(private val activity: Activity, appName: String) :
    SurfaceView(activity), SurfaceHolder.Callback2 {

    private val panels = BoltPanels(this, activity)

    var host = 0
        private set
    private val density get() = resources.displayMetrics.density
    internal val input = TextModel(this)
    private val accessibility = BoltAccessibility(this)
    private var downX = 0f
    private var downY = 0f

    /** True while the app would take the system's back gesture. */
    var takesBack = false
        private set
    private var registeredBack: OnBackInvokedCallback? = null

    init {
        BoltNative.start(
            context.filesDir.path.toByteArray(), context.cacheDir.path.toByteArray(),
        )
        BoltNative.resources(unpackResources(context).path.toByteArray())
        isFocusable = true
        isFocusableInTouchMode = true
        // Android would otherwise lay a gray highlight over the whole focused view.
        defaultFocusHighlightEnabled = false
        importantForAccessibility = View.IMPORTANT_FOR_ACCESSIBILITY_YES
        host = BoltNative.create(this, appName.toByteArray(), density)
        holder.addCallback(this)
        setOnApplyWindowInsetsListener { _, insets -> sendInsets(insets); insets }
        // The keyboard's edge is followed as it comes and goes.
        setWindowInsetsAnimationCallback(object :
            WindowInsetsAnimation.Callback(DISPATCH_MODE_CONTINUE_ON_SUBTREE) {
            override fun onProgress(
                insets: WindowInsets, running: MutableList<WindowInsetsAnimation>,
            ): WindowInsets {
                sendInsets(insets)
                return insets
            }
        })
        sendTraits()
    }

    // Reloading, in a build being worked on.

    private var reload: Runnable? = null
    // Not the view's own handler, which it has only while it is in a window.
    private val reloadHandler = Handler(Looper.getMainLooper())

    /**
     * For a build being worked on: the .lisp files put in [directory] are loaded, deleted, and the
     * app made again by them with its state kept (bolt_dev_reload). Whoever can write there can run
     * any code in the app: call it only in a debug build, with a directory of the app's own.
     */
    fun reloadFrom(directory: File) {
        directory.mkdirs()
        reload?.let { reloadHandler.removeCallbacks(it) }
        val poll = object : Runnable {
            override fun run() {
                if (host != 0) BoltNative.devReload(directory.path.toByteArray())
                reloadHandler.postDelayed(this, 500)
            }
        }
        reload = poll
        reloadHandler.post(poll)
    }

    fun close() {
        reload?.let { reloadHandler.removeCallbacks(it) }
        reload = null
        panels.close()
        unregisterBack()
        BoltNative.destroy(host)
        host = 0
    }

    // The surface.

    override fun surfaceCreated(holder: SurfaceHolder) {
        BoltNative.surface(holder.surface)
    }

    override fun surfaceChanged(holder: SurfaceHolder, format: Int, width: Int, height: Int) {
        BoltNative.resize(host, width / density, height / density, density)
        rootWindowInsets?.let { sendInsets(it) }
    }

    override fun surfaceRedrawNeeded(holder: SurfaceHolder) {
        BoltNative.draw()
    }

    override fun surfaceDestroyed(holder: SurfaceHolder) {
        BoltNative.surface(null)
    }

    private fun sendInsets(insets: WindowInsets) {
        val safe = insets.getInsets(
            WindowInsets.Type.systemBars() or WindowInsets.Type.displayCutout(),
        )
        val keyboard = insets.getInsets(WindowInsets.Type.ime()).bottom
        val d = density
        BoltNative.insets(host, safe.top / d, safe.right / d, safe.bottom / d, safe.left / d, keyboard / d)
    }

    // The person's settings.

    fun sendTraits() {
        val configuration = resources.configuration
        val dark = configuration.uiMode and Configuration.UI_MODE_NIGHT_MASK ==
            Configuration.UI_MODE_NIGHT_YES
        val still = Settings.Global.getFloat(
            context.contentResolver, Settings.Global.ANIMATOR_DURATION_SCALE, 1f,
        ) == 0f
        val contrast = Build.VERSION.SDK_INT >= 34 &&
            context.getSystemService(UiModeManager::class.java).contrast > 0.5f
        BoltNative.traits(host, dark, configuration.fontScale, still, contrast)
        val light = WindowInsetsController.APPEARANCE_LIGHT_STATUS_BARS or
            WindowInsetsController.APPEARANCE_LIGHT_NAVIGATION_BARS
        // Null until the view is in a window, which asks again.
        windowInsetsController?.setSystemBarsAppearance(if (dark) 0 else light, light)
    }

    override fun onConfigurationChanged(newConfig: Configuration?) {
        super.onConfigurationChanged(newConfig)
        sendTraits()
    }

    // Fingers.

    override fun onTouchEvent(event: MotionEvent): Boolean {
        val phase = when (event.actionMasked) {
            MotionEvent.ACTION_DOWN, MotionEvent.ACTION_POINTER_DOWN -> 0
            MotionEvent.ACTION_MOVE -> 1
            MotionEvent.ACTION_UP, MotionEvent.ACTION_POINTER_UP -> 2
            MotionEvent.ACTION_CANCEL -> 3
            else -> return false
        }
        if (event.actionMasked == MotionEvent.ACTION_DOWN) input.interrupt()
        val all = phase == 1 || phase == 3
        for (i in 0 until event.pointerCount) {
            if (!all && i != event.actionIndex) continue
            val kind = when (event.getToolType(i)) {
                MotionEvent.TOOL_TYPE_MOUSE -> 1
                MotionEvent.TOOL_TYPE_STYLUS -> 2
                else -> 0
            }
            BoltNative.touch(
                host, phase, event.getPointerId(i), event.getX(i) / density,
                event.getY(i) / density, kind, event.getPressure(i),
            )
        }
        if (event.actionMasked == MotionEvent.ACTION_DOWN) {
            downX = event.x
            downY = event.y
        }
        // A tap while something takes text brings back a keyboard that was put away.
        if (event.actionMasked == MotionEvent.ACTION_UP &&
            abs(event.x - downX) < 16 * density && abs(event.y - downY) < 16 * density
        ) {
            postDelayed({ if (input.active) showKeyboard() }, 100)
        }
        return true
    }

    // The keyboard.

    private val inputMethods get() = context.getSystemService(InputMethodManager::class.java)

    internal fun showKeyboard() {
        requestFocus()
        windowInsetsController?.show(WindowInsets.Type.ime())
    }

    internal fun restartInput() = inputMethods.restartInput(this)

    internal fun updateSelection(start: Int, end: Int, composingStart: Int, composingEnd: Int) =
        inputMethods.updateSelection(this, start, end, composingStart, composingEnd)

    override fun onCheckIsTextEditor() = input.active

    override fun onCreateInputConnection(out: EditorInfo): InputConnection? {
        if (!input.active) return null
        var type = when (input.keyboard) {
            1 -> InputType.TYPE_CLASS_TEXT or InputType.TYPE_TEXT_VARIATION_EMAIL_ADDRESS
            2 -> InputType.TYPE_CLASS_NUMBER
            3 -> InputType.TYPE_CLASS_PHONE
            4 -> InputType.TYPE_CLASS_TEXT or InputType.TYPE_TEXT_VARIATION_URI
            5 -> InputType.TYPE_CLASS_NUMBER or InputType.TYPE_NUMBER_FLAG_DECIMAL
            else -> InputType.TYPE_CLASS_TEXT or InputType.TYPE_TEXT_FLAG_CAP_SENTENCES
        }
        if (input.secure) {
            type = InputType.TYPE_CLASS_TEXT or InputType.TYPE_TEXT_VARIATION_PASSWORD
        } else if (type and InputType.TYPE_MASK_CLASS == InputType.TYPE_CLASS_TEXT) {
            type = type or if (input.autocorrect) InputType.TYPE_TEXT_FLAG_AUTO_CORRECT
            else InputType.TYPE_TEXT_FLAG_NO_SUGGESTIONS
        }
        out.inputType = type
        out.imeOptions = EditorInfo.IME_FLAG_NO_FULLSCREEN or when (input.returnKey) {
            1 -> EditorInfo.IME_ACTION_DONE
            2 -> EditorInfo.IME_ACTION_GO
            3 -> EditorInfo.IME_ACTION_NEXT
            4 -> EditorInfo.IME_ACTION_SEARCH
            5 -> EditorInfo.IME_ACTION_SEND
            else -> EditorInfo.IME_ACTION_UNSPECIFIED
        }
        out.initialSelStart = input.selectionStart
        out.initialSelEnd = input.selectionEnd
        out.setInitialSurroundingText(input.document())
        return BoltInputConnection(this, input)
    }

    // A hardware keyboard, and the keys a software one sends.

    private fun libraryKey(event: KeyEvent): Int = when (event.keyCode) {
        KeyEvent.KEYCODE_DPAD_UP -> 0xF700
        KeyEvent.KEYCODE_DPAD_DOWN -> 0xF701
        KeyEvent.KEYCODE_DPAD_LEFT -> 0xF702
        KeyEvent.KEYCODE_DPAD_RIGHT -> 0xF703
        KeyEvent.KEYCODE_FORWARD_DEL -> 0xF728
        KeyEvent.KEYCODE_MOVE_HOME -> 0xF729
        KeyEvent.KEYCODE_MOVE_END -> 0xF72B
        KeyEvent.KEYCODE_PAGE_UP -> 0xF72C
        KeyEvent.KEYCODE_PAGE_DOWN -> 0xF72D
        KeyEvent.KEYCODE_ESCAPE -> 27
        KeyEvent.KEYCODE_TAB -> 9
        KeyEvent.KEYCODE_ENTER, KeyEvent.KEYCODE_NUMPAD_ENTER -> 13
        KeyEvent.KEYCODE_DEL -> 8
        else -> event.getUnicodeChar(0)
    }

    private fun modifiers(event: KeyEvent) =
        (if (event.isShiftPressed) 1 else 0) or (if (event.isCtrlPressed) 2 else 0) or
            (if (event.isAltPressed) 4 else 0) or (if (event.isMetaPressed) 8 else 0)

    override fun onKeyDown(keyCode: Int, event: KeyEvent): Boolean {
        if (keyCode == KeyEvent.KEYCODE_BACK || event.isSystem) return super.onKeyDown(keyCode, event)
        val modifiers = modifiers(event)
        val shortcut = modifiers and (2 or 8) != 0
        if (input.active && !shortcut) {
            if (keyCode == KeyEvent.KEYCODE_DEL) {
                input.deleteBackward()
                return true
            }
            val character = event.unicodeChar
            if (character >= 32 && keyCode != KeyEvent.KEYCODE_FORWARD_DEL) {
                input.type(String(Character.toChars(character)))
                return true
            }
        }
        val key = libraryKey(event)
        if (key == 0) return super.onKeyDown(keyCode, event)
        input.finish()
        BoltNative.key(host, true, key, modifiers)
        return true
    }

    override fun onKeyUp(keyCode: Int, event: KeyEvent): Boolean {
        if (keyCode == KeyEvent.KEYCODE_BACK || event.isSystem) return super.onKeyUp(keyCode, event)
        val key = libraryKey(event)
        if (key == 0) return super.onKeyUp(keyCode, event)
        BoltNative.key(host, false, key, modifiers(event))
        return true
    }

    // The back gesture.

    /** Back went through, on a system that does not show it going (before Android 14). */
    fun commitBack() = BoltNative.back(host, 2, 1f, 0)

    private fun registerBack() {
        if (Build.VERSION.SDK_INT < 33 || registeredBack != null) return
        val dispatcher = findOnBackInvokedDispatcher() ?: return
        val callback = if (Build.VERSION.SDK_INT >= 34) {
            object : OnBackAnimationCallback {
                override fun onBackStarted(e: BackEvent) =
                    BoltNative.back(host, 0, e.progress, e.swipeEdge)
                override fun onBackProgressed(e: BackEvent) =
                    BoltNative.back(host, 1, e.progress, e.swipeEdge)
                override fun onBackInvoked() = BoltNative.back(host, 2, 1f, 0)
                override fun onBackCancelled() = BoltNative.back(host, 3, 0f, 0)
            }
        } else {
            OnBackInvokedCallback { commitBack() }
        }
        dispatcher.registerOnBackInvokedCallback(OnBackInvokedDispatcher.PRIORITY_DEFAULT, callback)
        registeredBack = callback
    }

    private fun unregisterBack() {
        if (Build.VERSION.SDK_INT < 33) return
        registeredBack?.let { findOnBackInvokedDispatcher()?.unregisterOnBackInvokedCallback(it) }
        registeredBack = null
    }

    override fun onAttachedToWindow() {
        super.onAttachedToWindow()
        requestFocus()
        sendTraits()
        if (takesBack) registerBack()
    }

    // The screen reader.

    override fun getAccessibilityNodeProvider(): AccessibilityNodeProvider = accessibility

    override fun dispatchHoverEvent(event: MotionEvent) =
        accessibility.hover(event) || super.dispatchHoverEvent(event)

    // What the library asks, called from jni/shell.c.

    @Suppress("unused")
    private fun onTakesBack(takes: Boolean) {
        takesBack = takes
        if (takes) registerBack() else unregisterBack()
    }

    @Suppress("unused")
    private fun onTextInput(
        keyboard: Int, returnKey: Int, secure: Boolean, autocorrect: Boolean, text: ByteArray,
        selectionStart: Int, selectionEnd: Int, revision: Int,
        caretX: Float, caretY: Float, caretWidth: Float, caretHeight: Float,
    ) = input.take(
        keyboard, returnKey, secure, autocorrect, String(text, Charsets.UTF_8),
        minOf(selectionStart, selectionEnd), max(selectionStart, selectionEnd), revision,
    )

    @Suppress("unused")
    private fun onNoTextInput() {
        if (!input.active) return
        input.end()
        windowInsetsController?.hide(WindowInsets.Type.ime())
        restartInput()
    }

    @Suppress("unused")
    private fun onHaptic(kind: Int) {
        performHapticFeedback(
            when (kind) {
                0 -> HapticFeedbackConstants.CLOCK_TICK
                1 -> HapticFeedbackConstants.KEYBOARD_TAP
                2 -> HapticFeedbackConstants.VIRTUAL_KEY
                3 -> HapticFeedbackConstants.LONG_PRESS
                4 -> HapticFeedbackConstants.CONFIRM
                else -> HapticFeedbackConstants.REJECT
            },
        )
    }

    private val clipboard get() = context.getSystemService(ClipboardManager::class.java)

    @Suppress("unused")
    private fun clipboardText(): ByteArray? =
        clipboard.primaryClip?.getItemAt(0)?.coerceToText(context)?.toString()?.toByteArray()

    @Suppress("unused")
    private fun setClipboard(text: ByteArray) {
        clipboard.setPrimaryClip(ClipData.newPlainText(null, String(text, Charsets.UTF_8)))
    }

    @Suppress("unused")
    private fun onAnnounce(text: ByteArray) {
        @Suppress("DEPRECATION")
        announceForAccessibility(String(text, Charsets.UTF_8))
    }

    @Suppress("unused")
    private fun onAccessibilityChanged() = accessibility.changed()

    // What the system shows over the app (BoltPanels).

    @Suppress("unused")
    private fun chooseFile(token: Int, save: Boolean, types: ByteArray, name: ByteArray) =
        panels.chooseFile(token, save, String(name, Charsets.UTF_8))

    @Suppress("unused")
    private fun choosePhoto(token: Int) = panels.choosePhoto(token)

    @Suppress("unused")
    private fun share(text: ByteArray, url: ByteArray) =
        panels.share(String(text, Charsets.UTF_8), String(url, Charsets.UTF_8))

    @Suppress("unused")
    private fun alert(token: Int, title: ByteArray, message: ByteArray, buttons: ByteArray, destructive: Int) =
        panels.alert(
            token, String(title, Charsets.UTF_8), String(message, Charsets.UTF_8),
            String(buttons, Charsets.UTF_8).split("\n"), destructive,
        )

    @Suppress("unused")
    private fun pickDate(token: Int, year: Int, month: Int, day: Int) = panels.pickDate(token, year, month, day)

    @Suppress("unused")
    private fun webSignIn(token: Int, url: ByteArray, scheme: ByteArray) =
        panels.signIn(token, String(url, Charsets.UTF_8), String(scheme, Charsets.UTF_8))

    /** For the activity's onPause and onResume: a sign-in's page closed without a redirect. */
    fun paused() = panels.paused()

    fun resumed() = panels.resumed()

    /** For the activity's onActivityResult: true if the result was this view's. */
    fun onActivityResult(request: Int, result: Int, data: Intent?): Boolean =
        panels.onActivityResult(request, result, data)

    private companion object {
    }
}
