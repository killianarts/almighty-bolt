package com.almightylisp.bolt.sample

import android.content.ContentValues
import android.content.Intent
import android.graphics.Bitmap
import android.graphics.Color
import android.graphics.Rect
import android.provider.MediaStore
import android.view.View
import android.view.ViewGroup
import android.view.inputmethod.EditorInfo
import android.view.inputmethod.InputConnection
import androidx.test.core.app.ActivityScenario
import androidx.test.core.app.ApplicationProvider
import androidx.test.ext.junit.runners.AndroidJUnit4
import androidx.test.platform.app.InstrumentationRegistry
import androidx.test.uiautomator.By
import androidx.test.uiautomator.BySelector
import androidx.test.uiautomator.UiDevice
import androidx.test.uiautomator.UiObject2
import androidx.test.uiautomator.Until
import com.almightylisp.bolt.BoltNative
import java.io.File
import java.util.regex.Pattern
import org.junit.After
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNotNull
import org.junit.Assert.assertTrue
import org.junit.Test
import org.junit.runner.RunWith

/**
 * The sample, worked as a person works it, and read as TalkBack reads it. Run with
 * `native/android/build.sh test`.
 */
@RunWith(AndroidJUnit4::class)
class BoltSampleTest {
    private val instrumentation = InstrumentationRegistry.getInstrumentation()
    private val device = UiDevice.getInstance(instrumentation)
    private var scenario: ActivityScenario<SampleActivity>? = null
    private val patience = 20_000L

    private fun open(app: String): ActivityScenario<SampleActivity> {
        val intent = Intent(ApplicationProvider.getApplicationContext(), SampleActivity::class.java)
            .putExtra("BoltApp", app)
        return ActivityScenario.launch<SampleActivity>(intent).also { scenario = it }
    }

    @After
    fun close() {
        scenario?.close()
    }

    private fun find(selector: BySelector): UiObject2 {
        val found = device.wait(Until.findObject(selector), patience)
        assertNotNull("nothing on the screen matches $selector", found)
        return found
    }

    private fun pause(milliseconds: Long) = Thread.sleep(milliseconds)

    private fun frames(): Long {
        var count = 0L
        instrumentation.runOnMainSync { count = BoltNative.frameCount() }
        return count
    }

    /** The darkest and the lightest of the pixels in [bounds] as they are on the screen. */
    private fun shades(bounds: Rect): Pair<Int, Int> {
        val screen = instrumentation.uiAutomation.takeScreenshot()
        var darkest = 255
        var lightest = 0
        for (y in bounds.top until minOf(bounds.bottom, screen.height)) {
            for (x in bounds.left until minOf(bounds.right, screen.width)) {
                val c = screen.getPixel(x, y)
                val gray = (Color.red(c) * 3 + Color.green(c) * 6 + Color.blue(c)) / 10
                darkest = minOf(darkest, gray)
                lightest = maxOf(lightest, gray)
            }
        }
        return darkest to lightest
    }

    @Test
    fun drawsAndAnswersATap() {
        open("counter")
        val button = find(By.text("Count"))
        find(By.text("0"))
        pause(1000)
        // Dark letters on a light face.
        val (darkest, lightest) = shades(button.visibleBounds)
        assertTrue("the button has no dark letters: $darkest", darkest < 60)
        assertTrue("the button has no light face: $lightest", lightest > 150)
        button.click()
        find(By.text("1"))
    }

    @Test
    fun restsWhenNothingChanges() {
        open("counter")
        find(By.text("Count"))
        pause(2000)
        val before = frames()
        assertTrue(before > 0)
        pause(2000)
        assertEquals("frames are made though nothing changes", before, frames())
        find(By.text("Count")).click()
        pause(2000)
        val after = frames()
        assertTrue("a tap made no frame", after > before)
        pause(2000)
        assertEquals("frames are made though nothing changes", after, frames())
    }

    @Test
    fun readsWhatIsChecked() {
        open("todo")
        val first = find(By.text("Read the README"))
        val second = find(By.text("Open a window from the REPL"))
        find(By.text("2 left"))
        assertTrue(first.isCheckable)
        assertTrue(first.isChecked)
        assertFalse(second.isChecked)
        second.click()
        find(By.text("1 left"))
        assertTrue(find(By.text("Open a window from the REPL")).isChecked)
    }

    @Test
    fun scrollsOnAfterAFling() {
        open("gallery")
        val before = find(By.text("Press me")).visibleBounds.top
        pause(1000)
        val x = device.displayWidth * 45 / 100
        val from = device.displayHeight * 80 / 100
        val travel = device.displayHeight / 10
        // A quick one, timed: a finger that moves slowly leaves the page where it lifted.
        device.executeShellCommand("input swipe $x $from $x ${from - travel} 80")
        pause(3000)
        val button = device.findObject(By.text("Press me"))
        val moved = if (button == null) before else before - button.visibleBounds.top
        assertTrue("the page stopped with the finger: $moved of $travel", moved > travel * 3 / 2)
    }

    /** What an input method is given to talk to, and calls it on the main thread. */
    private fun typing(act: (InputConnection) -> Unit) {
        scenario!!.onActivity { activity ->
            val connection = activity.boltView.onCreateInputConnection(EditorInfo())
            assertNotNull("nothing takes text", connection)
            act(connection!!)
        }
        instrumentation.waitForIdleSync()
        pause(300)
    }

    private fun field() = find(By.clazz("android.widget.EditText"))

    @Test
    fun takesWhatAnInputMethodComposesAndCorrects() {
        open("todo")
        field().click()
        pause(1000)
        // The test is the input method: the system's keyboard, which would talk to the field
        // at the same time, is moved to another view, where there is nothing to type in.
        scenario!!.onActivity {
            val elsewhere = View(it).apply { isFocusableInTouchMode = true }
            it.addContentView(elsewhere, ViewGroup.LayoutParams(1, 1))
            assertTrue(elsewhere.requestFocus())
        }
        pause(1000)
        // As a Japanese keyboard does: letters composed, converted, and then committed.
        typing { it.setComposingText("k", 1) }
        typing { it.setComposingText("か", 1) }
        typing { it.setComposingText("かな", 1) }
        typing { it.commitText("仮名", 1) }
        assertEquals("仮名", field().text)
        typing { it.commitText(" mlk", 1) }
        // As a keyboard that corrects does: take the word back into composition and replace it.
        typing {
            it.beginBatchEdit()
            it.setComposingRegion(3, 6)
            it.setComposingText("milk", 1)
            it.finishComposingText()
            it.endBatchEdit()
        }
        assertEquals("仮名 milk", field().text)
        typing { it.deleteSurroundingText(2, 0) }
        assertEquals("仮名 mi", field().text)
        typing {
            assertEquals("仮名 mi", it.getTextBeforeCursor(20, 0).toString())
            it.setSelection(0, 2)
            assertEquals("仮名", it.getSelectedText(0).toString())
            it.commitText("Buy", 1)
        }
        assertEquals("Buy mi", field().text)
        find(By.text("Add")).click()
        find(By.text("Buy mi"))
        find(By.text("3 left"))
    }

    @Test
    fun typesOnTheSoftwareKeyboard() {
        open("todo")
        field().click()
        // The keys of the system's keyboard, which names each by its letter.
        for (letter in listOf("h", "i")) {
            val key = find(By.desc(java.util.regex.Pattern.compile("(?i)$letter")))
            key.click()
            pause(500)
        }
        // The keyboard still composes the word as Add is pressed, which is to have it.
        find(By.text("Add")).click()
        find(By.text(java.util.regex.Pattern.compile("(?i)hi")))
        find(By.text("3 left"))
    }

    @Test
    fun backLeavesAScreenAndThenTheApp() {
        val running = open("places")
        find(By.text("Harbor")).click()
        find(By.text("Go back for the list."))
        pause(500)
        device.pressBack()
        find(By.text("Places"))
        pause(500)
        // On the list there is nowhere to go back to, so back is the system's: it leaves.
        device.pressBack()
        val deadline = System.currentTimeMillis() + patience
        while (running.state != androidx.lifecycle.Lifecycle.State.DESTROYED &&
            System.currentTimeMillis() < deadline
        ) pause(200)
        assertEquals(androidx.lifecycle.Lifecycle.State.DESTROYED, running.state)
        scenario = null
    }

    /** A dialog's button, which the theme may write in capitals. */
    private fun press(button: String) =
        find(By.clazz("android.widget.Button").text(java.util.regex.Pattern.compile("(?i)$button"))).click()

    @Test
    fun answersFromTheAlertAndTheDatePicker() {
        open("panels")
        find(By.text("Alert")).click()
        find(By.text("It is gone for good."))
        press("Delete")
        find(By.text("Delete"))
        // OK answers with the date the picker was opened on.
        find(By.text("Date")).click()
        press("OK")
        find(By.text("2026-12-29"))
        find(By.text("Alert")).click()
        press("Keep")
        find(By.text("Keep"))
        // Backed out of, the picker has answered too, and can be asked for again.
        find(By.text("Date")).click()
        find(By.clazz("android.widget.DatePicker"))
        device.pressBack()
        assertTrue(device.wait(Until.gone(By.clazz("android.widget.DatePicker")), patience))
        find(By.text("Keep"))
        find(By.text("Date")).click()
        press("OK")
        find(By.text("2026-12-29"))
    }

    /** The person picks a picture, and the app is given a copy it can read. */
    @Test
    fun answersFromThePhotoPicker() {
        val resolver = instrumentation.targetContext.contentResolver
        val values = ContentValues().apply {
            put(MediaStore.Images.Media.DISPLAY_NAME, "bolt-test.png")
            put(MediaStore.Images.Media.MIME_TYPE, "image/png")
        }
        val picture = resolver.insert(MediaStore.Images.Media.EXTERNAL_CONTENT_URI, values)!!
        try {
            resolver.openOutputStream(picture)!!.use {
                val red = Bitmap.createBitmap(64, 64, Bitmap.Config.ARGB_8888)
                red.eraseColor(Color.RED)
                red.compress(Bitmap.CompressFormat.PNG, 100, it)
            }
            open("panels")
            find(By.text("Photo")).click()
            // The newest picture comes first.
            find(By.descStartsWith("Photo taken")).click()
            find(By.textContains("/chosen/"))
        } finally {
            resolver.delete(picture, null, null)
        }
    }

    @Test
    fun sharesAndSignsIn() {
        open("panels")
        find(By.text("Share")).click()
        find(By.text("Bread and butter"))
        device.pressBack()
        find(By.text("shared"))
        // The redirect, as the browser would send it.
        fun redirect(code: Int) {
            find(By.text("Sign in")).click()
            assertTrue("no page came up", device.wait(Until.gone(By.text("Sign in")), patience))
            pause(1000)
            device.executeShellCommand("am start -a android.intent.action.VIEW -d boltsample:done?code=$code")
            find(By.text("boltsample:done?code=$code"))
        }
        redirect(1)
        // Closed by the person, the sheet has answered, and can be asked for again.
        find(By.text("Sign in")).click()
        assertTrue("no page came up", device.wait(Until.gone(By.text("Sign in")), patience))
        pause(2000)
        var backs = 0
        while (!device.hasObject(By.text("Sign in")) && backs++ < 5) {
            device.pressBack()
            pause(1000)
        }
        redirect(2)
    }

    private fun openReloading(): ActivityScenario<SampleActivity> {
        val intent = Intent(ApplicationProvider.getApplicationContext(), SampleActivity::class.java)
            .putExtra("BoltApp", "counter")
            .putExtra("BoltReload", true)
        return ActivityScenario.launch<SampleActivity>(intent).also { scenario = it }
    }

    /**
     * The count [n] on its own or with what pushed code says after it: the tests share a process, so
     * what one pushed is still what the app is made of in the next.
     */
    private fun counted(n: Int) = By.text(Pattern.compile("$n( [a-z ]+)?"))

    /** Puts where the app looks a counter that says [words] after its count. */
    private fun pushCounter(words: String) {
        val folder = File(instrumentation.targetContext.filesDir, "reload").apply { mkdirs() }
        val written = File(folder, "counter.lisp.tmp")
        written.writeText(
            """
            (in-package #:almighty-bolt-examples/counter)
            (defun make-counter ()
              (bolt:session-let ((count 0))
                (lambda ()
                  (bolt:safe-area ()
                    (bolt:row ()
                      (bolt:label (format nil "~d $words" count) :id :count)
                      (when (bolt:button "Count" :id :count-button)
                        (incf count)))))))
            (almighty-bolt/mobile/c-api:register-app "counter" 'make-counter)
            """.trimIndent(),
        )
        assertTrue(written.renameTo(File(folder, "counter.lisp")))
    }

    /** Code put where the app looks is taken up while it runs, and the count is where it was. */
    @Test
    fun takesUpNewCodeWithItsStateKept() {
        openReloading()
        find(By.text("Count")).click()
        find(counted(1))
        pushCounter("so far")
        find(By.text("1 so far"))
        find(By.text("Count")).click()
        find(By.text("2 so far"))
    }

    /** A view taken out of its window for a while goes on looking once it is back. */
    @Test
    fun takesUpNewCodeAfterItsViewIsTakenOutAndPutBack() {
        val scenario = openReloading()
        find(By.text("Count")).click()
        find(counted(1))
        lateinit var parent: ViewGroup
        lateinit var view: View
        scenario.onActivity {
            view = it.boltView
            parent = view.parent as ViewGroup
            parent.removeView(view)
        }
        // Longer than the app waits between looks.
        pause(1500)
        scenario.onActivity { parent.addView(view) }
        find(counted(1))
        pushCounter("since it came back")
        find(By.text("1 since it came back"))
    }

    @Test
    fun answersAScreenReadersPress() {
        open("counter")
        find(By.text("Count"))
        val root = instrumentation.uiAutomation.rootInActiveWindow
        val buttons = root.findAccessibilityNodeInfosByText("Count")
        assertEquals(1, buttons.size)
        assertEquals("android.widget.Button", buttons[0].className)
        assertTrue(buttons[0].performAction(android.view.accessibility.AccessibilityNodeInfo.ACTION_CLICK))
        find(By.text("1"))
    }
}
