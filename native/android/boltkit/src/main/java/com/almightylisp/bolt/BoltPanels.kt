package com.almightylisp.bolt

import android.app.Activity
import android.app.AlertDialog
import android.app.DatePickerDialog
import android.app.Dialog
import android.content.ActivityNotFoundException
import android.content.DialogInterface
import android.content.Intent
import android.net.Uri
import android.os.Build
import android.os.Bundle
import android.provider.MediaStore
import android.provider.OpenableColumns
import android.util.TypedValue
import android.widget.Button
import android.widget.LinearLayout
import java.io.File
import java.lang.ref.WeakReference
import java.util.Calendar
import java.util.Locale

/**
 * What the system shows over the app: the pickers, the alert and the sheets. Each with a token is
 * answered once, with [BoltNative.answer], whether the person chooses something or closes it.
 */
internal class BoltPanels(private val view: BoltView, val activity: Activity) {
    private val waiting = mutableSetOf<Int>()
    private val dialogs = mutableSetOf<Dialog>()

    /** The tokens of the pickers that are up, by their request codes. */
    private val picks = mutableMapOf<Int, Int>()

    private var signInToken = 0
    private var signInScheme = ""

    /** Whether the activity has been left for the sign-in's page. */
    private var signInShown = false

    private fun answer(token: Int, answer: String?) {
        if (waiting.remove(token)) BoltNative.answer(view.host, token, answer?.toByteArray())
    }

    /** Run [show] after the frame that asked; if the system has nothing for it, answer no. */
    private fun show(token: Int, show: () -> Unit) {
        waiting.add(token)
        view.post {
            try {
                show()
            } catch (none: ActivityNotFoundException) {
                answer(token, null)
            }
        }
    }

    // The library reads and writes paths, so what is chosen is copied among the app's own, and what
    // is saved goes there (as on iOS).

    fun chooseFile(token: Int, save: Boolean, name: String) {
        if (save) {
            val path = File(view.context.filesDir, File(name.ifEmpty { "Untitled" }).name).path
            show(token) { answer(token, path) }
        } else {
            pick(
                token,
                Intent(Intent.ACTION_OPEN_DOCUMENT)
                    .addCategory(Intent.CATEGORY_OPENABLE)
                    .setType("*/*"),
            )
        }
    }

    fun choosePhoto(token: Int) {
        val intent = if (Build.VERSION.SDK_INT >= 33) {
            Intent(MediaStore.ACTION_PICK_IMAGES)
        } else {
            Intent(Intent.ACTION_GET_CONTENT).addCategory(Intent.CATEGORY_OPENABLE)
        }
        pick(token, intent.setType("image/*"))
    }

    private fun pick(token: Int, intent: Intent) {
        val request = FIRST_REQUEST + (token and 0xfff)
        show(token) {
            picks[request] = token
            activity.startActivityForResult(intent, request)
        }
    }

    /** For the activity's onActivityResult: true if the result was a picker's of these. */
    fun onActivityResult(request: Int, result: Int, data: Intent?): Boolean {
        val token = picks.remove(request) ?: return false
        answer(token, data?.data?.takeIf { result == Activity.RESULT_OK }?.let { copy(it) })
        return true
    }

    private fun copy(uri: Uri): String? {
        val resolver = view.context.contentResolver
        var name = "file"
        resolver.query(uri, arrayOf(OpenableColumns.DISPLAY_NAME), null, null, null)?.use {
            if (it.moveToFirst()) it.getString(0)?.let { n -> name = File(n).name }
        }
        val file = File(File(view.context.cacheDir, "chosen").apply { mkdirs() }, name)
        return resolver.openInputStream(uri)?.use { from ->
            file.outputStream().use { from.copyTo(it) }
            file.path
        }
    }

    fun share(text: String, url: String) {
        val words = listOf(text, url).filter { it.isNotEmpty() }.joinToString("\n")
        if (words.isEmpty()) return
        val send = Intent(Intent.ACTION_SEND).setType("text/plain").putExtra(Intent.EXTRA_TEXT, words)
        view.post { activity.startActivity(Intent.createChooser(send, null)) }
    }

    fun alert(token: Int, title: String, message: String, buttons: List<String>, destructive: Int) =
        show(token) {
            val dialog = AlertDialog.Builder(activity).setTitle(title).create()
            if (message.isNotEmpty()) dialog.setMessage(message)
            // Up to three buttons go where Android puts a dialog's, in their order from the left;
            // more go in a column.
            val slots = listOf(
                DialogInterface.BUTTON_NEUTRAL,
                DialogInterface.BUTTON_NEGATIVE,
                DialogInterface.BUTTON_POSITIVE,
            ).takeLast(buttons.size)
            var marked: (() -> Button?) = { null }
            if (buttons.size <= 3) {
                buttons.forEachIndexed { i, name ->
                    dialog.setButton(slots[i], name) { _, _ -> answer(token, "$i") }
                }
                if (destructive in buttons.indices) marked = { dialog.getButton(slots[destructive]) }
            } else {
                val column = LinearLayout(activity).apply { orientation = LinearLayout.VERTICAL }
                buttons.forEachIndexed { i, name ->
                    val button = Button(activity, null, android.R.attr.borderlessButtonStyle)
                    button.text = name
                    button.setOnClickListener {
                        answer(token, "$i")
                        dialog.dismiss()
                    }
                    column.addView(button)
                    if (i == destructive) marked = { button }
                }
                dialog.setView(column)
            }
            up(token, dialog)
            val error = TypedValue()
            if (activity.theme.resolveAttribute(android.R.attr.colorError, error, true)) {
                marked()?.setTextColor(error.data)
            }
        }

    fun pickDate(token: Int, year: Int, month: Int, day: Int) = show(token) {
        val today = Calendar.getInstance()
        val given = year != 0
        up(
            token,
            DatePickerDialog(
                activity,
                { _, y, m, d -> answer(token, "%04d-%02d-%02d".format(Locale.ROOT, y, m + 1, d)) },
                if (given) year else today.get(Calendar.YEAR),
                if (given) month - 1 else today.get(Calendar.MONTH),
                if (given) day else today.get(Calendar.DAY_OF_MONTH),
            ),
        )
    }

    /** Show [dialog], which answers [token] with no if it is cancelled. */
    private fun up(token: Int, dialog: Dialog) {
        dialogs.add(dialog)
        dialog.setOnCancelListener { answer(token, null) }
        dialog.setOnDismissListener { dialogs.remove(dialog) }
        dialog.show()
    }

    // Signing in on the web: a browser's tab over the app, until it sends the person to an address
    // of the app's scheme, which the system gives to BoltRedirectActivity.

    fun signIn(token: Int, url: String, scheme: String) {
        val address = Uri.parse(url)
        val web = address.scheme?.lowercase() in listOf("http", "https")
        show(token) {
            if (!web) {
                answer(token, null)
                return@show
            }
            signInToken = token
            signInScheme = scheme
            signInShown = false
            signingIn = WeakReference(this)
            // A custom tab, asked for without its library: a session, even a null one, asks.
            val extras = Bundle().apply { putBinder("android.support.customtabs.extra.SESSION", null) }
            activity.startActivity(Intent(Intent.ACTION_VIEW, address).putExtras(extras))
        }
    }

    fun redirected(url: Uri) {
        if (url.scheme.equals(signInScheme, ignoreCase = true)) answer(signInToken, url.toString())
    }

    fun paused() {
        signInShown = signInToken in waiting
    }

    /** Back in the app with no redirect: the person closed the page. */
    fun resumed() {
        if (signInShown) answer(signInToken, null)
        signInShown = false
    }

    fun close() {
        waiting.clear()
        dialogs.toList().forEach { it.dismiss() }
    }

    companion object {
        private const val FIRST_REQUEST = 0x8000

        var signingIn: WeakReference<BoltPanels>? = null
    }
}
