package com.almightylisp.bolt

import android.icu.text.BreakIterator
import android.text.Editable
import android.text.Selection
import android.text.SpannableStringBuilder
import android.view.KeyEvent
import android.view.inputmethod.BaseInputConnection
import android.view.inputmethod.EditorInfo

/*
 * The library holds the text. TextModel is the copy it last gave, changed as soon as something is
 * typed so that the keyboard sees it at once, and what an input method is composing, which the
 * library draws and does not hold until it is committed. A change names the revision of the copy it
 * was made against, and the library drops one that is stale. Offsets count UTF-16 units, into the
 * text with what is composed spliced in where the selection is.
 */
class TextModel(private val view: BoltView) {
    var active = false
        private set
    var keyboard = 0
        private set
    var returnKey = 0
        private set
    var secure = false
        private set
    var autocorrect = true
        private set

    private var text = ""
    var selectionStart = 0
        private set
    var selectionEnd = 0
        private set
    private var revision = 0

    /** What is being composed, and where the input method's cursor is in it. */
    private var marked: String? = null
    private var markedCursor = 0

    /**
     * Committed text that the input method calls composing (a word it was tapped on). The library
     * has no way to take text back into composition, so this is only noted until the input method
     * changes it, and then it is deleted and composed afresh. Nothing is lost if it never does.
     */
    private var region: Pair<Int, Int>? = null
    private var batch = 0

    private val host get() = view.host

    fun document(): String {
        val composed = marked ?: return text
        return text.substring(0, selectionStart) + composed + text.substring(selectionEnd)
    }

    /** The cursor or selection as the input method sees it, in [document]. */
    fun cursor(): Pair<Int, Int> =
        if (marked == null) selectionStart to selectionEnd
        else (selectionStart + markedCursor).let { it to it }

    private fun tell() {
        if (batch > 0 || !active) return
        val (start, end) = cursor()
        val composing = marked?.let { selectionStart to selectionStart + it.length } ?: region
        view.updateSelection(start, end, composing?.first ?: -1, composing?.second ?: -1)
    }

    fun beginBatch() {
        batch++
    }

    fun endBatch() {
        if (batch > 0) batch--
        tell()
    }

    /** What the library says the field holds now. */
    fun take(
        newKeyboard: Int, newReturnKey: Int, newSecure: Boolean, newAutocorrect: Boolean,
        newText: String, newStart: Int, newEnd: Int, newRevision: Int,
    ) {
        val fresh = !active
        val otherKind = keyboard != newKeyboard || returnKey != newReturnKey ||
            secure != newSecure || autocorrect != newAutocorrect
        // While an input method composes, the library still holds what was there before.
        val otherText = text != newText
        val otherSelection = selectionStart != newStart || selectionEnd != newEnd
        active = true
        keyboard = newKeyboard
        returnKey = newReturnKey
        secure = newSecure
        autocorrect = newAutocorrect
        revision = newRevision
        if (otherText) {
            // Not the input method's doing: what it was at is over.
            marked = null
            region = null
        }
        text = newText
        if (marked == null) {
            selectionStart = newStart.coerceIn(0, text.length)
            selectionEnd = newEnd.coerceIn(0, text.length)
        }
        when {
            fresh -> {
                view.restartInput()
                view.showKeyboard()
            }
            otherKind || otherText -> view.restartInput()
            otherSelection -> tell()
        }
    }

    fun end() {
        active = false
        marked = null
        region = null
        text = ""
        selectionStart = 0
        selectionEnd = 0
    }

    private fun edit(from: Int, to: Int, string: String, anchor: Int, caret: Int) {
        BoltNative.textEdit(host, revision, from, to, string.toByteArray(), anchor, caret)
        text = text.substring(0, from) + string + text.substring(to)
        selectionStart = minOf(anchor, caret)
        selectionEnd = maxOf(anchor, caret)
    }

    private fun replace(from: Int, to: Int, string: String, newCursor: Int) {
        val length = text.length - (to - from) + string.length
        val at = (if (newCursor > 0) from + string.length + newCursor - 1 else from + newCursor)
            .coerceIn(0, length)
        edit(from, to, string, at, at)
    }

    private fun sendKey(key: Int, modifiers: Int = 0) {
        BoltNative.key(host, true, key, modifiers)
        BoltNative.key(host, false, key, modifiers)
    }

    /** Put what is composed in the text, as [string]. */
    private fun commit(string: String) {
        BoltNative.composition(host, 1, string.toByteArray(), string.length, 0)
        text = text.substring(0, selectionStart) + string + text.substring(selectionEnd)
        selectionStart += string.length
        selectionEnd = selectionStart
        marked = null
    }

    fun finish() {
        marked?.let { commit(it) }
        region = null
        tell()
    }

    /**
     * A finger is going down, or the screen reader is pressing: what is composed is put in the
     * text first, so that it is there for whatever is pressed, and the input method starts over.
     */
    fun interrupt() {
        if (marked == null) return
        finish()
        view.restartInput()
    }

    fun type(string: String, newCursor: Int = 1) {
        if (!active) return
        val composed = region
        region = null
        when {
            string == "\n" -> {
                marked?.let { commit(it) }
                sendKey(13)
            }
            marked != null -> commit(string)
            composed != null -> replace(composed.first, composed.second, string, newCursor)
            else -> replace(selectionStart, selectionEnd, string, newCursor)
        }
        tell()
    }

    fun compose(string: String, newCursor: Int) {
        if (!active) return
        region?.let { (from, to) -> edit(from, to, "", from, from) }
        region = null
        if (marked == null) {
            if (string.isEmpty() && selectionStart == selectionEnd) return
            // What is composed takes the place of the selection, which the library removes too.
            text = text.removeRange(selectionStart, selectionEnd)
            selectionEnd = selectionStart
        }
        marked = string.ifEmpty { null }
        markedCursor = if (newCursor > 0) string.length else 0
        BoltNative.composition(host, 0, string.toByteArray(), markedCursor, 0)
        tell()
    }

    fun composeRegion(start: Int, end: Int) {
        if (!active) return
        marked?.let { commit(it) }
        val from = minOf(start, end).coerceIn(0, text.length)
        val to = maxOf(start, end).coerceIn(0, text.length)
        region = if (from < to) from to to else null
        tell()
    }

    fun select(start: Int, end: Int) {
        if (!active) return
        val composed = marked
        if (composed != null) {
            if (start == end && start - selectionStart in 0..composed.length) {
                markedCursor = start - selectionStart
                BoltNative.composition(host, 0, composed.toByteArray(), markedCursor, 0)
                tell()
                return
            }
            commit(composed)
        }
        val anchor = start.coerceIn(0, text.length)
        val caret = end.coerceIn(0, text.length)
        if (minOf(anchor, caret) != selectionStart || maxOf(anchor, caret) != selectionEnd) {
            edit(minOf(anchor, caret), minOf(anchor, caret), "", anchor, caret)
        }
        tell()
    }

    /** Where the grapheme that ends at [at] begins. */
    private fun before(string: String, at: Int): Int {
        val characters = BreakIterator.getCharacterInstance()
        characters.setText(string)
        return characters.preceding(at).let { if (it == BreakIterator.DONE) 0 else it }
    }

    fun deleteBackward() {
        if (!active) return
        region = null
        val composed = marked
        when {
            composed != null -> compose(composed.substring(0, before(composed, composed.length)), 1)
            selectionStart != selectionEnd -> replace(selectionStart, selectionEnd, "", 1)
            // At the start there is nothing to take out here; the library may still want the key.
            selectionStart == 0 -> sendKey(8)
            else -> replace(before(text, selectionStart), selectionStart, "", 1)
        }
        tell()
    }

    fun deleteSurrounding(beforeCount: Int, afterCount: Int) {
        if (!active) return
        finish()
        if (afterCount > 0 && selectionEnd < text.length) {
            var to = minOf(text.length, selectionEnd + afterCount)
            if (to < text.length && text[to].isLowSurrogate()) to++
            edit(selectionEnd, to, "", selectionStart, selectionEnd)
        }
        if (beforeCount > 0) {
            if (selectionStart == 0) {
                sendKey(8)
            } else {
                var from = maxOf(0, selectionStart - beforeCount)
                if (from > 0 && text[from].isLowSurrogate()) from--
                val kept = selectionEnd - selectionStart
                edit(from, selectionStart, "", from, from + kept)
            }
        }
        tell()
    }

    fun action() {
        finish()
        sendKey(13)
    }

    /** The edit menu's commands are the library's shortcuts, which on Android are with Control. */
    fun shortcut(letter: Char) {
        finish()
        sendKey(letter.code, 2)
    }
}

/** What an input method talks to. It reads through the Editable made of the model each time. */
class BoltInputConnection(view: BoltView, private val model: TextModel) :
    BaseInputConnection(view, true) {

    override fun getEditable(): Editable {
        val editable = SpannableStringBuilder(model.document())
        val (start, end) = model.cursor()
        Selection.setSelection(
            editable, start.coerceIn(0, editable.length), end.coerceIn(0, editable.length),
        )
        return editable
    }

    override fun beginBatchEdit(): Boolean {
        model.beginBatch()
        return true
    }

    override fun endBatchEdit(): Boolean {
        model.endBatch()
        return false
    }

    override fun commitText(text: CharSequence, newCursorPosition: Int): Boolean {
        model.type(text.toString(), newCursorPosition)
        return true
    }

    override fun setComposingText(text: CharSequence, newCursorPosition: Int): Boolean {
        model.compose(text.toString(), newCursorPosition)
        return true
    }

    override fun setComposingRegion(start: Int, end: Int): Boolean {
        model.composeRegion(start, end)
        return true
    }

    override fun finishComposingText(): Boolean {
        model.finish()
        return true
    }

    override fun setSelection(start: Int, end: Int): Boolean {
        model.select(start, end)
        return true
    }

    override fun deleteSurroundingText(beforeLength: Int, afterLength: Int): Boolean {
        model.deleteSurrounding(beforeLength, afterLength)
        return true
    }

    override fun deleteSurroundingTextInCodePoints(beforeLength: Int, afterLength: Int): Boolean {
        val document = model.document()
        val (start, end) = model.cursor()
        var from = start
        repeat(beforeLength) { if (from > 0) from -= Character.charCount(document.codePointBefore(from)) }
        var to = end
        repeat(afterLength) { if (to < document.length) to += Character.charCount(document.codePointAt(to)) }
        model.deleteSurrounding(start - from, to - end)
        return true
    }

    override fun performEditorAction(actionCode: Int): Boolean {
        if (actionCode != EditorInfo.IME_ACTION_NONE) model.action()
        return true
    }

    override fun performContextMenuAction(id: Int): Boolean {
        model.shortcut(
            when (id) {
                android.R.id.selectAll -> 'a'
                android.R.id.copy -> 'c'
                android.R.id.cut -> 'x'
                android.R.id.paste, android.R.id.pasteAsPlainText -> 'v'
                else -> return false
            },
        )
        return true
    }

    override fun sendKeyEvent(event: KeyEvent): Boolean = super.sendKeyEvent(event)
}
