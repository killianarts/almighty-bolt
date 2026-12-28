package com.almightylisp.bolt

import android.graphics.Rect
import android.os.Bundle
import android.view.MotionEvent
import android.view.View
import android.view.accessibility.AccessibilityEvent
import android.view.accessibility.AccessibilityManager
import android.view.accessibility.AccessibilityNodeInfo
import android.view.accessibility.AccessibilityNodeProvider

/**
 * What TalkBack reads, and UI tests: a node for each thing the library says is on the screen. The
 * library is asked only when the system asks, and tells when the answer has changed.
 */
internal class BoltAccessibility(private val view: BoltView) : AccessibilityNodeProvider() {
    private var cache: Map<Int, BoltNode>? = null
    private var focused = 0
    private var hovered = 0

    private val manager
        get() = view.context.getSystemService(AccessibilityManager::class.java)

    private fun nodes(): Map<Int, BoltNode> = cache
        ?: BoltNative.nodes(view.host).filterNotNull().associateBy { it.id }.also { cache = it }

    /** Called in the middle of a frame, so nothing here may ask the library anything. */
    fun changed() {
        cache = null
        send(View.NO_ID, AccessibilityEvent.TYPE_WINDOW_CONTENT_CHANGED)
    }

    private fun send(id: Int, type: Int) {
        if (!manager.isEnabled) return
        val parent = view.parent ?: return
        val event = AccessibilityEvent(type)
        event.packageName = view.context.packageName
        event.setSource(view, id)
        if (type == AccessibilityEvent.TYPE_WINDOW_CONTENT_CHANGED) {
            event.contentChangeTypes = AccessibilityEvent.CONTENT_CHANGE_TYPE_SUBTREE
        }
        cache?.get(id)?.let { event.text.add(it.label.ifEmpty { it.value }) }
        parent.requestSendAccessibilityEvent(view, event)
    }

    private fun boundsIn(node: BoltNode): Rect {
        val d = view.resources.displayMetrics.density
        return Rect(
            (node.x * d).toInt(), (node.y * d).toInt(),
            ((node.x + node.width) * d).toInt(), ((node.y + node.height) * d).toInt(),
        )
    }

    override fun createAccessibilityNodeInfo(virtualViewId: Int): AccessibilityNodeInfo? {
        if (virtualViewId == HOST_VIEW_ID) {
            val info = AccessibilityNodeInfo(view)
            view.onInitializeAccessibilityNodeInfo(info)
            for (node in nodes().values) {
                if (node.parent == 0) info.addChild(view, node.id)
            }
            return info
        }
        val node = nodes()[virtualViewId] ?: return null
        val info = AccessibilityNodeInfo(view, virtualViewId)
        info.packageName = view.context.packageName
        if (node.parent != 0 && node.parent in nodes()) info.setParent(view, node.parent)
        else info.setParent(view)
        for (child in nodes().values) {
            if (child.parent == node.id) info.addChild(view, child.id)
        }

        val bounds = boundsIn(node)
        @Suppress("DEPRECATION")
        info.setBoundsInParent(bounds)
        val onScreen = IntArray(2)
        view.getLocationOnScreen(onScreen)
        info.setBoundsInScreen(Rect(bounds).apply { offset(onScreen[0], onScreen[1]) })
        info.isVisibleToUser = view.isShown && Rect(0, 0, view.width, view.height).intersect(bounds)
        info.isEnabled = node.enabled
        info.isFocused = node.focused
        info.isSelected = node.selected
        info.isAccessibilityFocused = focused == node.id
        info.addAction(
            if (focused == node.id) AccessibilityNodeInfo.AccessibilityAction.ACTION_CLEAR_ACCESSIBILITY_FOCUS
            else AccessibilityNodeInfo.AccessibilityAction.ACTION_ACCESSIBILITY_FOCUS,
        )

        var clickable = false
        info.className = when (node.role) {
            "button", "pop-up-button", "menu-button", "toggle-button", "menu-item", "tab" -> {
                clickable = true
                "android.widget.Button"
            }
            "checkbox", "radio-button", "switch" -> {
                clickable = true
                info.isCheckable = true
                @Suppress("DEPRECATION")
                info.isChecked = node.value == "1"
                when (node.role) {
                    "checkbox" -> "android.widget.CheckBox"
                    "switch" -> "android.widget.Switch"
                    else -> "android.widget.RadioButton"
                }
            }
            "text-field", "text-area" -> {
                clickable = true
                info.isEditable = true
                info.isFocusable = true
                info.addAction(AccessibilityNodeInfo.AccessibilityAction.ACTION_SET_TEXT)
                "android.widget.EditText"
            }
            "slider" -> {
                info.addAction(AccessibilityNodeInfo.AccessibilityAction.ACTION_SCROLL_FORWARD)
                info.addAction(AccessibilityNodeInfo.AccessibilityAction.ACTION_SCROLL_BACKWARD)
                "android.widget.SeekBar"
            }
            "static-text" -> "android.widget.TextView"
            "image" -> "android.widget.ImageView"
            else -> "android.view.View"
        }
        when {
            info.isEditable -> {
                info.text = node.value
                info.hintText = node.label.ifEmpty { null }
            }
            node.role == "slider" -> {
                info.contentDescription = node.label
                info.stateDescription = node.value
            }
            else -> {
                info.text = node.label.ifEmpty { node.value }.ifEmpty { null }
                // A checkbox's "1" is told by its check; other values are said after the label.
                if (!info.isCheckable && node.label.isNotEmpty() && node.value.isNotEmpty()) {
                    info.stateDescription = node.value
                }
            }
        }
        info.isScreenReaderFocusable = clickable || !info.text.isNullOrEmpty() ||
            !info.contentDescription.isNullOrEmpty()
        if (clickable && node.enabled) {
            info.isClickable = true
            info.addAction(AccessibilityNodeInfo.AccessibilityAction.ACTION_CLICK)
        }
        if (node.collapsed) info.addAction(AccessibilityNodeInfo.AccessibilityAction.ACTION_EXPAND)
        if (node.expanded) info.addAction(AccessibilityNodeInfo.AccessibilityAction.ACTION_COLLAPSE)
        return info
    }

    override fun findAccessibilityNodeInfosByText(
        text: String, virtualViewId: Int,
    ): List<AccessibilityNodeInfo> = nodes().values
        .filter { it.label.contains(text, true) || it.value.contains(text, true) }
        .mapNotNull { createAccessibilityNodeInfo(it.id) }

    override fun findFocus(focus: Int): AccessibilityNodeInfo? =
        if (focus == AccessibilityNodeInfo.FOCUS_ACCESSIBILITY && focused != 0) {
            createAccessibilityNodeInfo(focused)
        } else if (focus == AccessibilityNodeInfo.FOCUS_INPUT) {
            nodes().values.firstOrNull { it.focused }?.let { createAccessibilityNodeInfo(it.id) }
        } else {
            null
        }

    override fun performAction(virtualViewId: Int, action: Int, arguments: Bundle?): Boolean {
        if (virtualViewId == HOST_VIEW_ID) return view.performAccessibilityAction(action, arguments)
        when (action) {
            AccessibilityNodeInfo.ACTION_ACCESSIBILITY_FOCUS -> {
                focused = virtualViewId
                view.invalidate()
                send(virtualViewId, AccessibilityEvent.TYPE_VIEW_ACCESSIBILITY_FOCUSED)
                return true
            }
            AccessibilityNodeInfo.ACTION_CLEAR_ACCESSIBILITY_FOCUS -> {
                if (focused == virtualViewId) focused = 0
                send(virtualViewId, AccessibilityEvent.TYPE_VIEW_ACCESSIBILITY_FOCUS_CLEARED)
                return true
            }
        }
        val asked = when (action) {
            AccessibilityNodeInfo.ACTION_CLICK -> 0
            AccessibilityNodeInfo.ACTION_EXPAND -> 1
            AccessibilityNodeInfo.ACTION_COLLAPSE -> 2
            AccessibilityNodeInfo.ACTION_LONG_CLICK -> 3
            AccessibilityNodeInfo.ACTION_SCROLL_FORWARD -> 4
            AccessibilityNodeInfo.ACTION_SCROLL_BACKWARD -> 5
            AccessibilityNodeInfo.ACTION_SET_TEXT -> 6
            else -> return false
        }
        view.input.interrupt()
        val text = arguments?.getCharSequence(AccessibilityNodeInfo.ACTION_ARGUMENT_SET_TEXT_CHARSEQUENCE)
        val done = BoltNative.perform(view.host, virtualViewId, asked, (text ?: "").toString().toByteArray())
        if (done && asked == 0) send(virtualViewId, AccessibilityEvent.TYPE_VIEW_CLICKED)
        return done
    }

    /** A finger exploring by touch: say what it is on. */
    fun hover(event: MotionEvent): Boolean {
        if (!manager.isTouchExplorationEnabled) return false
        val d = view.resources.displayMetrics.density
        val x = event.x / d
        val y = event.y / d
        val under = if (event.actionMasked == MotionEvent.ACTION_HOVER_EXIT) 0
        else nodes().values.lastOrNull {
            x >= it.x && x < it.x + it.width && y >= it.y && y < it.y + it.height &&
                (it.label.isNotEmpty() || it.value.isNotEmpty())
        }?.id ?: 0
        if (under != hovered) {
            if (under != 0) send(under, AccessibilityEvent.TYPE_VIEW_HOVER_ENTER)
            if (hovered != 0) send(hovered, AccessibilityEvent.TYPE_VIEW_HOVER_EXIT)
            hovered = under
        }
        return under != 0
    }
}
