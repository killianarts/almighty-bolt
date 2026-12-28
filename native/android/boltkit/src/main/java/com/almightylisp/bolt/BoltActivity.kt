package com.almightylisp.bolt

import android.app.Activity
import android.content.Intent
import android.content.res.Configuration
import android.os.Bundle

/**
 * An activity that is one BoltView. It opens the app its intent names (the extra "BoltApp"), or the
 * one [appName] gives. Declare it with android:configChanges, or a turned phone starts the app anew.
 */
open class BoltActivity : Activity() {
    lateinit var boltView: BoltView
        private set

    protected open fun appName(): String = ""

    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        window.setDecorFitsSystemWindows(false)
        boltView = BoltView(this, intent.getStringExtra("BoltApp") ?: appName())
        setContentView(boltView)
    }

    override fun onResume() {
        super.onResume()
        BoltNative.lifecycle(boltView.host, 0)
        boltView.resumed()
    }

    override fun onPause() {
        boltView.paused()
        BoltNative.lifecycle(boltView.host, 2)
        super.onPause()
    }

    override fun onStop() {
        BoltNative.lifecycle(boltView.host, 1)
        super.onStop()
    }

    override fun onTrimMemory(level: Int) {
        super.onTrimMemory(level)
        if (::boltView.isInitialized) BoltNative.lifecycle(boltView.host, 3)
    }

    override fun onDestroy() {
        boltView.close()
        super.onDestroy()
    }

    override fun onConfigurationChanged(newConfig: Configuration) {
        super.onConfigurationChanged(newConfig)
        boltView.sendTraits()
    }

    override fun onActivityResult(requestCode: Int, resultCode: Int, data: Intent?) {
        if (!boltView.onActivityResult(requestCode, resultCode, data)) {
            @Suppress("DEPRECATION")
            super.onActivityResult(requestCode, resultCode, data)
        }
    }

    /** For Android 12, where back comes as a key; later ones ask the view's callback. */
    @Deprecated("Deprecated in Java")
    override fun onBackPressed() {
        if (boltView.takesBack) boltView.commitBack()
        else {
            @Suppress("DEPRECATION")
            super.onBackPressed()
        }
    }
}
