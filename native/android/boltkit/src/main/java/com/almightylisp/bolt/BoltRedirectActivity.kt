package com.almightylisp.bolt

import android.app.Activity
import android.content.Intent
import android.os.Bundle

/**
 * Where a web sign-in comes back to (bolt:web-sign-in-dialog). An app that signs in declares it in
 * its manifest, exported, with an intent filter for VIEW, DEFAULT and BROWSABLE on its own scheme.
 *
 * Any app may send an address of that scheme, so the app is to check what comes back, as with any
 * redirect: a state of its own, and PKCE for a code.
 */
class BoltRedirectActivity : Activity() {
    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        val panels = BoltPanels.signingIn?.get()
        val address = intent.data
        if (panels != null && address != null) {
            panels.redirected(address)
            // Back to the app, over the browser's tab.
            startActivity(
                Intent(this, panels.activity.javaClass)
                    .addFlags(Intent.FLAG_ACTIVITY_CLEAR_TOP or Intent.FLAG_ACTIVITY_SINGLE_TOP),
            )
        }
        finish()
    }
}
