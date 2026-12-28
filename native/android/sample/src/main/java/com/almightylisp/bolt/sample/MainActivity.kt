package com.almightylisp.bolt.sample

import android.app.ListActivity
import android.content.Intent
import android.os.Bundle
import android.view.View
import android.widget.ArrayAdapter
import android.widget.ListView
import com.almightylisp.bolt.BoltActivity

/** A list of the sample's apps. */
class MainActivity : ListActivity() {
    private val apps = listOf(
        "tabs", "glass", "panels", "counter", "places", "todo", "gallery", "7guis-counter", "7guis-temperature",
        "7guis-flight", "7guis-timer", "7guis-crud", "7guis-circles", "7guis-cells",
    )

    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        title = "almighty-bolt"
        listAdapter = ArrayAdapter(this, android.R.layout.simple_list_item_1, apps)
        listView.fitsSystemWindows = true
    }

    override fun onListItemClick(list: ListView, view: View, position: Int, id: Long) {
        startActivity(Intent(this, SampleActivity::class.java).putExtra("BoltApp", apps[position]))
    }
}

class SampleActivity : BoltActivity()
