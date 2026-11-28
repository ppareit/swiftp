// SPDX-License-Identifier: GPL-3.0-or-later

package be.ppareit.swiftp.gui

import android.os.Bundle

import androidx.appcompat.app.AppCompatActivity

import be.ppareit.swiftp.R

/**
 * Hosts the list of folders the user has allowed SwiFTP to serve.
 */
class AllowedFoldersActivity : AppCompatActivity() {

    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        setContentView(R.layout.allowed_folders_layout)
        AppToolbar.install(this)
        setTitle(R.string.allowed_folders_title)
        supportFragmentManager.beginTransaction()
            .replace(R.id.allowed_folders_activity_fragment, AllowedFoldersFragment())
            .commit()
    }
}
