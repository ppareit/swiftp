// SPDX-License-Identifier: GPL-3.0-or-later

package be.ppareit.swiftp.gui

import android.view.Menu
import android.view.MenuInflater
import android.view.MenuItem

import androidx.appcompat.app.AppCompatActivity
import androidx.core.view.MenuProvider

import be.ppareit.swiftp.R

/**
 * The toolbar every screen shares: its title, the up arrow and the menu.
 *
 * Up itself is left to AppCompat, which goes to the parentActivityName from the manifest.
 */
object AppToolbar {

    @JvmStatic
    @JvmOverloads
    fun install(activity: AppCompatActivity, showUp: Boolean = true) {
        activity.setSupportActionBar(activity.findViewById(R.id.my_toolbar))
        showUp(activity, showUp)
        activity.addMenuProvider(AppMenu(activity), activity)
    }

    @JvmStatic
    fun showUp(activity: AppCompatActivity, show: Boolean) {
        activity.supportActionBar?.setDisplayHomeAsUpEnabled(show)
    }

    private class AppMenu(private val activity: AppCompatActivity) : MenuProvider {

        override fun onCreateMenu(menu: Menu, menuInflater: MenuInflater) {
            menuInflater.inflate(R.menu.menu, menu)
        }

        override fun onMenuItemSelected(menuItem: MenuItem): Boolean {
            // Up is not ours, AppCompat handles it after us
            if (menuItem.itemId != R.id.action_feedback && menuItem.itemId != R.id.action_about) {
                return false
            }
            be.ppareit.swiftp.gui.Menu().init(menuItem, activity)
            return true
        }
    }
}
