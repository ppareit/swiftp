// SPDX-License-Identifier: GPL-3.0-or-later

package be.ppareit.swiftp.utils

import android.content.Context
import android.content.Intent

/**
 * Android's folder picker, which SELECTED_FOLDERS needs to get its grants.
 *
 * Google TV answers OPEN_DOCUMENT_TREE with a stub that shows a toast and cancels, so a plain
 * resolveActivity check passes there while no folder can ever be chosen. Other builds may have
 * no handler at all.
 */
object DocumentTreePicker {

    private const val TV_STUBS = "com.android.tv.frameworkpackagestubs"

    @JvmStatic
    fun intent(): Intent = Intent(Intent.ACTION_OPEN_DOCUMENT_TREE)

    /** Whether a real picker answers, so the user can choose folders on this device. */
    @JvmStatic
    fun isAvailable(context: Context): Boolean {
        val handler = intent().resolveActivity(context.packageManager) ?: return false
        return handler.packageName != TV_STUBS
    }
}
