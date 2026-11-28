// SPDX-License-Identifier: GPL-3.0-or-later

package be.ppareit.swiftp.utils

import android.app.UiModeManager
import android.content.Context
import android.content.res.Configuration

/**
 * Whether the app is shown on a TV, where a remote moves focus and BACK is always at hand.
 */
object Tv {

    @JvmStatic
    fun isTv(context: Context): Boolean {
        val uiMode = context.getSystemService(UiModeManager::class.java) ?: return false
        return uiMode.currentModeType == Configuration.UI_MODE_TYPE_TELEVISION
    }
}
