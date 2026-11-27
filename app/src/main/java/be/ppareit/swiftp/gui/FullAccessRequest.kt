// SPDX-License-Identifier: GPL-3.0-or-later

package be.ppareit.swiftp.gui

import android.content.ActivityNotFoundException
import android.content.Context
import android.content.Intent
import android.content.pm.PackageManager
import android.net.Uri
import android.provider.Settings
import android.widget.Toast

import androidx.activity.result.contract.ActivityResultContracts
import androidx.fragment.app.Fragment

import be.ppareit.swiftp.FsService
import be.ppareit.swiftp.R
import be.ppareit.swiftp.Util
import be.ppareit.swiftp.utils.DocumentTreePicker
import be.ppareit.swiftp.utils.LegacyStoragePermission
import be.ppareit.swiftp.utils.StorageAccessMode
import be.ppareit.swiftp.utils.StorageAccessModeStore
import be.ppareit.swiftp.utils.StorageProbe

/**
 * Asks Android for full access and, once granted, uses it: ALL_FILES and a server restart.
 *
 * Create it as a field of the fragment that asks, the launchers have to be registered before
 * the fragment is created. [onAnswered] runs when Android has answered, which for a settings
 * screen is when the user comes back from it.
 */
class FullAccessRequest(
    private val fragment: Fragment,
    private val onAnswered: OnAnswered,
) {

    /** A fun interface rather than a function type, so a Java lambda needs no Unit. */
    fun interface OnAnswered {
        fun onAnswered(granted: Boolean)
    }

    // A settings screen always answers RESULT_CANCELED, so only coming back counts
    private val settings = fragment.registerForActivityResult(
        ActivityResultContracts.StartActivityForResult()
    ) { checkGrant() }

    private val dialog = fragment.registerForActivityResult(
        ActivityResultContracts.RequestMultiplePermissions()
    ) { results -> onDialogResult(results) }

    /**
     * Modern Android opens its special-access screen. Older versions use the old storage
     * permission, which has to cope with a permanently denied dialog:
     *    - on a device that grants it, it serves the whole card
     *    - it has to cope with a permission that was denied, Android then
     *      shows no dialog at all and answers always denied, so the app
     *      info screen is the only place left to repair it.
     */
    fun launch() {
        if (StorageProbe.hasFullSdCardAccess()) {
            answer(true)
        } else if (LegacyStoragePermission.usesSettingsGrant()) {
            try {
                settings.launch(LegacyStoragePermission.settingsIntent(fragment.requireContext()))
            } catch (e: ActivityNotFoundException) {
                openAppSettings() // some TV builds lack the special access screen
            }
        } else if (androidWillNotAskAgain())
            openAppSettings() // is the only thing we can do and hope the users finds storage
        else
            dialog.launch(LegacyStoragePermission.PERMISSIONS)
    }

    /**
     * Whether a tap would bring up no dialog at all, which is the state the app info screen is
     * for. Android has three states here and only two signals for them:
     *
     * asked before | shouldShowRequestPermissionRationale | what it means
     * -------------|--------------------------------------|---------------------------------------
     * no           | false                                | the dialog will appear
     * yes          | true                                 | denied once, it will appear again
     * yes          | false                                | denied for good, it will never appear
     *
     * In that last state requestPermissions shows nothing and answers denied
     */
    private fun androidWillNotAskAgain() = LegacyStoragePermission.wasRequested()
            && !fragment.shouldShowRequestPermissionRationale(LegacyStoragePermission.PERMISSIONS[0])

    private fun onDialogResult(results: Map<String, Boolean>) {
        // Empty when the interaction was cancelled, as the old IntArray was
        val grantResults = LegacyStoragePermission.PERMISSIONS
            .filter { it in results }
            .map {
                if (results[it] == true) PackageManager.PERMISSION_GRANTED
                else PackageManager.PERMISSION_DENIED
            }
            .toIntArray()
        if (LegacyStoragePermission.onResult(grantResults)) {
            answer(true)
        } else if (grantResults.isNotEmpty() && androidWillNotAskAgain()) {
            Toast.makeText(
                fragment.requireContext(),
                R.string.allowed_folders_permission_blocked,
                Toast.LENGTH_LONG,
            ).show()
            openAppSettings()
        } else {
            answer(false)
        }
    }

    private fun openAppSettings() {
        try {
            settings.launch(
                Intent(
                    Settings.ACTION_APPLICATION_DETAILS_SETTINGS,
                    Uri.fromParts("package", fragment.requireContext().packageName, null),
                )
            )
        } catch (e: ActivityNotFoundException) {
            answer(false)
        }
    }

    private fun checkGrant() {
        Util.resetScoped()
        answer(
            LegacyStoragePermission.isGranted(fragment.requireContext())
                    && StorageProbe.hasFullSdCardAccess()
        )
    }

    private fun answer(granted: Boolean) {
        if (granted) {
            StorageAccessModeStore.select(StorageAccessMode.ALL_FILES)
            FsService.restart()
        }
        onAnswered.onAnswered(granted)
    }

    companion object {
        /**
         * Whether full access is all there is to ask for, so a FIX can ask for it straight
         * away: it was chosen before and Android's permission went, or no folder can be picked.
         */
        @JvmStatic
        fun isOnlyChoice(context: Context): Boolean =
            StorageAccessModeStore.current() == StorageAccessMode.ALL_FILES
                    || !DocumentTreePicker.isAvailable(context)
    }
}
