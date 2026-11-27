// SPDX-License-Identifier: GPL-3.0-or-later

package be.ppareit.swiftp.gui

import android.app.AlertDialog
import android.net.Uri
import android.os.Bundle
import android.view.LayoutInflater
import android.view.View
import android.view.ViewGroup
import android.widget.Button
import android.widget.LinearLayout
import android.widget.TextView
import android.widget.Toast

import androidx.activity.result.contract.ActivityResultContracts
import androidx.cardview.widget.CardView
import androidx.fragment.app.Fragment

import com.google.android.material.floatingactionbutton.FloatingActionButton

import be.ppareit.swiftp.FsService
import be.ppareit.swiftp.R
import be.ppareit.swiftp.users.UserStore
import be.ppareit.swiftp.utils.AllowedFolders
import be.ppareit.swiftp.utils.DocumentTreePicker
import be.ppareit.swiftp.utils.StorageAccessMode
import be.ppareit.swiftp.utils.StorageAccessModeStore
import be.ppareit.swiftp.utils.StorageProbe
import be.ppareit.swiftp.utils.StorageTree

/**
 * Android keeps the persisted URI permissions and this screen shows them.
 */
class AllowedFoldersFragment : Fragment() {

    private lateinit var folderList: LinearLayout
    private lateinit var selectedHeading: TextView
    private lateinit var allFilesCard: CardView
    private lateinit var safCard: CardView
    private lateinit var allFilesDescription: TextView
    private lateinit var allFilesButton: Button
    private lateinit var safButton: Button
    private lateinit var addButton: FloatingActionButton
    private lateinit var explanation: TextView

    private val fullAccess = FullAccessRequest(this) { refresh() }
    private val picker = registerForActivityResult(
        ActivityResultContracts.OpenDocumentTree()
    ) { treeUri -> if (treeUri != null) onFolderPicked(treeUri) }

    override fun onCreateView(
        inflater: LayoutInflater,
        container: ViewGroup?,
        savedInstanceState: Bundle?,
    ): View {
        val root = inflater.inflate(R.layout.allowed_folders_list_layout, container, false)
        folderList = root.findViewById(R.id.allowed_folders_list)
        selectedHeading = root.findViewById(R.id.allowed_folders_selected_heading)
        allFilesCard = root.findViewById(R.id.allowed_folders_all_files_card)
        safCard = root.findViewById(R.id.allowed_folders_saf_card)
        allFilesDescription = root.findViewById(R.id.allowed_folders_all_files_description)
        allFilesButton = root.findViewById(R.id.allowed_folders_all_files_btn)
        safButton = root.findViewById(R.id.allowed_folders_saf_btn)
        addButton = root.findViewById(R.id.allowed_folders_add_btn)
        explanation = root.findViewById(R.id.allowed_folders_explanation)

        allFilesButton.setOnClickListener { fullAccess.launch() }
        safButton.setOnClickListener { chooseSelectedFolders() }
        addButton.setOnClickListener { openPicker() }

        return root
    }

    override fun onResume() {
        super.onResume()
        refresh()
    }

    private fun refresh() {
        var mode = StorageAccessModeStore.current()
        if (mode == StorageAccessMode.SELECTED_FOLDERS && !AllowedFolders.hasSavedFolders()) {
            StorageAccessModeStore.select(StorageAccessMode.UNCHOSEN)
            mode = StorageAccessMode.UNCHOSEN
        }

        val fullAccessWorks = StorageProbe.hasFullSdCardAccess()
        val safIsActive = mode == StorageAccessMode.SELECTED_FOLDERS
        val allFilesIsActive = mode == StorageAccessMode.ALL_FILES && fullAccessWorks
        setSelected(allFilesCard, mode == StorageAccessMode.ALL_FILES)
        setSelected(safCard, safIsActive)

        allFilesDescription.setText(
            if (mode == StorageAccessMode.ALL_FILES && !fullAccessWorks)
                R.string.allowed_folders_all_files_repair
            else R.string.allowed_folders_all_files_description
        )
        allFilesButton.setText(
            when {
                allFilesIsActive -> R.string.allowed_folders_in_use
                fullAccessWorks -> R.string.allowed_folders_use_all_files
                else -> R.string.allowed_folders_allow_permission
            }
        )
        allFilesButton.isEnabled = !allFilesIsActive

        safButton.setText(
            when {
                safIsActive -> R.string.allowed_folders_in_use
                AllowedFolders.hasSavedFolders() -> R.string.allowed_folders_use_selected
                else -> R.string.allowed_folders_choose_selected
            }
        )
        safButton.isEnabled = !safIsActive

        // Folders granted before still work without a picker, so keep them manageable
        val hasPicker = DocumentTreePicker.isAvailable(requireContext())
        safCard.visibility =
            if (hasPicker || AllowedFolders.hasSavedFolders()) View.VISIBLE else View.GONE
        // Without a picker there is one card and nothing to choose
        explanation.visibility = if (hasPicker) View.VISIBLE else View.GONE

        selectedHeading.visibility = if (safIsActive) View.VISIBLE else View.GONE
        folderList.visibility = if (safIsActive) View.VISIBLE else View.GONE
        addButton.visibility = if (safIsActive && hasPicker) View.VISIBLE else View.GONE
        showFolders(AllowedFolders.all())
    }

    private fun showFolders(folders: List<StorageTree>) {
        folderList.removeAllViews()
        val inflater = LayoutInflater.from(requireContext())
        for (tree in folders) {
            val view = inflater.inflate(R.layout.allowed_folders_item_layout, folderList, false)
            view.findViewById<TextView>(R.id.allowed_folder_name).text = tree.name
            view.findViewById<TextView>(R.id.allowed_folder_path).text = tree.rootPath
            view.findViewById<Button>(R.id.allowed_folder_remove_btn)
                .setOnClickListener { removeFolder(tree) }
            folderList.addView(view)
        }
    }

    private fun setSelected(card: CardView, selected: Boolean) {
        card.cardElevation = (if (selected) 8 else 2) * resources.displayMetrics.density
    }

    private fun chooseSelectedFolders() {
        if (AllowedFolders.hasSavedFolders()) {
            StorageAccessModeStore.select(StorageAccessMode.SELECTED_FOLDERS)
            FsService.restart()
            refresh()
            warnAboutStrandedUsers()
        } else {
            openPicker()
        }
    }

    private fun openPicker() {
        // The TV stub would only toast and cancel
        if (!DocumentTreePicker.isAvailable(requireContext())) return
        picker.launch(null)
    }

    private fun onFolderPicked(treeUri: Uri) {
        if (!AllowedFolders.takeGrant(requireContext(), treeUri)) {
            Toast.makeText(
                requireContext(),
                R.string.allowed_folders_unsupported_provider,
                Toast.LENGTH_LONG,
            ).show()
            return
        }
        StorageAccessModeStore.select(StorageAccessMode.SELECTED_FOLDERS)
        // The storage mode may have just changed, so the running server has to be told.
        FsService.restart()
        refresh()
        warnAboutStrandedUsers()
    }

    private fun removeFolder(tree: StorageTree) {
        AllowedFolders.releaseGrant(requireContext(), tree)
        if (!AllowedFolders.hasSavedFolders()) {
            StorageAccessModeStore.select(StorageAccessMode.UNCHOSEN)
        }
        FsService.restart()
        Toast.makeText(
            requireContext(),
            getString(R.string.allowed_folders_removed, tree.name),
            Toast.LENGTH_SHORT,
        ).show()
        refresh()
        warnAboutStrandedUsers()
    }

    /**
     * Changing the allowed folders is what breaks a login that was kept in one of them, say
     * it here and offer the user to use all allowed folders.
     */
    private fun warnAboutStrandedUsers() {
        val stranded = UserStore.strandedUsers()
        if (stranded.isEmpty()) return
        val named = stranded.joinToString("\n") { "${it.username}: ${it.chroot}" }
        AlertDialog.Builder(requireContext())
            .setTitle(R.string.chroot_stranded_title)
            .setMessage(getString(R.string.chroot_stranded_message, named))
            .setNegativeButton(R.string.cancel, null)
            .setPositiveButton(R.string.chroot_stranded_fix) { _, _ ->
                stranded.forEach { UserStore.serveAllAllowedFolders(it.username) }
                FsService.checkUsersAvailable()
            }
            .show()
    }
}
