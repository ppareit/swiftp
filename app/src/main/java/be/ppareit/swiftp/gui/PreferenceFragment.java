/*******************************************************************************
 * Copyright (c) 2012-2013 Pieter Pareit.
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 * <p>
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 * <p>
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 * <p>
 * Contributors:
 * Pieter Pareit - initial API and implementation
 ******************************************************************************/

package be.ppareit.swiftp.gui;

import android.Manifest;
import android.app.Activity;
import android.app.AlertDialog;
import android.content.ActivityNotFoundException;
import android.content.BroadcastReceiver;
import android.content.Context;
import android.content.Intent;
import android.content.IntentFilter;
import android.content.SharedPreferences;
import android.content.UriPermission;
import android.content.res.Resources;
import android.net.Uri;
import android.os.Build;
import android.os.Bundle;
import android.os.Handler;
import android.provider.Settings;

import androidx.annotation.Nullable;
import androidx.core.app.NotificationManagerCompat;
import androidx.core.content.ContextCompat;
import androidx.lifecycle.viewmodel.CreationExtras;
import androidx.preference.EditTextPreference;
import androidx.preference.MultiSelectListPreference;
import androidx.preference.Preference;
import androidx.preference.CheckBoxPreference;
import androidx.preference.ListPreference;
import androidx.preference.PreferenceFragmentCompat;
import androidx.preference.PreferenceManager;
import androidx.preference.PreferenceScreen;
import androidx.preference.TwoStatePreference;

import android.text.InputType;
import android.text.TextUtils;
import android.text.util.Linkify;
import android.util.ArraySet;
import android.view.inputmethod.EditorInfo;
import android.widget.TextView;
import android.widget.Toast;

import androidx.annotation.NonNull;
import androidx.annotation.RequiresApi;

import net.vrallev.android.cat.Cat;

import java.io.BufferedInputStream;
import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.net.InetAddress;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

import be.ppareit.swiftp.App;
import be.ppareit.swiftp.FsService;
import be.ppareit.swiftp.FsSettings;
import be.ppareit.swiftp.KeepAwake;
import be.ppareit.swiftp.R;
import be.ppareit.swiftp.Util;
import be.ppareit.swiftp.server.ServerProblem;
import be.ppareit.swiftp.users.FtpUser;
import be.ppareit.swiftp.users.UserStore;
import be.ppareit.swiftp.utils.AllowedFolders;
import be.ppareit.swiftp.utils.FTPSSockets;
import be.ppareit.swiftp.utils.LegacyStoragePermission;
import be.ppareit.swiftp.utils.StorageAccessMode;
import be.ppareit.swiftp.utils.StorageAccessModeStore;
import be.ppareit.swiftp.utils.Tv;

import be.ppareit.swiftp.utils.Logging;

/**
 * This is the main activity for swiftp, it enables the user to start the server service
 * and allows the users to change the settings.
 */
public class PreferenceFragment extends PreferenceFragmentCompat {

    private static final int POST_NOTIFICATIONS_REQUEST_CODE = 15;
    private static final int PICK_CERT_FILE_JKS = 84;
    private static final int PICK_CERT_FILE_BKS = 85;

    private static final SharedPreferences sp = PreferenceManager.getDefaultSharedPreferences(App.getAppContext());

    private Handler mHandler = new Handler();

    // For a FIX that has nothing to choose, Storage access is not needed to ask
    private final FullAccessRequest fullAccess =
            new FullAccessRequest(this, granted -> updateAllowedFoldersPref());

    /** How long the reason a start failed stays in the switch summary. */
    private static final long FAILURE_SHOWN_MS = 10_000;

    /** The last start failure to show in the switch summary, or 0 for none. */
    private int failureSummary = 0;

    @Override
    public void onCreatePreferences(@Nullable Bundle savedInstanceState, @Nullable String rootKey) {
        setPreferencesFromResource(R.xml.preferences, rootKey);
    }

    @NonNull
    @Override
    public CreationExtras getDefaultViewModelCreationExtras() {
        return super.getDefaultViewModelCreationExtras();
    }

    @Override
    public void onCreate(Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);

        // Helps the list to get updated without recreating the UI.
        PreferenceScreen prefScreenAdvanced = findPref("preference_screen_advanced");
        if (prefScreenAdvanced != null) {
            prefScreenAdvanced.setOnPreferenceClickListener(preference -> {
                updateIPListWithChangesFromOtherSettings();
                PreferenceFragment advanced = new PreferenceFragment();
                Bundle args = new Bundle();
                args.putString(ARG_PREFERENCE_ROOT, "preference_screen_advanced");
                advanced.setArguments(args);
                getActivity().getSupportFragmentManager().beginTransaction()
                        .replace(R.id.main_activity_fragment, advanced, "preference_screen_advanced")
                        .addToBackStack("default")
                        .commit();
                return true;
            });
        }

        TwoStatePreference runningPref = findPref("running_switch");
        if (runningPref != null) {
            updateRunningState();
            runningPref.setOnPreferenceChangeListener((preference, newValue) -> {
                if ((Boolean) newValue) {
                    FsService.start();
                } else {
                    FsService.stop();
                }
                return true;
            });
        }

        PreferenceScreen prefScreen = findPref("preference_screen");
        Preference marketVersionPref = findPref("market_version");
        if (prefScreen != null) {
            if (!App.isFreeVersion()) {
                prefScreen.removePreference(marketVersionPref);
            }
            if (!(App.isPackageInstalled("com.android.vending") ||
                    App.isPackageInstalled("com.google.market"))) {
                prefScreen.removePreference(marketVersionPref);
            }
        }
        if (marketVersionPref != null) {
            marketVersionPref.setOnPreferenceClickListener(preference -> {
                // start the market at our application
                Intent intent = new Intent(Intent.ACTION_VIEW);
                intent.setFlags(Intent.FLAG_ACTIVITY_NEW_TASK);
                intent.setData(Uri.parse("market://details?id=be.ppareit.swiftp"));
                try {
                    startActivity(intent);
                } catch (ActivityNotFoundException e) {
                    // The store can be installed and still take no market links, when disabled
                    intent.setData(Uri.parse(
                            "https://play.google.com/store/apps/details?id=be.ppareit.swiftp"));
                    try {
                        startActivity(intent);
                    } catch (ActivityNotFoundException ignored) {
                        Cat.e("No store and no browser to show the store version");
                    }
                }
                return false;
            });
        }

        Preference serverProblemPref = findPref("server_problem");
        if (serverProblemPref != null) {
            updateServerProblemPref();
            serverProblemPref.setOnPreferenceClickListener(preference -> {
                FsService.clearProblem();
                updateServerProblemPref();
                return true;
            });
        }

        Preference manageUsersPref = findPref("manage_users");
        if (manageUsersPref != null) {
            updateUsersPref();
            manageUsersPref.setOnPreferenceClickListener((preference) -> {
                startActivity(new Intent(getActivity(), ManageUsersActivity.class));
                return true;
            });
        }

        FixablePreference allowedFoldersPref = findPref("allowed_folders");
        if (allowedFoldersPref != null) {
            updateAllowedFoldersPref();
            allowedFoldersPref.setOnPreferenceClickListener((preference) -> {
                if (allowedFoldersPref.isShowingFix()
                        && FullAccessRequest.isOnlyChoice(requireContext())) {
                    fullAccess.launch();
                } else {
                    startActivity(new Intent(getActivity(), AllowedFoldersActivity.class));
                }
                return true;
            });
        }

        EditTextPreference portNumberPref = findPref("portNum");
        if (portNumberPref != null) {
            portNumberPref.setSummary(String.valueOf(FsSettings.getPortNumber()));
            portNumberPref.setOnPreferenceChangeListener((preference, newValue) -> {
                String newPortNumberString = (String) newValue;
                if (preference.getSummary().equals(newPortNumberString))
                    return false;
                int portNumber = 0;
                try {
                    portNumber = Integer.parseInt(newPortNumberString);
                } catch (Exception e) {
                    Cat.d("Error parsing port number! Moving on...");
                }
                if (portNumber <= 0 || 65535 < portNumber) {
                    Toast.makeText(getActivity(),
                            R.string.port_validation_error,
                            Toast.LENGTH_LONG).show();
                    return false;
                }
                preference.setSummary(newPortNumberString);
                FsService.restart();
                return true;
            });
        }

        final ListPreference keepAwakePref = findPref(KeepAwake.KEY);
        if (keepAwakePref != null) {
            keepAwakePref.setOnPreferenceChangeListener((preference, newValue) -> {
                KeepAwake chosen = KeepAwake.fromValue((String) newValue);
                if (KeepAwake.fromValue(keepAwakePref.getValue()) == KeepAwake.NEVER
                        && chosen != KeepAwake.NEVER) {
                    // Not yet: only once the user confirms, setValue does not come back here
                    KeepAwakeReport.confirmLeavingNever(requireContext(), chosen, () -> {
                        keepAwakePref.setValue(chosen.getValue());
                        FsService.restart();
                    });
                    return false;
                }
                FsService.restart();
                return true;
            });
        }

        final ListPreference themePref = findPref(ThemeSetting.KEY);
        if (themePref != null) {
            themePref.setOnPreferenceChangeListener((preference, newValue) -> {
                ThemeSetting.apply(requireContext(), (String) newValue);
                return true;
            });
        }

        Preference ftpsCategory = findPref("ftps");
        if (ftpsCategory != null) {
            // FTPS needs an imported certificate, and a TV has no document picker to import it
            ftpsCategory.setVisible(!Tv.isTv(requireContext()));
        }
        Preference implicitPortPref = findPref("portNumImplicit");
        if (implicitPortPref != null) {
            // The FTPS port sits with the other ports, it goes with FTPS
            implicitPortPref.setVisible(!Tv.isTv(requireContext()));
        }

        TwoStatePreference serverNotificationPref = findPref("show_server_notification");
        if (serverNotificationPref != null) {
            // no notification shade on TV, so don't show request
            serverNotificationPref.setVisible(!Tv.isTv(requireContext()));
            serverNotificationPref.setOnPreferenceChangeListener((preference, newValue) -> {
                onServerNotificationToggled();
                // Never flip on the tap alone, the system decides and onResume shows it
                return false;
            });
        }

        Preference helpPref = findPref("help");
        if (helpPref != null) {
            helpPref.setOnPreferenceClickListener(preference -> {
                Cat.v("On preference help clicked");
                Context context = getActivity();
                AlertDialog ad = new AlertDialog.Builder(context)
                        .setTitle(R.string.help_dlg_title)
                        .setMessage(R.string.help_dlg_message)
                        .setPositiveButton(android.R.string.ok, null)
                        .create();
                ad.show();
                Linkify.addLinks((TextView) ad.findViewById(android.R.id.message),
                        Linkify.ALL);
                return true;
            });
        }

        Preference aboutPref = findPref("about");
        if (aboutPref != null) {
            aboutPref.setOnPreferenceClickListener(preference -> {
                startActivity(new Intent(getActivity(), AboutActivity.class));
                return true;
            });
        }

        Preference logsPref = findPref("logs");
        if (logsPref != null) {
            logsPref.setOnPreferenceClickListener(preference -> {
                startActivity(new Intent(getActivity(), LogActivity.class));
                return true;
            });
        }

        Preference logCheckbox = findPref("enableLogging");
        if (logCheckbox != null) {
            logCheckbox.setOnPreferenceChangeListener((preference, newValue) -> {
                if (!(boolean) newValue) new Logging().clearLog();
                return true;
            });
        }

        // Used to set the low side of the port range for data connections.
        // Set both low and high to empty or 0 to use random.
        EditTextPreference pasvRangeLow = findPref("portRangePasvLow");
        if (pasvRangeLow != null) {
            pasvRangeLow.setOnPreferenceChangeListener((preference, newValue) -> {
                String lowDefault = getContext().getString(R.string.portnumber_default_pasv_low);
                preference.setSummary(checkNewPortValue((String) newValue, lowDefault));
                return true;
            });
            pasvRangeLow.setSummary(FsSettings.getPortRangeLowString());
        }

        // Used to set the high side of the port range for data connections.
        // Set both low and high to empty or 0 to use random.
        EditTextPreference pasvRangeHigh = findPref("portRangePasvHigh");
        if (pasvRangeHigh != null) {
            pasvRangeHigh.setOnPreferenceChangeListener((preference, newValue) -> {
                String highDefault = getContext().getString(R.string.portnumber_default_pasv_high);
                preference.setSummary(checkNewPortValue((String) newValue, highDefault));
                return true;
            });
            pasvRangeHigh.setSummary(FsSettings.getPortRangeHighString());
        }

        // Allows user to choos the TLS implicit port
        EditTextPreference impicitPort = findPref("portNumImplicit");
        if (impicitPort != null) {
            String implicitPortDefault = getContext().getString(R.string.portnumber_default_implicit);
            impicitPort.setOnPreferenceChangeListener((preference, newValue) -> {
                String iport = (String) newValue;
                if (iport.isEmpty()) iport = implicitPortDefault;
                preference.setSummary(iport);
                CheckBoxPreference enableImplicit = findPref("enableImplicitPort");
                if (enableImplicit != null && enableImplicit.isChecked()) {
                    enableImplicit.setSummary((String) newValue);
                }
                FsService.restart();
                return true;
            });
            impicitPort.setSummary(FsSettings.getImplicitPortString());
        }

        // Enables use of the TLS implicit port so that users can keep this port disabled if not using it.
        CheckBoxPreference enableImplicit = findPref("enableImplicitPort");
        if (enableImplicit != null) {
            enableImplicit.setOnPreferenceChangeListener((preference, newValue) -> {
                if ((boolean) newValue) {
                    String pni = FsSettings.getImplicitPortString();
                    preference.setSummary(pni);
                } else {
                    preference.setSummary("Use explicit");
                }
                FsService.restart();
                return true;
            });
            String enableImplicitSum = FsSettings.getImplicitPortString();
            if (enableImplicitSum.isEmpty()) enableImplicitSum = "Use explicit";
            else enableImplicit.setSummary(enableImplicitSum);
            enableImplicit.setSummary(enableImplicitSum);
        }

        // Allows the user to import the keystore certificate
        CheckBoxPreference certKeystore = findPref("certKeyStore");
        if (certKeystore != null) {
            certKeystore.setOnPreferenceChangeListener((preference, newValue) -> {
                if ((boolean) newValue) {
                    return startIntentForCertificateFile(PICK_CERT_FILE_JKS);
                } else {
                    FTPSSockets.deleteKeyStore();
                    certKeystore.setSummary(getString(R.string.found_x));
                    EditTextPreference certPass = findPref("certPassword");
                    if (certPass != null) {
                        String passSum = certPass.getSummary().toString();
                        if (passSum.contains(getString(R.string.found_check_green))) {
                            passSum = passSum.replace(getString(R.string.found_check_green),
                                    getString(R.string.found_check));
                        }
                        certPass.setSummary(passSum);
                    }
                    FsService.restart();
                }
                return true;
            });
            if (isCertFileFound("storej.jks")) {
                certKeystore.setSummary(getString(R.string.found_check));
            } else {
                certKeystore.setChecked(false);
                certKeystore.setSummary(getString(R.string.found_x));
            }
        }

        // Allows the user to import the trust store certificate
        CheckBoxPreference certTrustStore = findPref("certTrustStore");
        if (certTrustStore != null) {
            certTrustStore.setOnPreferenceChangeListener((preference, newValue) -> {
                if ((boolean) newValue) {
                    return startIntentForCertificateFile(PICK_CERT_FILE_BKS);
                } else {
                    FTPSSockets.deleteTrustStore();
                    certTrustStore.setSummary(getString(R.string.found_x));
                    FsService.restart();
                }
                return true;
            });
            if (isCertFileFound("storeb.bks")) {
                certTrustStore.setSummary(getString(R.string.found_check));
            } else {
                certTrustStore.setChecked(false);
                certTrustStore.setSummary(getString(R.string.found_x));
            }
        }

        // Allows user to input the certificate password
        boolean keyCertGood = FTPSSockets.checkKeyStore();
        boolean trustCertGood = FTPSSockets.checkTrustStore();
        String certCheckS = getString(R.string.found_check_green);
        EditTextPreference certPass = findPref("certPassword");
        if (certPass != null && certKeystore != null && certTrustStore != null) {
            certPass.setSummary(sp.getString("certPassStar", ""));
            certPass.setOnPreferenceChangeListener((preference, newValue) -> {
                String pass = (String) newValue;
                FTPSSockets.putCertPass(pass);

                boolean keyCertGood2 = FTPSSockets.checkKeyStore();
                boolean trustCertGood2 = FTPSSockets.checkTrustStore();
                if (keyCertGood2) certKeystore.setSummary(certCheckS);
                if (trustCertGood2) certTrustStore.setSummary(certCheckS);
                else certTrustStore.setSummary(getString(R.string.found_check));

                StringBuilder sHidden = new StringBuilder();
                for (int i = 0; i < pass.length(); i++) {
                    sHidden.append("*");
                }
                sp.edit().putString("certPassStar", sHidden.toString()).apply();
                certPass.setText(""); // Don't keep here. It goes to encrypted pref. Show can add back.
                if (keyCertGood2) {
                    certPass.setSummary(certCheckS + " " + sHidden);
                } else {
                    certPass.setSummary(getString(R.string.found_check) + " " + sHidden);
                    certKeystore.setSummary(getString(R.string.found_check));
                }
                FsService.restart();
                return true;
            });
            if (keyCertGood) {
                certKeystore.setSummary(certCheckS);
                String currentCertPassS = "";
                if (certPass.getSummary() != null)
                    currentCertPassS = certPass.getSummary().toString();
                certPass.setSummary(certCheckS + " " + currentCertPassS);
            } else {
                certPass.setSummary(getString(R.string.found_check) + " " + sp.getString("certPassStar", ""));
            }
            if (trustCertGood) {
                certTrustStore.setSummary(certCheckS);
            }
        }

        // Shows and hides the certificate password in the UI as well as scrubbing from plain text.
        CheckBoxPreference certShowPass = findPref("certShowPassword");
        if (certShowPass != null && certPass != null) {
            certShowPass.setOnPreferenceChangeListener((preference, newValue) -> {
                String checkMark;
                if (FTPSSockets.checkKeyStore()) checkMark = certCheckS;
                else if (FTPSSockets.getCertPass().length > 0)
                    checkMark = getString(R.string.found_check);
                else checkMark = getString(R.string.found_x);
                if ((boolean) newValue) {
                    certPass.setSummary(checkMark + " " + new String(FTPSSockets.getCertPass()));
                    certPass.setText(new String(FTPSSockets.getCertPass()));
                    certPass.setOnBindEditTextListener(editText -> editText.setInputType(
                            EditorInfo.TYPE_TEXT_VARIATION_VISIBLE_PASSWORD)
                    );
                } else {
                    certPass.setSummary(checkMark + " " + sp.getString("certPassStar", ""));
                    certPass.setText("");
                    certPass.setOnBindEditTextListener(editText -> editText.setInputType(
                            InputType.TYPE_CLASS_TEXT | InputType.TYPE_TEXT_VARIATION_PASSWORD)
                    );
                }
                return true;
            });
            certShowPass.setChecked(false); // Default is hidden so keep it correctly checked.
        }

        // Enables need of the client certificate.
        CheckBoxPreference useClientCert = findPref("useClientCert");
        if (useClientCert != null) {
            if (Build.VERSION.SDK_INT <= 23) {
                // Don't enable on Android 6 to avoid confusion there.
                useClientCert.setChecked(false);
                useClientCert.setEnabled(false);
            }
            useClientCert.setOnPreferenceChangeListener((preference, newValue) -> {
                FsService.restart();
                return true;
            });
        }

        // The allow/deny list where users can select to allow or deny IPs.
        MultiSelectListPreference ipList = findPref("ip_list");
        if (ipList != null) {
            Set<String> list = FsSettings.getIPList();
            Set<String> allowList = FsSettings.getAllowList();
            CharSequence[] cs = new CharSequence[0];
            cs = list.toArray(cs);
            Arrays.sort(cs);
            ipList.setEntries(cs);
            ipList.setEntryValues(cs);
            ipList.setDefaultValue(allowList);
            ipList.setOnPreferenceChangeListener((preference, newValue) -> {
                HashSet<CharSequence> csNew = (HashSet<CharSequence>) newValue;
                Set<String> failList = FsSettings.getFailList();
                Set<String> newList = new ArraySet<>();
                newList.addAll(failList);
                boolean failListSave = false;
                ArraySet<String> allows = new ArraySet<>();
                for (CharSequence newValueCS : csNew) {
                    String newValueS = newValueCS.toString();
                    allows.add(newValueS);
                    if (!failList.isEmpty() && failList.contains(newValueS)) {
                        // Its being allowed so remove from fail list
                        newList.remove(newValueS);
                        failListSave = true;
                    }
                }
                if (failListSave) FsSettings.putFailList(newList);
                putAllowList(allows);
                return true;
            });
        }

        // Allows user to manually add an IP or a small to large group of IPs using *.
        EditTextPreference manualAddIP = findPref("manuallyAddIP");
        if (manualAddIP != null) {
            manualAddIP.setOnPreferenceChangeListener((preference, newValue) -> {
                Set<String> list2 = FsSettings.getIPList();
                Set<String> newList = new ArraySet<>();
                String address = (String) newValue;
                if (address.isEmpty()) return true; // don't allow empty
                if (!list2.contains(address)) {
                    char c = address.charAt(0);
                    if (Character.isLetterOrDigit(c)) address = File.separator + address;
                    newList.add(address);
                    newList.addAll(list2);
                    FsSettings.putIPList(newList);
                    updateIPListWithChangesFromOtherSettings();
                }
                return true;
            });
        }

        // Clears all IPs from the allow/deny list that are not selected as allowed.
        CheckBoxPreference clearUnusedIPs = findPref("clearUnusedIPs");
        if (clearUnusedIPs != null) {
            clearUnusedIPs.setOnPreferenceChangeListener((preference, newValue) -> {
                if ((boolean) newValue) {
                    // Can simply replace with the allow list as that's all that will be left
                    Set<String> allowList1 = FsSettings.getAllowList();
                    FsSettings.putIPList(allowList1);
                    updateIPListWithChangesFromOtherSettings();
                }
                new Handler().postDelayed(() -> clearUnusedIPs.setChecked(false), 1000);
                return true;
            });
        }

        // Deny all IPs except for ones that are user selected as allowed.
        CheckBoxPreference denyUntil = findPref("denyUntilAllowed");
        if (denyUntil != null) {
            denyUntil.setOnPreferenceChangeListener((preference, newValue) -> {
                CheckBoxPreference denyOnFailed = findPref("denyOnFailedLogins");
                if (denyOnFailed != null) {
                    if ((boolean) newValue) {
                        denyOnFailed.setChecked(false);
                        denyOnFailed.setEnabled(false);
                    } else {
                        denyOnFailed.setChecked(false);
                        denyOnFailed.setEnabled(true);
                    }
                }
                return true;
            });
            if (denyUntil.isChecked()) {
                CheckBoxPreference denyOnFailed = findPref("denyOnFailedLogins");
                if (denyOnFailed != null) {
                    denyOnFailed.setChecked(false);
                    denyOnFailed.setEnabled(false);
                }
            }
        }

        // Deny IPs when they fail on username or password too many times.
        CheckBoxPreference denyOnFailed = findPref("denyOnFailedLogins");
        if (denyOnFailed != null && denyUntil != null) {
            denyOnFailed.setOnPreferenceChangeListener((preference, newValue) -> {
                if ((boolean) newValue) {
                    denyUntil.setChecked(false);
                    denyUntil.setEnabled(false);
                } else {
                    denyUntil.setChecked(false);
                    denyUntil.setEnabled(true);
                }
                return true;
            });
            if (denyOnFailed.isChecked()) {
                denyUntil.setChecked(false);
                denyUntil.setEnabled(false);
            }
        }

        // Used to require TLS implicit only
        CheckBoxPreference disablePlainPort = findPref("disablePlainPort");
        if (disablePlainPort != null) {
            disablePlainPort.setOnPreferenceChangeListener((preference, newValue) -> {
                CheckBoxPreference disablePlainNotExplicit = findPref("disablePlainNotExplicit");
                if (disablePlainNotExplicit != null) {
                    if ((boolean) newValue) {
                        disablePlainNotExplicit.setChecked(false);
                        disablePlainNotExplicit.setEnabled(false);
                    } else {
                        disablePlainNotExplicit.setChecked(false);
                        disablePlainNotExplicit.setEnabled(true);
                    }
                }
                FsService.restart();
                return true;
            });
            if (disablePlainPort.isChecked()) {
                CheckBoxPreference disablePlainNotExplicit = findPref("disablePlainNotExplicit");
                if (disablePlainNotExplicit != null) {
                    disablePlainNotExplicit.setChecked(false);
                    disablePlainNotExplicit.setEnabled(false);
                }
            }
        }

        // Used to disable plain connections but allow TLS explicit connections. Explicit starts off
        // as a plain connection.
        CheckBoxPreference disablePlainNotExplicit = findPref("disablePlainNotExplicit");
        if (disablePlainNotExplicit != null && disablePlainPort != null) {
            disablePlainNotExplicit.setOnPreferenceChangeListener((preference, newValue) -> {
                if ((boolean) newValue) {
                    disablePlainPort.setChecked(false);
                    disablePlainPort.setEnabled(false);
                } else {
                    disablePlainPort.setChecked(false);
                    disablePlainPort.setEnabled(true);
                }
                FsService.restart();
                return true;
            });
            if (disablePlainNotExplicit.isChecked()) {
                disablePlainPort.setChecked(false);
                disablePlainPort.setEnabled(false);
            }
        }

        MultiSelectListPreference limitTLSProtocols = findPref("limitTLSProtocols");
        if (limitTLSProtocols != null) {
            final CharSequence[] tlsProtocols = FTPSSockets.getSupportedProtocols();
            limitTLSProtocols.setEntries(tlsProtocols);
            limitTLSProtocols.setEntryValues(tlsProtocols);
            limitTLSProtocols.setOnPreferenceChangeListener((preference, newValue) -> {
                HashSet<CharSequence> csNew = (HashSet<CharSequence>) newValue;
                Set<String> newList = new ArraySet<>();
                for (CharSequence newValueCS : csNew) {
                    String newValueS = newValueCS.toString();
                    newList.add(newValueS);
                }
                putProtocolList(newList);
                FsService.restart();
                return true;
            });
        }
    }

    /*
     * Checks if the internal copy of the TLS certificate is found.
     * */
    private boolean isCertFileFound(String filename) {
        try {
            File cacheFile = new File(App.getAppContext().getCacheDir(), filename);
            long fileSize = cacheFile.length();
            return fileSize != 0;
        } catch (Exception e) {
            return false;
        }
    }

    /*
     * Basically a validation of the port.
     * 0 value can be used to return back to random.
     * */
    private String checkNewPortValue(String newValue, String defaultPortValue) {
        String port = newValue;
        if (port.isEmpty()) port = defaultPortValue;
        int high = Integer.parseInt(port);
        if (high < 0) port = "0"; // Negatives are not ever valid.
        return port;
    }

    /*
    * Keeping private.
    * Puts reworked set to FTPS allow deny list.
    * */
    private void putAllowList(Set<String> newList) {
        sp.edit().putStringSet("AllowIPs", newList).apply();
    }

    /*
     * Keeping private.
     * Puts reworked set to FTPS protocol list.
     * */
    private void putProtocolList(Set<String> newList) {
        sp.edit().putStringSet("FTPSProtocolList", newList).apply();
    }

    /*
     * Updates the allow/deny list pref. For use after other settings have made changes.
     * Eg Manually add an IP to the list from another setting. Have to then upload the list pref here.
     * */
    private void updateIPListWithChangesFromOtherSettings() {
        MultiSelectListPreference ipList1 = findPref("ip_list");
        Set<String> list1 = FsSettings.getIPList();
        Set<String> allowList1 = FsSettings.getAllowList();
        CharSequence[] cs1 = new CharSequence[0];
        cs1 = list1.toArray(cs1);
        Arrays.sort(cs1);
        ipList1.setEntries(cs1);
        ipList1.setEntryValues(cs1);
        ipList1.setDefaultValue(allowList1);
    }

    /*
     * Opens the Android file picker for importing the user provided TLS certificate.
     * Returns false when there is no picker to open, a TV may have none.
     * */
    private boolean startIntentForCertificateFile(int requestCode) {
        Intent intent = new Intent(Intent.ACTION_OPEN_DOCUMENT);
        intent.addCategory(Intent.CATEGORY_OPENABLE);
        intent.setType("*/*");
        try {
            startActivityForResult(intent, requestCode);
            return true;
        } catch (ActivityNotFoundException e) {
            Cat.e("No document picker to import a certificate with");
            return false;
        }
    }

    /**
     * The switch shows whether Android will really display our notification, so switching it
     * on means asking the system, and switching it off means sending the user to the system
     * settings: an app can neither revoke its own permission nor hide the notification of a
     * running foreground service.
     */
    private void onServerNotificationToggled() {
        final Context context = getActivity();
        if (context == null) return;
        if (NotificationManagerCompat.from(context).areNotificationsEnabled()) {
            openNotificationSettings(context);
        } else if (Build.VERSION.SDK_INT >= 33 && canRequestPostNotifications()) {
            sp.edit().putBoolean("post_notifications_requested", true).apply();
            requestPermissions(new String[]{Manifest.permission.POST_NOTIFICATIONS},
                    POST_NOTIFICATIONS_REQUEST_CODE);
        } else {
            openNotificationSettings(context);
        }
    }

    /**
     * The system shows its dialog once, after that requestPermissions is silently ignored.
     * shouldShowRequestPermissionRationale can not tell "never asked" from "denied for
     * good", both are false, hence the stored flag.
     */
    @RequiresApi(api = 33)
    private boolean canRequestPostNotifications() {
        if (!sp.getBoolean("post_notifications_requested", false)) return true;
        return shouldShowRequestPermissionRationale(Manifest.permission.POST_NOTIFICATIONS);
    }

    /**
     * ACTION_APP_NOTIFICATION_SETTINGS is only public since API 26, fallback if needed
     */
    private void openNotificationSettings(Context context) {
        if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.O) {
            try {
                startActivity(new Intent(Settings.ACTION_APP_NOTIFICATION_SETTINGS)
                        .putExtra(Settings.EXTRA_APP_PACKAGE, context.getPackageName()));
                return;
            } catch (ActivityNotFoundException e) {
                Cat.e("No notification settings screen, falling back on the app details");
            }
        }
        // fallback if above call did not work, show app details settings, contains notification
        startActivity(new Intent(Settings.ACTION_APPLICATION_DETAILS_SETTINGS,
                Uri.fromParts("package", context.getPackageName(), null)));
    }

    /**
     * Read the state of the switch from the system, the only place it is kept.
     */
    private void updateServerNotificationPref() {
        TwoStatePreference serverNotificationPref = findPref("show_server_notification");
        if (serverNotificationPref == null) return;
        final Context context = serverNotificationPref.getContext();
        final boolean enabled = NotificationManagerCompat.from(context).areNotificationsEnabled();
        // Android suppressed our notification while it was not allowed and does not bring it
        // back on its own, so post it again now that it may be shown.
        if (enabled && !serverNotificationPref.isChecked() && FsService.isRunning()) {
            NotificationManagerCompat.from(context).notify(FsNotification.NOTIFICATION_ID,
                    FsNotification.setupNotification(context));
        }
        serverNotificationPref.setChecked(enabled);
    }

    @Override
    public void onRequestPermissionsResult(int requestCode,
                                           @NonNull String[] permissions,
                                           @NonNull int[] grantResults) {
        if (requestCode == POST_NOTIFICATIONS_REQUEST_CODE) {
            // Denying is fine, the server runs either way
            updateServerNotificationPref();
        }
    }

    @Override
    public void onResume() {
        super.onResume();

        updateRunningState();
        updateUsersPref();
        updateAllowedFoldersPref();
        updateServerNotificationPref();
        updateServerProblemPref();

        Cat.d("onResume: Registering the FTP server actions");
        IntentFilter filter = new IntentFilter();
        filter.addAction(FsService.ACTION_STARTED);
        filter.addAction(FsService.ACTION_STOPPED);
        filter.addAction(FsService.ACTION_FAILEDTOSTART);
        filter.addAction(FsService.ACTION_PROBLEM_CHANGED);

        // Our own actions only, so no other app can drive the screen state.
        ContextCompat.registerReceiver(requireActivity(), mFsActionsReceiver, filter,
                ContextCompat.RECEIVER_NOT_EXPORTED);
    }

    @Override
    public void onPause() {
        super.onPause();

        Cat.v("onPause: Unregistering the FTPServer actions");
        requireActivity().unregisterReceiver(mFsActionsReceiver);
    }

    @Override
    public void onActivityResult(int requestCode, int resultCode, Intent resultData) {
        Cat.d("onActivityResult called");
        // The folder picker used to be answered here, for the "write external storage" checkbox.
        // It lives in AllowedFoldersFragment now, so only the certificate pickers are left.
        if (requestCode == PICK_CERT_FILE_JKS && resultCode == Activity.RESULT_OK) {
            Uri uri = resultData.getData();
            if (uri == null) return;
            importCertFromIntentResult(uri, "storej.jks", "certKeyStore");
        } else if (requestCode == PICK_CERT_FILE_BKS && resultCode == Activity.RESULT_OK) {
            Uri uri = resultData.getData();
            if (uri == null) return;
            importCertFromIntentResult(uri, "storeb.bks", "certTrustStore");
        }
    }

    /*
     * Imports the user provided certificate file, tests it, and provides visual working state.
     * */
    private void importCertFromIntentResult(Uri uri, String certFilename, String certPrefKey) {
        importCertFile(uri, certFilename);
        CheckBoxPreference certPref = findPref(certPrefKey);
        if (isCertFileFound(certFilename)) {
            certPref.setSummary(getString(R.string.found_check));
            if (FTPSSockets.getCertPass().length > 0) {
                if (FTPSSockets.checkTrustStore()) {
                    certPref.setSummary(getString(R.string.found_check_green));
                    if (FTPSSockets.checkKeyStore()) {
                        EditTextPreference certPass = findPref("certPassword");
                        String s = certPass.getSummary().toString();
                        s = getString(R.string.found_check_green) + s.substring(1);
                        certPass.setSummary(s);
                    }
                }
            }
            FsService.restart();
        } else {
            certPref.setChecked(false);
            certPref.setSummary(getString(R.string.found_x));
        }
    }

    /*
     * Copies the user provided certificate file to app cache
     * Just going to do on UI thread as responsiveness is great. Only a small amount of kb.
     * */
    private void importCertFile(Uri uri, String filename) {
        FileOutputStream fos = null;
        BufferedInputStream br = null;
        try (InputStream is = App.getAppContext().getContentResolver().openInputStream(uri)) {
            br = new BufferedInputStream(is);
            File cacheFile = new File(App.getAppContext().getCacheDir(), filename);
            fos = new FileOutputStream(cacheFile);
            byte[] buffer = new byte[1024];
            int count;
            while ((count = br.read(buffer)) != -1) {
                fos.write(buffer, 0, count);
            }
            br.close();
        } catch (Exception e) {
            //
        } finally {
            if (fos != null) {
                try {
                    fos.close();
                } catch (IOException e) {
                    //
                }
            }
            if (br != null) {
                try {
                    br.close();
                } catch (IOException e) {
                    //
                }
            }
        }
    }

    /**
     * Update the summary for the allowed folders, which is the one line telling the user what
     * the server can actually reach. Either the device serves all of the card by itself, or the
     * folders that have been chosen, or nothing has been chosen yet and the server cannot serve
     * anything at all.
     *
     * That last case is the one the FIX button is for. It is the same state CmdPASS refuses a
     * login for, and the only person who can undo it is the one holding the device, since a
     * folder can be granted nowhere else.
     */
    private void updateAllowedFoldersPref() {
        FixablePreference allowedFoldersPref = findPref("allowed_folders");
        if (allowedFoldersPref == null) return;
        StorageAccessMode mode = StorageAccessModeStore.current();
        List<String> names = AllowedFolders.names();
        boolean nothingIsShared = false;
        if (mode == StorageAccessMode.SELECTED_FOLDERS && !names.isEmpty()) {
            allowedFoldersPref.setSummary(TextUtils.join(", ", names));
        } else if (mode == StorageAccessMode.ALL_FILES && Util.hasFullSdCardAccess()) {
            allowedFoldersPref.setSummary(R.string.allowed_folders_full_access);
        } else if (FullAccessRequest.isOnlyChoice(requireContext())) {
            allowedFoldersPref.setSummary(R.string.allowed_folders_allow_access);
            nothingIsShared = true;
        } else if (mode == StorageAccessMode.SELECTED_FOLDERS) {
            allowedFoldersPref.setSummary(R.string.allowed_folders_choose);
            nothingIsShared = true;
        } else {
            allowedFoldersPref.setSummary(R.string.allowed_folders_choose_access);
            nothingIsShared = true;
        }
        allowedFoldersPref.setShowFix(nothingIsShared);
    }

    /**
     * Update the summary for the users. When there are no users, ask to add at least one user.
     * When there is one user, display helpful message about user/password. When there are
     * multiple users, refer to the list. Show FIX when neither a named user nor anonymous login
     * is available, because no client could authenticate in that state.
     */
    private void updateUsersPref() {
        FixablePreference manageUsersPref = findPref("manage_users");
        if (manageUsersPref == null) return;
        List<FtpUser> users = UserStore.INSTANCE.users();
        boolean anonymousAllowed = FsSettings.allowAnonymous();
        final String summary;
        switch (users.size()) {
            case 0:
                summary = getString(R.string.manage_users_no_users);
                break;
            case 1:
                FtpUser user = users.get(0);
                summary = user.getUsername() + ":" + user.getPassword();
                break;
            default:
                summary = getString(R.string.manage_users_multiple_users);
        }
        // anonymous is edited on that same screen, so it has to show up here as well
        if (anonymousAllowed) {
            manageUsersPref.setSummary(getString(R.string.manage_users_with_anonymous, summary));
        } else {
            manageUsersPref.setSummary(summary);
        }
        manageUsersPref.setShowFix(users.isEmpty() && !anonymousAllowed);
        // a user kept in a folder that is not shared any more is refused, so it belongs here
        // rather than only on the screen behind this line
        List<FtpUser> stranded = UserStore.INSTANCE.strandedUsers();
        if (!stranded.isEmpty()) {
            manageUsersPref.setSummary(getString(R.string.manage_users_folder_not_shared,
                    stranded.get(0).getUsername()));
            manageUsersPref.setShowFix(true);
        }
    }

    /**
     * Display helpful message in the summary about the state of the ftp server. When the
     * server is running, display the ip address to reach it. When there was
     * a failure starting the server, let this know.
     */
    private void updateRunningState() {
        Resources res = getResources();
        TwoStatePreference runningPref = findPref("running_switch");
        if (runningPref == null) return;
        if (FsService.isRunning()) {
            runningPref.setChecked(true);
            failureSummary = 0;
            // Fill in the FTP server address
            InetAddress address = FsService.getLocalInetAddress();
            if (address == null) {
                Cat.v("Unable to retrieve wifi ip address");
                runningPref.setSummary(R.string.running_summary_failed_to_get_ip_address);
                return;
            }
            String ipText = "ftp://" + address.getHostAddress() + ":" + FsSettings.getPortNumber();
            if (FsSettings.isImplicitUsed()) ipText += ", " + FsSettings.getPortNumberImplicit();
            ipText += "/";
            String summary = res.getString(R.string.running_summary_started, ipText);
            runningPref.setSummary(summary);
        } else {
            runningPref.setChecked(false);
            if (failureSummary != 0) {
                runningPref.setSummary(failureSummary);
                // Cleared on a timer rather than on the next broadcast, because the next
                // broadcast is the ACTION_STOPPED that trails the failure.
                mHandler.postDelayed(() -> {
                    failureSummary = 0;
                    updateRunningState();
                }, FAILURE_SHOWN_MS);
            } else {
                runningPref.setSummary(R.string.running_summary_stopped);
            }
        }
    }

    /**
     * Show whatever is currently wrong with the server, or hide the row when nothing is. The
     * problem is asked for rather than taken from the broadcast, so a problem raised while this
     * screen was closed still shows up when it opens.
     *
     * The server reports which problem it hit and the numbers that go in it, never a sentence:
     * the wording belongs here, in the string table, where it can be translated and where the
     * server package needs no Context.
     */
    private void updateServerProblemPref() {
        Preference problemPref = findPref("server_problem");
        if (problemPref == null) return;
        ServerProblem problem = FsService.getProblem();
        problemPref.setVisible(problem != null);
        if (problem != null) {
            problemPref.setSummary(describe(problem, FsService.getProblemArgs()));
        }
    }

    /** The one line shown for a problem: our sentence, the server's numbers. */
    private String describe(ServerProblem problem, Object[] args) {
        return getString(messageOf(problem), args);
    }

    /** Package private for the harness: every case must map to a string that fits its arguments. */
    static int messageOf(ServerProblem problem) {
        return switch (problem) {
            case NOTHING_SHARED -> R.string.server_problem_nothing_shared;
            case NO_USERS -> R.string.server_problem_no_users;
            case USER_FOLDER_NOT_SHARED -> R.string.server_problem_user_folder_not_shared;
            case DATA_NOT_SET_UP -> R.string.server_problem_data_not_set_up;
            case DATA_CONNECT_FAILED -> R.string.server_problem_data_connect_failed;
            case DATA_TLS_FAILED_ACTIVE -> R.string.server_problem_data_tls_failed_active;
            case DATA_NO_CONNECTION -> R.string.server_problem_data_no_connection;
            case DATA_ACCEPT_FAILED -> R.string.server_problem_data_accept_failed;
            case DATA_TLS_FAILED_PASSIVE -> R.string.server_problem_data_tls_failed_passive;
            case DATA_SOCKET ->  R.string.server_problem_data_socket;
        };
    }

    /**
     * This receiver will check FTPServer.ACTION* messages and will update the button,
     * running_state, if the server is running and will also display at what url the
     * server is running.
     */
    BroadcastReceiver mFsActionsReceiver = new BroadcastReceiver() {
        @Override
        public void onReceive(Context context, Intent intent) {
            Cat.v("action received: " + intent.getAction());
            if (intent.getAction() == null) {
                return;
            }
            if (intent.getAction().equals(FsService.ACTION_PROBLEM_CHANGED)) {
                // Not a start failure, just a (hopefully solvable) problem the switch stays!
                updateServerProblemPref();
                return;
            }
            // remove all pending callbacks
            mHandler.removeCallbacksAndMessages(null);
            // Record the reason before repainting: run() calls stopSelf() before it
            // broadcasts, so ACTION_STOPPED lands a few milliseconds behind
            // ACTION_FAILEDTOSTART and repaints over it.
            if (intent.getAction().equals(FsService.ACTION_FAILEDTOSTART)) {
                failureSummary = summaryFor(intent);
            }
            // action will be ACTION_STARTED, ACTION_STOPPED or ACTION_FAILEDTOSTART
            updateRunningState();
            // Stopping the server clears its problems, so repaint that too
            updateServerProblemPref();
        }
    };

    /**
     * "Failed to start" on its own sends people looking for a bug in the app. Say which of the
     * three it was, above all mobile data, where the phone has a connection that plainly works
     * and no client can use it.
     */
    private static int summaryFor(Intent intent) {
        switch (intent.getIntExtra(FsService.EXTRA_FAILURE, FsService.FAILURE_NO_NETWORK)) {
            case FsService.FAILURE_MOBILE_ONLY:
                return R.string.running_summary_failed_mobile_only;
            case FsService.FAILURE_PORT:
                return R.string.running_summary_failed_port;
            default:
                return R.string.running_summary_failed_no_network;
        }
    }

    @SuppressWarnings({"unchecked"})
    protected <T extends Preference> T findPref(CharSequence key) {
        return (T) findPreference(key);
    }

}
