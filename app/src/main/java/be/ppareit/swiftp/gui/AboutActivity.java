// SPDX-License-Identifier: GPL-3.0-or-later

package be.ppareit.swiftp.gui;


import android.os.Build;
import android.os.Bundle;
import androidx.appcompat.app.AppCompatActivity;

import com.google.android.material.appbar.AppBarLayout;

import android.view.View;
import android.widget.TextView;

import be.ppareit.swiftp.BuildConfig;
import be.ppareit.swiftp.R;
import be.ppareit.swiftp.utils.Tv;

/**
 * Created by ppareit on 5/02/17.
 */

public class AboutActivity extends AppCompatActivity {


    @Override
    protected void onCreate(Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);

        setContentView(R.layout.about_layout);

        AppToolbar.install(this);

        TextView packageNameText = (TextView) findViewById(R.id.about_package_name);
        packageNameText.setText(BuildConfig.APPLICATION_ID + " (" + BuildConfig.FLAVOR + ")");

        TextView versionInfoText = (TextView) findViewById(R.id.about_version_info);
        versionInfoText.setText(BuildConfig.VERSION_NAME + " - " + BuildConfig.VERSION_CODE + " (" + Build.VERSION.RELEASE + "-" + Build.VERSION.SDK_INT + ")");

        // A TV has no browser or mail, so its addresses are there to be read
        if (Tv.isTv(this)) {
            showAsText(findViewById(R.id.about_url));
            showAsText(findViewById(R.id.about_license_url));
            TextView feedbackText = findViewById(R.id.about_feedback_text);
            feedbackText.setText(getString(R.string.about_feedback_text,
                    getString(R.string.feedback_address)));
            findViewById(R.id.about_feedback).setVisibility(View.VISIBLE);
            // The banner only collapses on touch, a remote cannot scroll past it
            AppBarLayout appBar = findViewById(R.id.app_bar);
            appBar.setExpanded(false, false);
        }
    }

    private static void showAsText(TextView link) {
        link.setAutoLinkMask(0);
        link.setText(link.getText().toString());
        link.setMovementMethod(null);
        link.setFocusable(false);
    }
}
