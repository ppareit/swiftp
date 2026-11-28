// SPDX-License-Identifier: GPL-3.0-or-later

package be.ppareit.swiftp.gui;

import android.os.Bundle;
import androidx.appcompat.app.AppCompatActivity;

import be.ppareit.swiftp.R;

public class ManageUsersActivity extends AppCompatActivity {

    @Override
    protected void onCreate(Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);
        setContentView(R.layout.manage_users_layout);
        AppToolbar.install(this);
        setTitle(R.string.manage_users_title);
        getSupportFragmentManager().beginTransaction()
                .replace(R.id.manage_users_activity_fragment, UserListFragment.newInstance())
                .commit();
    }
}
