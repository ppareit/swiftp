/*
Copyright 2026 Pieter Pareit

This file is part of SwiFTP.

SwiFTP is free software: you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

SwiFTP is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with SwiFTP.  If not, see <http://www.gnu.org/licenses/>.
*/
package be.ppareit.swiftp.gui

import android.content.Context
import android.graphics.Rect
import android.util.AttributeSet

import androidx.appcompat.widget.AppCompatEditText

/**
 * An edit field that a remote finds as the row it sits in.
 *
 * Focus search measures an EditText by its cursor, not by its bounds. The cursor of a short
 * name sits at the far left, so moving down with a D-pad picked the full width field below it
 * and skipped the name. A narrow field at the end of a labelled row was skipped both ways, the
 * full width fields above and below it were nearer. Reporting the field as wide as its row
 * makes each of them a stop in the order they are read.
 */
class FieldEditText @JvmOverloads constructor(
    context: Context,
    attrs: AttributeSet? = null,
    defStyleAttr: Int = androidx.appcompat.R.attr.editTextStyle,
) : AppCompatEditText(context, attrs, defStyleAttr) {

    override fun getFocusedRect(r: Rect) {
        getDrawingRect(r)
        val row = parent as? android.view.View ?: return
        r.left = scrollX - left
        r.right = r.left + row.width
    }
}
