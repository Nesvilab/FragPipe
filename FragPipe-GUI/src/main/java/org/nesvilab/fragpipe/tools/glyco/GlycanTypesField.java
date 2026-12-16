/*
 * This file is part of FragPipe.
 *
 * FragPipe is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * FragPipe is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with FragPipe. If not, see <https://www.gnu.org/licenses/>.
 */

package org.nesvilab.fragpipe.tools.glyco;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import javax.swing.JLabel;
import javax.swing.UIManager;
import org.nesvilab.fragpipe.dialogs.GlycanEditorUi;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypes.GlycanType;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.StringRepresentable;

/**
 * Holds the Glyco tab's glycan types ({@link GlycanTypes}) and says in a few words which are set: the default ones, or
 * how many custom ones. It is the control the types are saved from and loaded into in workflows, under
 * {@value #NAME}; an empty value is the default types.
 */
public class GlycanTypesField extends JLabel implements StringRepresentable {

    /** The workflow key. */
    public static final String NAME = "glyco.glycan_types";

    private String value = "";

    public GlycanTypesField() {
        setName(NAME);
        refresh();
    }

    /** The value as saved: empty for the default types, else the types in their compact form. */
    public String getValue() {
        return value;
    }

    /** Set the types from a compact value; the default types, written out or not, are saved as an empty value. */
    public void setValue(String newValue) {
        value = GlycanTypes.isDefault(newValue) ? "" : newValue.trim();
        refresh();
    }

    public boolean isDefault() {
        return value.isEmpty();
    }

    /** The types, as written: the defaults when none are set. Empty if the value cannot be read. */
    public List<GlycanType> getTypes() {
        try {
            return value.isEmpty() ? GlycanTypes.defaults() : GlycanTypes.parse(value);
        } catch (IllegalArgumentException ex) {
            return new ArrayList<>();
        }
    }

    /**
     * What GlycoReporter and FragViz are given as {@code --glycan-types}: null for the default types.
     *
     * @throws IllegalArgumentException the types have errors
     */
    public String toArgument() {
        return GlycanTypes.toArgument(value);
    }

    @Override
    public String asString() {
        return value;
    }

    @Override
    public void fromString(String s) {
        setValue(s);
    }

    private void refresh() {
        String error = null;
        try {
            GlycanTypes.toArgument(value);
        } catch (IllegalArgumentException ex) {
            error = ex.getMessage();
        }
        final List<GlycanType> types = getTypes();
        final String text;
        if (value.isEmpty()) {
            text = types.size() + " default glycan types";
            setForeground(FragPipeTheme.secondaryForeground(GlycanEditorUi.HINT_COLOR));
        } else if (error != null) {
            text = "Custom glycan types have errors";
            setForeground(GlycanEditorUi.ERROR_COLOR);
        } else {
            text = types.size() + " custom glycan " + (types.size() == 1 ? "type" : "types");
            setForeground(UIManager.getColor("Label.foreground"));
        }
        setToolTipText(tooltip(types, error));
        if (!Objects.equals(text, getText())) {
            setText(text);
            if (getParent() != null) {
                FormLayouts.relayout(this);
            }
        }
    }

    private String tooltip(List<GlycanType> types, String error) {
        StringBuilder sb = new StringBuilder("<html><b>").append(value.isEmpty() ? "Default glycan types" : "Custom glycan types")
                .append("</b>, used by GlycoReporter and FragViz.<br>A glycan takes the first type it matches:");
        if (error != null) {
            sb.append("<br><br><span style='color:#C62828'><b>Error:</b> ").append(escape(error)).append("</span>");
        }
        sb.append("<br>");
        for (int i = 0; i < types.size(); i++) {
            final String meaning = GlycanTypes.describe(types.get(i));
            sb.append("<br>").append(i + 1).append(". <b>").append(escape(types.get(i).name)).append("</b>")
                    .append(meaning == null ? "" : ": " + escape(meaning));
        }
        return sb.append("<br><br>Click Edit Glycan Types to change them.</html>").toString();
    }

    private static String escape(String s) {
        return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
    }
}
