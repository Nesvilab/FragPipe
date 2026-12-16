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

package org.nesvilab.fragpipe.tools.fragger;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.UIManager;
import javax.swing.event.ChangeEvent;
import javax.swing.event.ChangeListener;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.dialogs.GlycanEditorUi;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.StringRepresentable;

/**
 * Holds the MSFragger tab's mass offsets, as entered, and shows a summary of them. It is the control the offsets are
 * saved from and loaded into in workflows, as a detailed mass offset list. There is always a zero offset.
 */
public class MassOffsetsField extends JPanel implements StringRepresentable {

    private List<MassOffset> offsets = new ArrayList<>();
    private final JLabel summary = GlycanEditorUi.hint("");
    private final List<ChangeListener> listeners = new ArrayList<>();

    public MassOffsetsField() {
        super(new MigLayout("fillx, insets 0", "[grow]"));
        summary.setForeground(UIManager.getColor("Label.foreground"));
        summary.setFont(UIManager.getFont("Label.font"));
        add(summary, new CC().growX().minWidth("0"));
        setOffsets(new ArrayList<>());
    }

    /** Copies of the offsets */
    public List<MassOffset> getOffsets() {
        List<MassOffset> copy = new ArrayList<>();
        offsets.forEach(o -> copy.add(o.copy()));
        return copy;
    }

    /** Set the offsets (a zero offset is added if there is none) */
    public void setOffsets(List<MassOffset> newOffsets) {
        List<MassOffset> list = new ArrayList<>();
        newOffsets.forEach(o -> list.add(o.copy()));
        if (list.stream().noneMatch(MassOffset::isZero)) {
            list.add(0, new MassOffset(0));
        }
        offsets = list;
        ChangeEvent e = new ChangeEvent(this);
        for (ChangeListener l : new ArrayList<>(listeners)) {
            l.stateChanged(e);
        }
    }

    public void addChangeListener(ChangeListener l) {
        listeners.add(l);
    }

    /** The summary text, HTML. It can take one line or two, so a new text lays the page out again. */
    public void setSummary(String html) {
        if (Objects.equals(html, summary.getText())) {
            return;
        }
        summary.setText(html);
        FormLayouts.relayout(summary);
    }

    @Override
    public String asString() {
        return MassOffsetUtils.toListString(offsets);
    }

    @Override
    public void fromString(String s) {
        setOffsets(MassOffsetUtils.parseList(s));
    }
}
