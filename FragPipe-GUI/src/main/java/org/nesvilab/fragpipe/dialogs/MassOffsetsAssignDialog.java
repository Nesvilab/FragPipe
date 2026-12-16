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

package org.nesvilab.fragpipe.dialogs;

import static org.nesvilab.fragpipe.dialogs.GlycanDefinitionsTablePanel.escape;

import java.awt.Component;
import java.awt.Dimension;
import java.awt.Font;
import java.awt.Window;
import java.awt.event.KeyEvent;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import java.util.function.Function;
import javax.swing.ButtonGroup;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JLabel;
import javax.swing.JMenuItem;
import javax.swing.JPanel;
import javax.swing.JPopupMenu;
import javax.swing.JRadioButton;
import javax.swing.JScrollPane;
import javax.swing.JTextArea;
import javax.swing.JTextField;
import javax.swing.KeyStroke;
import javax.swing.event.DocumentEvent;
import javax.swing.event.DocumentListener;
import net.miginfocom.layout.CC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetRow;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsFile;
import org.nesvilab.fragpipe.tools.fragger.OffsetSites;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.WorkArea;

/**
 * Two helpers of the mass offset editor: pasting masses (or rows copied from a spreadsheet) as new offsets, and
 * setting the sites and ions of the selected or all offsets at once. Both can set any of the sites and the three ion
 * lists, replacing, adding to, or clearing what the offsets have.
 */
public class MassOffsetsAssignDialog extends JDialog {

    /** The window's title when pasting: what the heading in it said, which it replaces. */
    static final String PASTE_TITLE = "Paste mass offsets";
    /** The window's title when setting sites and ions: the button's text, as a title in sentence case. */
    static final String ASSIGN_TITLE = "Set sites and ions";

    /** The digits a field's value has room for at the least: its placeholder, such as "e.g. STY or {N[^P][ST]}". */
    static final int VALUE_CHARS = 26;

    /** How a field of the offsets is changed */
    public enum Operation {
        REPLACE("Replace with"), ADD("Add"), CLEAR("Clear");

        final String label;

        Operation(String label) {
            this.label = label;
        }

        @Override
        public String toString() {
            return label;
        }
    }

    /** Sites that are often used, for the presets menu: label, sites */
    static final String[][] SITE_PRESETS = {
            {"Anywhere (any residue, or not localized)", ""},
            {"N-glycan sequon N-X-S/T (X not P)", "{N[^P][ST]}"},
            {"N-glycan sequons N-X-S/T/C (X not P)", "{N[^P][STC]}"},
            {"S, T (O-glycans)", "ST"},
            {"S, T, also unlocalized (O-glycans)", "ST-"},
            {"S, T, Y (phosphorylation)", "STY"},
            {"K (e.g. acylation, ubiquitination)", "K"},
            {"C (cysteine probes)", "C"},
            {"K and protein N-terminus", "K[^"},
            {"Any peptide N-terminus", "n^"},
            {"Any protein N-terminus", "[^"},
            {"Any peptide C-terminus", "c^"},
            {"T in an X-T-P-X-P motif (capture group)", "{[A-Z](T)P[A-Z]P}"},
            {"Any residue", "*"},
    };

    /** The change to one field */
    public static final class FieldChange {
        public boolean enabled;
        public Operation operation = Operation.REPLACE;
        public String value = "";
    }

    private final boolean paste;
    private final FieldEditor sites;
    private final FieldEditor diagnostic;
    private final FieldEditor peptide;
    private final FieldEditor fragment;
    private final JButton apply = new JButton();
    /** The problems with the fields: shown only while there are any ({@link #setText}). */
    private final JLabel problems = GlycanEditorUi.status("");
    // paste
    private final JTextArea pasteText = new JTextArea(9, 60);
    private final JLabel pastePreview = GlycanEditorUi.status("");
    private final JRadioButton addRows = new JRadioButton("Add to the table", true);
    private final JRadioButton replaceRows = new JRadioButton("Replace the table");
    private final JCheckBox skipExisting = new JCheckBox("Skip masses that are already in the table", true);
    private final Set<String> existingMasses;
    private List<MassOffset> pasted = new ArrayList<>();
    // assign
    private final JRadioButton selectedRows;
    private final JRadioButton allRows;
    private final JCheckBox keepZero = new JCheckBox("Leave the zero offset (unmodified peptides) unchanged", true);
    private boolean accepted;

    private MassOffsetsAssignDialog(Window owner, boolean paste, int nSelected, int nRows, Set<String> existingMasses, String initialText) {
        super(owner, paste ? PASTE_TITLE : ASSIGN_TITLE, ModalityType.APPLICATION_MODAL);
        this.paste = paste;
        this.existingMasses = existingMasses;
        sites = new FieldEditor("Sites", "e.g. STY or {N[^P][ST]}", true);
        diagnostic = new FieldEditor("Diagnostic ions (m/z)", "e.g. 204.08667, 366.13949", false);
        peptide = new FieldEditor("Peptide remainders (Da)", "e.g. 0, 203.07937", false);
        fragment = new FieldEditor("Fragment remainders (Da)", "e.g. 203.07937, or 0", false);
        selectedRows = new JRadioButton(String.format("The %d selected %s", nSelected, nSelected == 1 ? "row" : "rows"), nSelected > 0);
        allRows = new JRadioButton(String.format("All %d rows", nRows), nSelected == 0);
        selectedRows.setEnabled(nSelected > 0);
        init(initialText);
        update();
        pack();
        setLocationRelativeTo(owner);
    }

    /**
     * Ask for masses to add.
     * @param existing the masses already in the table (formatted with {@link MassOffsetUtils#formatMass})
     * @param initialText text to start with, e.g. the clipboard's
     * @return null if cancelled
     */
    static MassOffsetsAssignDialog paste(Component parent, Set<String> existing, String initialText) {
        MassOffsetsAssignDialog d = createPaste(parent, existing, initialText);
        d.setVisible(true);
        return d.accepted ? d : null;
    }

    /** Ask for sites and ions to set. @return null if cancelled */
    static MassOffsetsAssignDialog assign(Component parent, int nSelected, int nRows) {
        MassOffsetsAssignDialog d = createAssign(parent, nSelected, nRows);
        d.setVisible(true);
        return d.accepted ? d : null;
    }

    /** The paste dialog, not shown (for tests) */
    static MassOffsetsAssignDialog createPaste(Component parent, Set<String> existing, String initialText) {
        return new MassOffsetsAssignDialog(windowOf(parent), true, 0, 0, existing, initialText);
    }

    /** The assign dialog, not shown (for tests) */
    static MassOffsetsAssignDialog createAssign(Component parent, int nSelected, int nRows) {
        return new MassOffsetsAssignDialog(windowOf(parent), false, nSelected, nRows, new LinkedHashSet<>(), "");
    }

    private static Window windowOf(Component parent) {
        if (parent == null) {
            return null;
        }
        return parent instanceof Window ? (Window) parent : javax.swing.SwingUtilities.getWindowAncestor(parent);
    }

    /** For tests: the field editors' controls, by field: sites, diagnostic, peptide, fragment */
    void setField(int field, Operation op, String text) {
        FieldEditor f = new FieldEditor[]{sites, diagnostic, peptide, fragment}[field];
        f.enabled.setSelected(true);
        f.operation.setSelectedItem(op);
        f.value.setText(text);
        f.refresh();
        update();
    }

    void setAllRows(boolean all) {
        (all ? allRows : selectedRows).setSelected(true);
    }

    /**
     * One surface in the page insets (GUI-LAYOUT.md, section 1, Dialogs), the buttons at the right. Pasting: the
     * explanation and the help button, the text to paste, which takes the room the window gains, what it adds, how, and
     * the group of the fields to give the new offsets. Setting sites and ions, a small form that packs: the explanation,
     * the rows to change, and the fields, all in one label column.
     */
    private void init(String initialText) {
        setIconImages(ToolingUtils.loadIcon());
        final JButton help = GlycanEditorUi.helpButton("How to enter sites and ions", MassOffsetsEditorDialog.HELP_TITLE,
                MassOffsetsEditorDialog.HELP);
        final JPanel body;
        if (paste) {
            pasteText.setFont(new Font(Font.MONOSPACED, Font.PLAIN, pasteText.getFont().getSize()));
            pasteText.setLineWrap(true);
            pasteText.setText(initialText == null ? "" : initialText);
            pasteText.getDocument().addDocumentListener(onChange(this::update));
            ButtonGroup g = new ButtonGroup();
            g.add(addRows);
            g.add(replaceRows);
            addRows.setToolTipText("Add the new offsets at the end of the table");
            replaceRows.setToolTipText("Remove all rows of the table (except the zero offset, which is kept), then add the new offsets");
            skipExisting.addActionListener(e -> update());
            addRows.addActionListener(e -> update());
            replaceRows.addActionListener(e -> update());

            final FormGroup top = new FormGroup(1);
            top.span(MassOffsetsEditorDialog.noteAndButton(new Note("Paste or type masses (Da), e.g. a column copied from a "
                    + "spreadsheet. Rows of tab-separated columns, as in an offsets file, keep their sites and ions.",
                    "Paste or type masses (Da) separated by spaces, commas, semicolons, slashes, or line breaks,\n"
                            + "e.g. a column copied from a spreadsheet. Rows with tab-separated columns (mass, sites, diagnostic ions,\n"
                            + "peptide remainders, fragment remainders), as copied from a spreadsheet or an offsets file,\n"
                            + "keep their sites and ions."), help));
            final FormGroup bottom = new FormGroup(1);
            bottom.span(pastePreview);
            bottom.unrel().row(addRows, replaceRows, skipExisting);
            bottom.gapBefore(skipExisting, "para");
            bottom.para().span(new GroupHeader("Give the new offsets (optional)"));
            addFields(bottom);

            body = new JPanel(new MigLayout("insets 0, fill, wrap 1, hidemode 3",
                    "[grow, fill]", "[]rel[grow, fill]rel[]"));
            body.add(top);
            body.add(WorkArea.capScroll(new JScrollPane(pasteText)), new CC().grow().push());
            body.add(bottom);
        } else {
            ButtonGroup g = new ButtonGroup();
            g.add(selectedRows);
            g.add(allRows);
            keepZero.setToolTipText(SwingUtils.makeHtml("Sites and ions are rarely wanted on the zero offset: they would restrict or "
                    + "change how unmodified peptides (and, in open searches, all delta masses) are searched."));

            final FormGroup form = new FormGroup(1);
            form.span(MassOffsetsEditorDialog.noteAndButton(new Note("Check the fields to change. Sites and ion lists can "
                    + "replace what the offsets have, be added to it, or be cleared. Leave a field unchecked to keep each "
                    + "offset's own."), help));
            form.unrel().row("Change", selectedRows, allRows);
            form.row("", keepZero);
            form.unrel();
            addFields(form);
            body = form;
        }
        body.setOpaque(false);

        apply.setText(paste ? "Add offsets" : "Apply");
        apply.addActionListener(e -> {
            accepted = true;
            dispose();
        });
        JButton cancel = new JButton("Cancel");
        cancel.addActionListener(e -> dispose());
        final JPanel p = Dialogs.content(body, Dialogs.okCancel(apply, cancel));
        // the text to paste takes the room the window gains; the form to set sites and ions just packs
        setResizable(paste);
        setContentPane(paste ? Dialogs.resizable(p) : p);
        getRootPane().setDefaultButton(apply);
        p.registerKeyboardAction(e -> dispose(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0), JComponent.WHEN_IN_FOCUSED_WINDOW);
    }

    /**
     * The rows of the four fields, each check box in the label column of {@code g}, then the problems with them, a row
     * hidden while there are none, so that it leaves no gap above the buttons.
     */
    private void addFields(FormGroup g) {
        for (FieldEditor f : new FieldEditor[]{sites, diagnostic, peptide, fragment}) {
            f.addTo(g);
        }
        problems.setVisible(false);
        g.span(problems);
    }

    /**
     * Sets {@code label}'s text, shows it only while it has one, and where it changed, lays the dialog out again (it
     * can gain or lose lines): the form to set sites and ions packs again, and the paste dialog grows where its content
     * no longer fits it, as far as the work area lets it ({@link WorkArea#room}), so that the buttons stay in view; it
     * then cannot be made smaller than that.
     */
    private void setText(JLabel label, String html) {
        if (html.equals(label.getText())) {
            return;
        }
        label.setText(html);
        final boolean shown = !html.isEmpty();
        if (label.isVisible() != shown) {
            FormLayouts.setShown(label, shown);
        } else {
            FormLayouts.relayout(label);
        }
        if (!isDisplayable()) {
            return; // the constructor packs
        }
        if (!isResizable()) {
            pack();
            return;
        }
        final int short_ = getContentPane().getMinimumSize().height - getContentPane().getHeight();
        if (short_ > 0) {
            final Dimension room = WorkArea.room(this);
            final int height = room == null ? getHeight() + short_ : Math.min(getHeight() + short_, Math.max(getHeight(), room.height));
            if (height > getHeight()) {
                setSize(getWidth(), height);
                if (isMinimumSizeSet() && getMinimumSize().height < height) {
                    setMinimumSize(new Dimension(getMinimumSize().width, height)); // the content no smaller than it needs
                }
                validate();
            }
        }
    }

    static DocumentListener onChange(Runnable r) {
        return new DocumentListener() {
            @Override
            public void insertUpdate(DocumentEvent e) {
                r.run();
            }

            @Override
            public void removeUpdate(DocumentEvent e) {
                r.run();
            }

            @Override
            public void changedUpdate(DocumentEvent e) {
                r.run();
            }
        };
    }

    private void update() {
        List<String> errors = new ArrayList<>();
        for (FieldEditor f : new FieldEditor[]{sites, diagnostic, peptide, fragment}) {
            String error = f.error();
            if (error != null) {
                errors.add(f.title + ": " + error);
            }
        }
        boolean ok = errors.isEmpty();
        if (paste) {
            MassOffsetsFile.ReadResult r = MassOffsetsFile.parse(pasteText.getText(), false);
            List<MassOffset> found = new ArrayList<>();
            int skipped = 0;
            Set<String> seen = new LinkedHashSet<>();
            for (MassOffset o : r.offsets) {
                String mass = MassOffsetUtils.formatMass(o.mass);
                if (!seen.add(mass + "|" + o.allowedResidues)
                        || (skipExisting.isSelected() && !replaceRows.isSelected() && existingMasses.contains(mass))) {
                    skipped++;
                    continue;
                }
                found.add(o);
            }
            pasted = found;
            StringBuilder sb = new StringBuilder();
            if (pasteText.getText().trim().isEmpty()) {
                sb.append("Nothing pasted yet.");
            } else {
                sb.append(found.size()).append(found.size() == 1 ? " offset" : " offsets").append(" to add");
                if (skipped > 0) {
                    sb.append(", ").append(skipped).append(" skipped (already in the table, or repeated)");
                }
                sb.append('.');
                if (!r.problems.isEmpty()) {
                    sb.append("<br/><span style='color:#C62828'>").append(r.problems.size()).append(r.problems.size() == 1 ? " problem" : " problems")
                            .append(" (not added):</span> ").append(escape(String.join(" ", r.problems.subList(0, Math.min(4, r.problems.size())))))
                            .append(r.problems.size() > 4 ? " ..." : "");
                }
            }
            setText(pastePreview, SwingUtils.makeHtml(sb.toString()));
            ok &= !found.isEmpty();
        }
        setText(problems, errors.isEmpty() ? "" : SwingUtils.makeHtml("<span style='color:#C62828'>" + escape(String.join("\n", errors)) + "</span>"));
        apply.setEnabled(ok);
    }

    public boolean isReplaceTable() {
        return paste && replaceRows.isSelected();
    }

    public boolean isAllRows() {
        return allRows.isSelected();
    }

    public boolean isKeepZero() {
        return keepZero.isSelected();
    }

    /** The pasted offsets, with the field changes applied */
    public List<MassOffsetRow> getPastedRows() {
        List<MassOffsetRow> rows = new ArrayList<>();
        for (MassOffset o : pasted) {
            MassOffsetRow row = MassOffsetRow.of(o);
            applyTo(row);
            rows.add(row);
        }
        return rows;
    }

    /** Apply the checked field changes to the row */
    public void applyTo(MassOffsetRow row) {
        row.sites = sites.apply(row.sites, s -> String.join("", unique(OffsetSites.tokenize(s))));
        row.diagnostic = diagnostic.apply(row.diagnostic, MassOffsetsAssignDialog::uniqueNumbers);
        row.peptide = peptide.apply(row.peptide, MassOffsetsAssignDialog::uniqueNumbers);
        row.fragment = fragment.apply(row.fragment, MassOffsetsAssignDialog::uniqueNumbers);
    }

    /** True if any field is checked */
    public boolean changesAnything() {
        return sites.enabled.isSelected() || diagnostic.enabled.isSelected() || peptide.enabled.isSelected() || fragment.enabled.isSelected();
    }

    private static Set<String> unique(List<OffsetSites.Token> tokens) {
        Set<String> out = new LinkedHashSet<>();
        tokens.forEach(t -> out.add(t.text));
        return out;
    }

    private static String uniqueNumbers(String list) {
        double[] values = MassOffsetUtils.parseNumberList(list);
        if (values == null) {
            return list;
        }
        Set<String> out = new LinkedHashSet<>();
        for (double v : values) {
            out.add(MassOffsetUtils.formatMass(v));
        }
        return String.join(", ", out);
    }

    /** A checkbox, operation, and value for one field */
    private final class FieldEditor {
        final String title;
        final boolean isSites;
        final JCheckBox enabled;
        final JComboBox<Operation> operation = new JComboBox<>(Operation.values());
        final JTextField value = new JTextField(28);
        final JButton presets = new JButton("Presets");

        FieldEditor(String title, String example, boolean isSites) {
            this.title = title;
            this.isSites = isSites;
            enabled = new JCheckBox(title);
            value.putClientProperty("JTextField.placeholderText", example);
            // a list of sites or masses: room for its placeholder, then as wide as the row
            FieldWidth.setChars(FieldWidth.set(value, FieldWidth.FILL), VALUE_CHARS);
            value.setToolTipText(SwingUtils.makeHtml(isSites ? MassOffsetsEditorDialog.TOOLTIP_SITES : example));
            enabled.addActionListener(e -> {
                refresh();
                update();
            });
            operation.addActionListener(e -> {
                refresh();
                update();
            });
            value.getDocument().addDocumentListener(onChange(() -> {
                if (!value.getText().isEmpty() && !enabled.isSelected()) {
                    enabled.setSelected(true);
                    refresh();
                }
                update();
            }));
            presets.setToolTipText("Choose common sites");
            presets.addActionListener(e -> {
                JPopupMenu menu = new JPopupMenu();
                for (String[] preset : SITE_PRESETS) {
                    JMenuItem item = new JMenuItem(preset[0] + (preset[1].isEmpty() ? "" : "   " + preset[1]));
                    item.addActionListener(ev -> {
                        enabled.setSelected(true);
                        operation.setSelectedItem(Operation.REPLACE);
                        value.setText(preset[1]);
                        refresh();
                        update();
                    });
                    menu.add(item);
                }
                menu.show(presets, 0, presets.getHeight());
            });
            refresh();
        }

        /** A row of {@code g}: the check box in the label column, then the operation, the value and, for sites, Presets. */
        void addTo(FormGroup g) {
            if (isSites) {
                g.row(FormGroup.label(enabled), operation, value, presets);
            } else {
                g.row(FormGroup.label(enabled), operation, value);
            }
        }

        void refresh() {
            boolean on = enabled.isSelected();
            operation.setEnabled(on);
            boolean needsValue = operation.getSelectedItem() != Operation.CLEAR;
            value.setEnabled(on && needsValue);
            presets.setEnabled(true);
        }

        /** The problem with the value, or null */
        String error() {
            if (!enabled.isSelected() || operation.getSelectedItem() == Operation.CLEAR) {
                return null;
            }
            if (isSites) {
                return OffsetSites.check(value.getText(), null).stream().filter(pr -> pr.severity == Severity.ERROR)
                        .map(pr -> pr.message).findFirst().orElse(null);
            }
            List<String> bad = MassOffsetUtils.invalidNumbers(value.getText());
            return bad.isEmpty() ? null : String.join(", ", bad) + (bad.size() == 1 ? " is" : " are") + " not a number.";
        }

        String apply(String current, Function<String, String> normalize) {
            if (!enabled.isSelected()) {
                return current;
            }
            String v = isSites ? OffsetSites.clean(value.getText()) : value.getText().trim();
            switch ((Operation) operation.getSelectedItem()) {
                case CLEAR:
                    return "";
                case ADD:
                    if (current.trim().isEmpty()) {
                        return normalize.apply(v);
                    }
                    return normalize.apply(isSites ? current + v : current + ", " + v);
                default:
                    return normalize.apply(v);
            }
        }
    }
}
