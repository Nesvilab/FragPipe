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

import java.awt.Color;
import java.awt.Font;
import java.awt.Window;
import java.awt.event.KeyEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.EnumMap;
import java.util.List;
import java.util.Map;
import javax.swing.BorderFactory;
import javax.swing.ButtonGroup;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JRadioButton;
import javax.swing.JScrollPane;
import javax.swing.JTextArea;
import javax.swing.KeyStroke;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseWriter;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseWriter.Format;
import org.nesvilab.fragpipe.tools.glyco.GlycanDatabaseWriter.Options;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.WorkArea;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import umich.ms.glyco.Glycan;

/**
 * Options for saving the loaded glycan database: the file format, the columns of a table, and whether to save the
 * glycans as loaded (with generated combinations and modifications) or the database's own glycans. Shows a preview
 * of the file. The choices are remembered for the next save.
 */
public class GlycanDatabaseSaveDialog extends JDialog {

    private static final Logger log = LoggerFactory.getLogger(GlycanDatabaseSaveDialog.class);
    private static final String PROP_PREFIX = "glycoloader.save.";
    private static final int PREVIEW_LINES = 8;
    /** The window's title. */
    static final String TITLE = "Save glycan database";
    /** The title of the window the help button opens ({@link #HELP}). */
    static final String HELP_TITLE = "Save glycan database help";

    private final List<Glycan> loaded;
    private final List<Glycan> original;
    private final Map<String, String> glyTouCanIds;
    private final Map<Format, JRadioButton> formatRadios = new EnumMap<>(Format.class);
    /** The selected format's description, which follows the format: one line or two. */
    private final JLabel formatDescription = GlycanEditorUi.status("");
    private final JCheckBox checkComposition = new JCheckBox("Composition", true);
    private final JCheckBox checkMass = new JCheckBox("Monoisotopic mass", true);
    private final JCheckBox checkElemental = new JCheckBox("Elemental composition", false);
    private final JCheckBox checkGlyTouCan = new JCheckBox("GlyTouCan ID", true);
    private final JRadioButton radioLoaded;
    private final JRadioButton radioOriginal;
    private final JLabel glyTouCanHint = GlycanEditorUi.status("");
    private final JTextArea preview = new JTextArea(PREVIEW_LINES + 2, 60);
    private boolean accepted;

    /**
     * @param loaded the glycans as loaded (after combinations, modifications, and mass filtering)
     * @param original the glycans read from the database file, before combinations and modifications
     */
    public GlycanDatabaseSaveDialog(Window owner, List<Glycan> loaded, List<Glycan> original, Map<String, String> glyTouCanIds) {
        super(owner, TITLE, ModalityType.APPLICATION_MODAL);
        this.loaded = loaded;
        this.original = original.isEmpty() ? loaded : original;
        this.glyTouCanIds = glyTouCanIds;
        radioLoaded = new JRadioButton(String.format("All %d glycans as loaded", loaded.size()), true);
        radioOriginal = new JRadioButton(String.format("Only the %d glycans in the database file", this.original.size()));
        init();
        loadSettings();
        update();
        packForEveryFormat();
        setLocationRelativeTo(owner);
    }

    /** True if the user chose to save */
    public boolean isAccepted() {
        return accepted;
    }

    public Options getOptions() {
        Options o = new Options();
        for (Map.Entry<Format, JRadioButton> e : formatRadios.entrySet()) {
            if (e.getValue().isSelected()) {
                o.format = e.getKey();
            }
        }
        o.mass = checkMass.isSelected();
        o.elementalComposition = checkElemental.isSelected();
        o.glyTouCanId = checkGlyTouCan.isSelected() && checkGlyTouCan.isEnabled();
        return o;
    }

    /** The glycans to save */
    public List<Glycan> getGlycans() {
        return radioOriginal.isSelected() ? original : loaded;
    }

    /**
     * One form in the page insets (GUI-LAYOUT.md, section 1, Dialogs), with one label column: File format, its four
     * radio buttons and the selected format's description, with the help button at the right of the first; Columns
     * and the GlyTouCan line; Glycans; then the preview, under its label, capped to the work area, which takes the room
     * the window gains; and Save... and Cancel at the right. Focus starts on the help button, as before.
     */
    private void init() {
        setIconImages(ToolingUtils.loadIcon());
        final JButton help = GlycanEditorUi.helpButton("About the file formats", HELP_TITLE, HELP);

        ButtonGroup formats = new ButtonGroup();
        for (Format f : Format.values()) {
            JRadioButton r = new JRadioButton(f.label);
            r.setToolTipText(f.description);
            r.addActionListener(e -> update());
            formats.add(r);
            formatRadios.put(f, r);
        }
        formatRadios.get(Format.TSV).setSelected(true);

        checkComposition.setEnabled(false);
        checkComposition.setToolTipText("Always saved, e.g. HexNAc(2)Hex(5)");
        checkMass.setToolTipText("Monoisotopic mass of the glycan (Da), from the current glycan definitions");
        checkElemental.setToolTipText("Chemical formula of the glycan, e.g. C34H56N2O26 (empty if a residue in it has no elemental composition defined)");
        if (glyTouCanIds.isEmpty()) {
            checkGlyTouCan.setEnabled(false);
            checkGlyTouCan.setToolTipText(SwingUtils.makeHtml("The loaded database has no GlyTouCan IDs. IDs are kept when loading a table "
                    + "with a GlyTouCan ID column (e.g. one saved from FragPipe with this column)."));
        } else {
            checkGlyTouCan.setToolTipText(SwingUtils.makeHtml("GlyTouCan accession of the glycan, from the GlyTouCan ID column of the loaded "
                    + "database. Glycans generated by combinations or modifications have none."));
        }
        for (JCheckBox c : new JCheckBox[]{checkMass, checkElemental, checkGlyTouCan}) {
            c.addActionListener(e -> update());
        }

        ButtonGroup which = new ButtonGroup();
        which.add(radioLoaded);
        which.add(radioOriginal);
        radioLoaded.setToolTipText("The glycans currently loaded into the glyco tools, including those generated by glycan combinations "
                + "and modifications, after mass filtering");
        radioOriginal.setToolTipText("The glycans as read from the database file, before combinations, modifications, and mass filtering");
        radioLoaded.addActionListener(e -> update());
        radioOriginal.addActionListener(e -> update());
        if (original.size() == loaded.size() && original.equals(loaded)) {
            radioOriginal.setEnabled(false);
            radioOriginal.setToolTipText("No combinations, modifications, or mass filter were applied: the loaded glycans are the database's glycans");
        }

        preview.setEditable(false);
        preview.setFont(new Font(Font.MONOSPACED, Font.PLAIN, preview.getFont().getSize()));
        preview.setBackground(new Color(0xF7F7F7));
        preview.setBorder(BorderFactory.createEmptyBorder(4, 6, 4, 6));

        final FormGroup form = new FormGroup(1);
        form.row("File format", formatRadios.get(Format.values()[0]), help);
        form.gapBefore(help, "para:push");
        for (int i = 1; i < Format.values().length; i++) {
            form.row("", formatRadios.get(Format.values()[i]));
        }
        form.row("", formatDescription);
        form.unrel().row("Columns", FormLayouts.grid(4, checkComposition, checkMass, checkElemental, checkGlyTouCan));
        form.row("", glyTouCanHint);
        form.unrel().row("Glycans", radioLoaded);
        form.row("", radioOriginal);
        form.unrel().span(new JLabel("Preview"), false);
        form.spanToBottom(WorkArea.capScroll(new JScrollPane(preview))); // gives up lines where the screen is short

        JButton save = new JButton("Save...");
        save.setToolTipText("Choose the file to save to");
        save.addActionListener(e -> {
            accepted = true;
            saveSettings();
            dispose();
        });
        JButton cancel = new JButton("Cancel");
        cancel.addActionListener(e -> dispose());
        final JPanel content = Dialogs.resizable(Dialogs.content(form, save, cancel));

        setContentPane(content);
        getRootPane().setDefaultButton(save);
        content.registerKeyboardAction(e -> dispose(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0), JComponent.WHEN_IN_FOCUSED_WINDOW);
        // focus starts on the help button, as when it sat alone in the top row, not on the first format at its left
        addWindowListener(new WindowAdapter() {
            @Override
            public void windowOpened(WindowEvent e) {
                help.requestFocusInWindow();
            }
        });
    }

    /**
     * Packs the window with room for the format description that takes the most lines, so that choosing another format
     * never makes the form taller than its window: the preview takes the room a shorter description leaves. Then shows
     * the description of the selected format again.
     */
    private void packForEveryFormat() {
        final String selected = formatDescription.getText();
        String tallest = selected;
        int height = formatDescription.getPreferredSize().height;
        for (Format f : Format.values()) {
            formatDescription.setText(SwingUtils.makeHtml(f.description));
            final int h = formatDescription.getPreferredSize().height;
            if (h > height) {
                height = h;
                tallest = formatDescription.getText();
            }
        }
        formatDescription.setText(tallest);
        pack();
        formatDescription.setText(selected);
        FormLayouts.relayout(formatDescription);
    }

    private void update() {
        Options o = getOptions();
        setText(formatDescription, SwingUtils.makeHtml(o.format.description));
        for (JCheckBox c : new JCheckBox[]{checkMass, checkElemental}) {
            c.setEnabled(o.format.isTable());
        }
        checkGlyTouCan.setEnabled(o.format.isTable() && !glyTouCanIds.isEmpty());
        List<Glycan> glycans = getGlycans();
        long withId = glycans.stream().filter(g -> glyTouCanIds.containsKey(g.name)).count();
        setText(glyTouCanHint, SwingUtils.makeHtml(glyTouCanIds.isEmpty()
                ? "GlyTouCan IDs are only available when the loaded database file has a GlyTouCan ID column."
                : String.format("%d of the %d glycans to save have a GlyTouCan ID from the loaded database file.", withId, glycans.size())));
        List<String> lines = GlycanDatabaseWriter.lines(glycans.subList(0, Math.min(glycans.size(), PREVIEW_LINES)), glyTouCanIds, o);
        List<String> shown = o.format == Format.TSV ? alignColumns(lines) : new ArrayList<>(lines);
        int total = glycans.size() + (o.format.isTable() ? 1 : 0);
        if (total > shown.size()) {
            shown.add(String.format("... (%d lines in all)", total));
        }
        preview.setText(String.join("\n", shown));
        preview.setCaretPosition(0);
    }

    /**
     * Sets {@code label}'s text, and where it changed lays the form out again, as the new text may take another number
     * of lines: the preview gives up or takes the room.
     */
    private static void setText(JLabel label, String html) {
        if (html.equals(label.getText())) {
            return;
        }
        label.setText(html);
        FormLayouts.relayout(label);
    }

    /** Tab-separated lines with their columns padded to line up, as a spreadsheet would show them */
    private static List<String> alignColumns(List<String> lines) {
        List<String[]> rows = new ArrayList<>();
        int[] widths = new int[0];
        for (String line : lines) {
            String[] fields = line.split("\t", -1);
            rows.add(fields);
            if (fields.length > widths.length) {
                widths = Arrays.copyOf(widths, fields.length);
            }
            for (int i = 0; i < fields.length; i++) {
                widths[i] = Math.max(widths[i], fields[i].length());
            }
        }
        List<String> aligned = new ArrayList<>();
        for (String[] fields : rows) {
            StringBuilder sb = new StringBuilder();
            for (int i = 0; i < fields.length; i++) {
                sb.append(i < fields.length - 1 ? String.format("%-" + (widths[i] + 3) + "s", fields[i]) : fields[i]);
            }
            aligned.add(sb.toString());
        }
        return aligned;
    }

    private void loadSettings() {
        String format = get("format");
        if (format != null) {
            try {
                formatRadios.get(Format.valueOf(format)).setSelected(true);
            } catch (IllegalArgumentException ex) {
                log.debug("Ignoring saved glycan database format {}", format);
            }
        }
        checkMass.setSelected(!"false".equals(get("mass")));
        checkElemental.setSelected("true".equals(get("elemental-composition")));
        checkGlyTouCan.setSelected(!"false".equals(get("glytoucan-id")));
        if ("true".equals(get("original")) && radioOriginal.isEnabled()) {
            radioOriginal.setSelected(true);
        }
    }

    private void saveSettings() {
        Options o = getOptions();
        set("format", o.format.name());
        set("mass", String.valueOf(checkMass.isSelected()));
        set("elemental-composition", String.valueOf(checkElemental.isSelected()));
        set("glytoucan-id", String.valueOf(checkGlyTouCan.isSelected()));
        set("original", String.valueOf(radioOriginal.isSelected()));
    }

    /** Remembered settings live in FragPipe's runtime cache, which may not exist (e.g. in tests) */
    private static String get(String key) {
        try {
            return Fragpipe.propsVarGet(PROP_PREFIX + key);
        } catch (IllegalStateException ex) {
            return null;
        }
    }

    private static void set(String key, String value) {
        try {
            Fragpipe.propsVarSet(PROP_PREFIX + key, value);
        } catch (IllegalStateException ex) {
            log.debug("Could not remember glycan database save setting {}", key);
        }
    }

    private static final String HELP = "<h2>Saving a glycan database</h2>"
            + "<p>Saves the glycan database currently loaded on the Glyco tab to a file.</p>"
            + "<h3>Formats</h3>"
            + "<ul>"
            + "<li><b>Table (.tsv or .csv)</b>: a header row and one glycan per row, with the columns you choose. "
            + "It opens in spreadsheet programs and can be loaded back into FragPipe as a custom glycan database, "
            + "GlyTouCan IDs included.</li>"
            + "<li><b>Composition list (.glyc)</b>: one composition per line, e.g. <code>HexNAc(2)Hex(5)</code>, like the "
            + "built-in databases.</li>"
            + "<li><b>Byonic (.txt)</b>: each composition followed by its mass, e.g. <code>HexNAc(2)Hex(5) % 1216.4229</code>.</li>"
            + "</ul>"
            + "<h3>Columns</h3>"
            + "<p><b>Monoisotopic mass</b> and <b>Elemental composition</b> are computed from the current glycan definitions. "
            + "<b>GlyTouCan ID</b>s come from the loaded database file: when it is a table with a GlyTouCan ID column (any column "
            + "whose header contains \"GlyTouCan\"), each glycan keeps its ID. Glycans generated by combinations or modifications "
            + "have none.</p>"
            + "<h3>Glycans</h3>"
            + "<p>The loaded glycans include any generated by the glycan combination and modification options chosen when "
            + "loading, after mass filtering. Choose the database file's glycans to save it as it was read.</p>";
}
