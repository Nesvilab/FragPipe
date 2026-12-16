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

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.GlycoModsTable;
import org.nesvilab.fragpipe.api.GlycoModsTableModel;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;
import org.nesvilab.utils.swing.*;
import org.nesvilab.utils.swing.renderers.TableCellDoubleRenderer;
import umich.ms.glyco.GlycanMod;
import umich.ms.glyco.GlycanResidue;

import javax.swing.*;
import java.awt.*;
import java.awt.event.KeyEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.util.ArrayList;
import java.util.List;

/**
 * "Pick residues" of the MBG card on the Glyco tab ({@code MBGPanel}): the glycan residues and modifications, each with
 * a check box, of which MBG matches those checked.
 */
public class MBGchooseResiduesDialog extends javax.swing.JDialog  {
    /** The window's title. */
    static final String TITLE = "Choose MBG residues";
    /**
     * The most rows the table shows before it scrolls, where the screen has the room; on a smaller screen it gives up
     * rows so that the window fits the work area ({@link WorkArea#capScroll}).
     */
    static final int VISIBLE_ROWS = 14;
    private final Frame parent;
    private int dialogResult = JOptionPane.CLOSED_OPTION;

    public GlycoModsTable tableGlycoMods;
    private final GlycoMassLoader glycoLoader;
    private static final String[] TABLE_MODS_COL_NAMES = {"Enabled", "Name", "Mass"};
    public static final String TAB_PREFIX = "mbg.";
    private static final ArrayList<String> DEFAULT_ENABLED_RESIDUES;
    private final String initialResidues;

    static {
        DEFAULT_ENABLED_RESIDUES = new ArrayList<>();
        DEFAULT_ENABLED_RESIDUES.add("HexNAc");
        DEFAULT_ENABLED_RESIDUES.add("Hex");
        DEFAULT_ENABLED_RESIDUES.add("Fuc");
    }


    public MBGchooseResiduesDialog(Frame parent, GlycoMassLoader loader, String currentResidues) {
        super(parent);
        this.parent = parent;
        this.glycoLoader = loader;
        this.initialResidues = currentResidues;
        init();
        postInit();
    }

    private void postInit() {
        this.setDefaultCloseOperation(DISPOSE_ON_CLOSE);
        // packed first, so that it opens centred on its owner
        pack();
        this.setLocationRelativeTo(parent);
    }

    /**
     * One surface in the page insets (GUI-LAYOUT.md, section 1, Dialogs): the table, up to {@value #VISIBLE_ROWS} rows
     * before it scrolls, which takes the room the window gains, then OK and Cancel at the right, in the platform's
     * order.
     */
    private void init() {
        JScrollPane scroll = createScrollChooseResidues();

        JButton buttonOK = new JButton("OK");
        JButton buttonCancel = new JButton("Cancel");
        JPanel p = Dialogs.resizable(Dialogs.content(scroll, Dialogs.okCancel(buttonOK, buttonCancel)));
        this.setContentPane(p);

        setModal(true);
        setModalityType(Dialog.ModalityType.APPLICATION_MODAL);
        setTitle(TITLE);
        setIconImages(ToolingUtils.loadIcon());
        getRootPane().setDefaultButton(buttonOK);

        buttonOK.addActionListener(e -> onOK());
        buttonCancel.addActionListener(e -> onCancel());
        // call onCancel() when cross is clicked
        setDefaultCloseOperation(DO_NOTHING_ON_CLOSE);
        addWindowListener(new WindowAdapter() {
            public void windowClosing(WindowEvent e) {
                onCancel();
            }
        });
        // call onCancel() on ESCAPE
        p.registerKeyboardAction(e -> onCancel(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0),
                JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT);
    }

    private void onOK() {
        dialogResult = JOptionPane.OK_OPTION;
        dispose();
    }

    private void onCancel() {
        dialogResult = JOptionPane.CANCEL_OPTION;
        dispose();
    }

    public int getDialogResult() {
        return dialogResult;
    }

    /** The table in its scroll pane, capped to the work area: each column as wide as its widest cell. */
    private JScrollPane createScrollChooseResidues() {
        tableGlycoMods = createTableMBGresidues();
        // the Enabled column's least and most width, then every column as wide as its widest cell: set at once, not on a
        // later event, which would take the width of the other columns from them
        TabMsfragger.setJTableColSize(tableGlycoMods, 0, 20, 150, 50);
        Dialogs.visibleRows(tableGlycoMods, Math.min(tableGlycoMods.getRowCount(), VISIBLE_ROWS));
        return WorkArea.capScroll(new JScrollPane(tableGlycoMods, JScrollPane.VERTICAL_SCROLLBAR_AS_NEEDED,
                JScrollPane.HORIZONTAL_SCROLLBAR_AS_NEEDED));
    }

    private GlycoModsTable createTableMBGresidues() {
        List<GlycanMod> residuesAndMods = getResiduesAndMods();
        Object[][] data = convertGlycoModsToData(residuesAndMods);
        GlycoModsTableModel m = new GlycoModsTableModel(
                TABLE_MODS_COL_NAMES,
                new Class<?>[]{Boolean.class, String.class, Float.class},
                new boolean[]{true, false, false},
                data);
        final GlycoModsTable t = new GlycoModsTable(m, TABLE_MODS_COL_NAMES, MBGchooseResiduesDialog::convertGlycoModsToData);
        Fragpipe.rename(t, "table.mbg-residues", TAB_PREFIX);

        t.setToolTipText("Check the box(es) at left for each residue/mod to include in MBG");
        t.setDefaultRenderer(Float.class, new TableCellDoubleRenderer());

        return t;
    }

    private static Object[][] convertGlycoModsToData(List<GlycanMod> mods) {
        Object[][] data = new Object[mods.size()][TABLE_MODS_COL_NAMES.length];
        for (int i = 0; i < data.length; i++) {
            data[i][0] = false;
            for (int j = 1; j < TABLE_MODS_COL_NAMES.length; j++) {
                data[i][j] = null;
            }
        }

        for (int i = 0; i < mods.size(); i++) {
            GlycanMod m = mods.get(i);
            data[i][0] = m.isEnabled;
            data[i][1] = m.name;
            data[i][2] = m.mass;
        }
        return data;
    }

    /**
     * Convert GlycanResidues to GlycanMods to have access to the "enabled" attribute for specifying which residues/mods
     * to use for MBG. Creates new objects so as not to mess with the residue/mod definitions.
     * @return list of GlycanMods
     */
    private List<GlycanMod> getResiduesAndMods() {
        ArrayList<GlycanMod> residuesAndMods = new ArrayList<>();
        // initialize previously entered residue(s) if present
        ArrayList<String> initialResList = new ArrayList<>();
        if (!initialResidues.isEmpty()) {
            // the field holds "Name(1)", as getMBGresidues writes it and the built-in workflows store it; bare names
            // match too
            for (String residue : initialResidues.split("[\\s,;/]+")) {
                initialResList.add(residue.endsWith("(1)") ? residue.substring(0, residue.length() - 3) : residue);
            }
        }

        for (GlycanResidue residue: glycoLoader.glycanResidueDefinitions) {
            GlycanMod newResidue = new GlycanMod(residue);
            if (initialResidues.isEmpty()) {
                // use defaults if the param is not set
                if (DEFAULT_ENABLED_RESIDUES.contains(newResidue.name)) {
                    newResidue.isEnabled = true;
                }
            } else {
                // use previous setting
                if (initialResList.contains(newResidue.name)) {
                    newResidue.isEnabled = true;
                }
            }
            residuesAndMods.add(newResidue);
        }
        for (GlycanMod mod: glycoLoader.glycanModDefinitions) {
            GlycanMod newMod = new GlycanMod(mod);
            if (!initialResidues.isEmpty()) {
                if (initialResList.contains(newMod.name)) {
                    newMod.isEnabled = true;
                }
            }
            residuesAndMods.add(newMod);
        }
        return residuesAndMods;
    }
}
