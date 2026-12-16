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

package org.nesvilab.fragpipe.api;

import org.junit.Assert;
import org.junit.Test;

/**
 * Glycan mods table settings remembered between glycan database loads, and what ticking a row's Enabled box does in
 * the glycan modifications table (six columns) and in the MBG table of Pick residues (three columns).
 */
public class GlycoModsTableModelTest {

    private static GlycoModsTableModel createModel(Object[][] data) {
        return new GlycoModsTableModel(
                new String[]{"Enabled", "Name", "Mass", "Site(s)", "is variable?", "Max occurrences"},
                new Class<?>[]{Boolean.class, String.class, Float.class, String.class, Boolean.class, Integer.class},
                new boolean[]{true, false, false, true, true, true},
                data);
    }

    /** The table of MBGchooseResiduesDialog: Enabled, Name and Mass, with no max occurrences column. */
    private static GlycoModsTableModel createMbgModel() {
        return new GlycoModsTableModel(
                new String[]{"Enabled", "Name", "Mass"},
                new Class<?>[]{Boolean.class, String.class, Float.class},
                new boolean[]{true, false, false},
                new Object[][]{
                        {true, "HexNAc", 203.079f},
                        {false, "Hex", 162.053f},
                        {false, "Na", 21.982f},
                });
    }

    @Test
    public void enablingAModDefaultsMaxOccurrencesToOne() {
        GlycoModsTableModel model = createModel(new Object[][]{
                {false, "Phospho", 79.966f, "Hex", false, 0},
                {false, "Sulfo", 79.957f, "HexNAc", false, null},
                {false, "NH4", 17.027f, "", false, 3},
                {false, null, null, null, null, null},
        });
        for (int row = 0; row < model.getRowCount(); row++) {
            model.setValueAt(true, row, 0);
        }
        Assert.assertEquals("0 becomes 1", 1, model.getValueAt(0, 5));
        Assert.assertEquals("empty becomes 1", 1, model.getValueAt(1, 5));
        Assert.assertEquals("a count above 0 stays", 3, model.getValueAt(2, 5));
        Assert.assertEquals(true, model.getValueAt(3, 0));
        Assert.assertNull("a row without a mod gets no max occurrences", model.getValueAt(3, 5));

        // unticking, and setting max occurrences back to 0 while ticked, leave it as set
        model.setValueAt(false, 0, 0);
        Assert.assertEquals(1, model.getValueAt(0, 5));
        model.setValueAt(0, 2, 5);
        Assert.assertEquals(0, model.getValueAt(2, 5));
    }

    @Test
    public void tickingARowOfTheMbgTable() {
        GlycoModsTableModel model = createMbgModel();
        model.setValueAt(true, 2, 0);
        Assert.assertEquals(true, model.getValueAt(2, 0));
        Assert.assertEquals(3, model.getColumnCount());
        Assert.assertEquals("HexNAc(1),Na(1)", model.getMBGresidues());
        model.setValueAt(false, 0, 0);
        Assert.assertEquals("Na(1)", model.getMBGresidues());
    }

    private static Object[][] defaultData() {
        return new Object[][]{
                {false, "Phospho", 79.966f, "Hex", false, 0},
                {false, "Sulfo", 79.957f, "HexNAc", false, 0},
                {false, "NH4", 17.027f, "", false, 0},
                {false, null, null, null, null, null},
        };
    }

    @Test
    public void savedSettingsRestoredByModName() {
        GlycoModsTableModel saved = createModel(defaultData());
        saved.setValueAt(true, 0, 0);
        saved.setValueAt("Hex,HexNAc", 0, 3);
        saved.setValueAt(true, 0, 4);
        saved.setValueAt(3, 0, 5);
        saved.setValueAt(true, 2, 0);
        saved.setValueAt(0, 2, 5);  // enabled with max occurrences explicitly set back to 0

        // the mod definitions changed since: Sulfo removed, Na added, and rows reordered
        GlycoModsTableModel restored = createModel(new Object[][]{
                {false, "NH4", 17.027f, "", false, 0},
                {false, "Na", 21.982f, "", false, 0},
                {false, "Phospho", 79.966f, "Hex", false, 0},
                {false, null, null, null, null, null},
        });
        restored.applyModSettings(saved.getModSettings());

        Assert.assertEquals(true, restored.getValueAt(0, 0));
        Assert.assertEquals("", restored.getValueAt(0, 3));
        Assert.assertEquals(0, restored.getValueAt(0, 5));
        Assert.assertEquals(false, restored.getValueAt(1, 0));
        Assert.assertEquals(0, restored.getValueAt(1, 5));
        Assert.assertEquals(true, restored.getValueAt(2, 0));
        Assert.assertEquals("Hex,HexNAc", restored.getValueAt(2, 3));
        Assert.assertEquals(true, restored.getValueAt(2, 4));
        Assert.assertEquals(3, restored.getValueAt(2, 5));
        Assert.assertNull(restored.getValueAt(3, 1));
        Assert.assertNull(restored.getValueAt(3, 5));
    }

    @Test
    public void emptySettingsLeaveDefaults() {
        GlycoModsTableModel restored = createModel(defaultData());
        restored.applyModSettings("");
        Assert.assertEquals(createModel(defaultData()).getModSettings(), restored.getModSettings());
    }
}
