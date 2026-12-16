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


import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Vector;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.table.DefaultTableModel;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;
import org.nesvilab.utils.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import umich.ms.glyco.GlycanMod;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;

public class GlycoModsTableModel extends DefaultTableModel {
    private static final Logger log = LoggerFactory.getLogger(GlycoModsTableModel.class);

    private static final long serialVersionUID = 1L;
    private Class<?>[] classes;
    private String[] colNames;
    private boolean [] canEdit;

    private static final int COL_ENABLED = 0;
    private static final int COL_NAME = 1;
    private static final int COL_MASS = 2;
    private static final int COL_SITES = 3;
    private static final int COL_VARIABLE = 4;
    private static final int COL_MAX_OCCURS = 5;

    /**
     *
     * @param colNames  Names of columns.
     * @param classes  Types of columns.
     * @param canEdit  Which columns are editable.
     * @param data  Can be null.
     */
    public GlycoModsTableModel(String[] colNames, Class<?> [] classes, boolean [] canEdit, Object[][] data) {
        super(data, colNames);
        this.colNames = colNames;
        this.canEdit = canEdit;
        this.classes = classes;
    }

    public Class<?> getColumnClass(int columnIndex) {
        return classes [columnIndex];
    }

    public boolean isCellEditable(int rowIndex, int columnIndex) {
        return canEdit [columnIndex];
    }

    @Override
    public void setValueAt(Object aValue, int row, int column) {
        super.setValueAt(aValue, row, column);
        // enabling a mod with max occurrences of 0 would have no effect, so default it to 1; the MBG table
        // (MBGchooseResiduesDialog) has no max occurrences column
        if (column == COL_ENABLED && Boolean.TRUE.equals(aValue) && getColumnCount() > COL_MAX_OCCURS
                && getValueAt(row, COL_NAME) != null) {
            Object maxOccurs = getValueAt(row, COL_MAX_OCCURS);
            if (maxOccurs == null || (Integer) maxOccurs == 0) {
                super.setValueAt(1, row, COL_MAX_OCCURS);
            }
        }
    }

    public List<GlycanMod> getModifications(GlycoMassLoader glycoLoader) {
        ArrayList<GlycanMod> list = new ArrayList<>();
        for (Vector<?> row : dataVector) {
            if (row != null && row.size() > 2 && row.get(COL_ENABLED) != null && row.get(COL_NAME) != null) {
                String name = (String) row.get(COL_NAME);
                String[] sites = ((String) row.get(COL_SITES)).trim().split(",");
                Boolean enabled = (Boolean) row.get(COL_ENABLED);
                Boolean isVar = (Boolean) row.get(COL_VARIABLE);
                int maxOccurrences = -1;
                if (row.size() > COL_MAX_OCCURS && row.get(COL_MASS) != null) {
                    Object maxOccursCol = row.get(COL_MAX_OCCURS);
                    if (maxOccursCol != null) {
                        maxOccurrences = (Integer) row.get(COL_MAX_OCCURS);
                    } else {
                        maxOccurrences = 0;
                    }
                }

                if (!StringUtils.isNullOrWhitespace(name)) {
                    // match name to definitions database
                    GlycanMod mod = glycoLoader.glycanMods.get(name);
                    mod.isEnabled = enabled;
                    mod.isVariable = isVar;
                    mod.maxAllowed = maxOccurrences;
                    List<GlycanResidue> requiredRes = new ArrayList<>();
                    for (String resStr : sites) {
                        if (!StringUtils.isNullOrWhitespace(resStr)) {
                            GlycanResidue res = GlycanParser.findResidueName(resStr, glycoLoader.glycanResidues);
                            if (res != null) {
                                requiredRes.add(res);
                            } else {
                                log.error(String.format("Required glycan residue %s in glycan mod %s could not be parsed! Make sure it is the name of a glycan residue in the residues table.", resStr, name));
                            }
                        }
                    }
                    mod.requiredRes = requiredRes;
                    list.add(mod);
                }
            }
        }
        return list;
    }

    /**
     * The user-editable settings of each mod (enabled, sites, variable, max occurrences), keyed by mod name, for restoring
     * in a later table with {@link #applyModSettings(String)}. One mod per line, tab-separated: the mod definitions file
     * is tab-delimited, so names and sites cannot contain either separator.
     */
    public String getModSettings() {
        List<String> lines = new ArrayList<>();
        for (int row = 0; row < getRowCount(); row++) {
            if (getValueAt(row, COL_NAME) != null) {
                lines.add(Stream.of(getValueAt(row, COL_NAME), getValueAt(row, COL_ENABLED), getValueAt(row, COL_SITES),
                                getValueAt(row, COL_VARIABLE), getValueAt(row, COL_MAX_OCCURS))
                        .map(v -> Objects.toString(v, "")).collect(Collectors.joining("\t")));
            }
        }
        return String.join("\n", lines);
    }

    /**
     * Apply settings from {@link #getModSettings()} to the rows of mods with the same name. Mods without saved settings
     * keep their current values, and saved settings for mods no longer in the table are ignored.
     * @throws NumberFormatException if a saved max occurrences is not an integer
     */
    public void applyModSettings(String settings) {
        Map<String, String[]> settingsByName = new HashMap<>();
        for (String line : settings.split("\n")) {
            String[] fields = line.split("\t", -1);
            if (fields.length == 5) {
                settingsByName.put(fields[0], fields);
            }
        }
        for (int row = 0; row < getRowCount(); row++) {
            String[] fields = settingsByName.get((String) getValueAt(row, COL_NAME));
            if (fields != null) {
                Integer maxOccurs = fields[4].isEmpty() ? null : Integer.valueOf(fields[4]);
                // super: restore max occurrences as saved, without the defaulting done when enabling a mod
                super.setValueAt(Boolean.parseBoolean(fields[1]), row, COL_ENABLED);
                super.setValueAt(fields[2], row, COL_SITES);
                super.setValueAt(Boolean.parseBoolean(fields[3]), row, COL_VARIABLE);
                super.setValueAt(maxOccurs, row, COL_MAX_OCCURS);
            }
        }
    }

    public String getMBGresidues() {
        ArrayList<String> residues = new ArrayList<>();
        for (Vector<?> row : dataVector) {
            if ((Boolean) row.get(COL_ENABLED)) {
                residues.add(row.get(COL_NAME) + "(1)");
            }
        }
        return StringUtils.join(residues, ",");
    }
}