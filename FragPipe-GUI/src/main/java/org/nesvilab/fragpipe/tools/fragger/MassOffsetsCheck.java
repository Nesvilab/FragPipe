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

import static org.nesvilab.fragpipe.util.MassOffsetUtils.formatMass;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

/**
 * Checks the rows of the mass offset editor the way MSFragger reads them, given the rest of the search settings
 * ({@link Context}): errors (the offsets cannot be saved like this), warnings (saved, but something will not be
 * searched as intended, or the run will stop), and notes (how an offset will be searched). Blank rows are ignored.
 */
public final class MassOffsetsCheck {

    public static final String COL_MASS = "mass";
    public static final String COL_SITES = "sites";
    public static final String COL_DIAGNOSTIC = "diagnostic";
    public static final String COL_PEPTIDE = "peptide";
    public static final String COL_FRAGMENT = "fragment";
    public static final String COL_SEARCHED = "searched";

    /** The other search settings the offsets depend on */
    public static final class Context {
        public Map<Character, Double> fixedMods = Collections.emptyMap();
        public boolean localizeDeltaMass = true;
        public boolean openSearch;
        /** Defined extended amino acid names, or null to not check them */
        public Set<String> extendedAas;

        public static Context none() {
            return new Context();
        }
    }

    /** A problem or note about one cell, a whole row (column null), or the whole list (row -1) */
    public static final class Issue {
        public final int row;
        public final String column;
        public final Severity severity;
        public final String message;

        Issue(int row, String column, Severity severity, String message) {
            this.row = row;
            this.column = column;
            this.severity = severity;
            this.message = message;
        }

        @Override
        public String toString() {
            return String.format("%s row %d %s: %s", severity, row + 1, column, message);
        }
    }

    private final List<Issue> issues = new ArrayList<>();
    private final Map<Integer, List<Issue>> byRow = new HashMap<>();
    private final List<MassOffset> offsets = new ArrayList<>();
    /** Index in {@link #offsets} of each row's offset, or -1 */
    private final int[] offsetIndex;
    private final MassOffsetSearch search;

    private MassOffsetsCheck(List<MassOffsetRow> rows, boolean adjust, Context ctx) {
        offsetIndex = new int[rows.size()];
        Map<String, Integer> seen = new HashMap<>();
        boolean hasZero = false;
        for (int i = 0; i < rows.size(); i++) {
            offsetIndex[i] = -1;
            MassOffsetRow row = rows.get(i);
            if (row.isBlank()) {
                continue;
            }
            boolean ok = true;
            if (row.mass == null) {
                add(i, COL_MASS, Severity.ERROR, "Enter the mass of the offset (Da), or remove the row.");
                ok = false;
            } else if (Double.isNaN(row.mass) || Double.isInfinite(row.mass)) {
                add(i, COL_MASS, Severity.ERROR, "Not a mass.");
                ok = false;
            }
            for (OffsetSites.Problem p : OffsetSites.check(row.sites, ctx.extendedAas)) {
                add(i, COL_SITES, p.severity, p.message);
                if (p.severity == Severity.ERROR) {
                    ok = false;
                }
            }
            ok &= checkNumbers(i, COL_DIAGNOSTIC, row.diagnostic, true);
            ok &= checkNumbers(i, COL_PEPTIDE, row.peptide, false);
            ok &= checkNumbers(i, COL_FRAGMENT, row.fragment, false);
            if (!ok) {
                continue;
            }
            MassOffset o = row.toOffset();
            offsetIndex[i] = offsets.size();
            offsets.add(o);
            if (o.isZero()) {
                hasZero = true;
                if ((o.hasLabileIons() || !o.allowedResidues.isEmpty()) && !ctx.openSearch) {
                    add(i, null, Severity.INFO, "The zero offset's sites and ions are only used in open searches, where it "
                            + "carries every delta mass in the precursor window. This is not an open search, so it is searched without them.");
                }
            }
            String key = MassOffsetUtils.formatMass(o.mass) + "|" + o.allowedResidues;
            Integer previous = seen.putIfAbsent(key, i);
            if (previous != null) {
                add(i, COL_MASS, Severity.WARNING, "Same mass and sites as row " + (previous + 1) + ": the offset would be searched twice.");
            }
            if (o.hasSearchedFragmentRemainders() && !ctx.localizeDeltaMass) {
                add(i, COL_FRAGMENT, Severity.WARNING, "Fragment remainders other than 0 need 'Localize mass shift (LOS)' "
                        + "(Open search): FragPipe will not start the search until it is enabled.");
            }
        }
        search = MassOffsetSearch.of(offsets, adjust, ctx.fixedMods, ctx.openSearch);
        for (int i = 0; i < rows.size(); i++) {
            if (offsetIndex[i] < 0) {
                continue;
            }
            MassOffsetSearch.Row r = search.getRows().get(offsetIndex[i]);
            for (String note : r.notes) {
                add(i, COL_SEARCHED, Severity.INFO, note);
            }
        }
        if (!offsets.isEmpty() && !hasZero) {
            add(-1, null, Severity.INFO, "There is no zero offset (unmodified peptides): it is always searched, and is added on saving.");
        }
        String openSearchError = openSearchOffsetsError(ctx.openSearch, offsets);
        if (openSearchError != null) {
            add(-1, COL_MASS, Severity.ERROR, openSearchError);
        }
    }

    /**
     * Why an open precursor window cannot search these offsets, or null if it can: an open search takes only the zero
     * offset, which carries the observed delta mass (MSFragger refuses anything else).
     */
    public static String openSearchOffsetsError(boolean openSearch, List<MassOffset> offsets) {
        if (!openSearch) {
            return null;
        }
        List<String> nonZero = new ArrayList<>();
        for (MassOffset o : offsets) {
            if (!o.isZero()) {
                nonZero.add(formatMass(o.mass));
            }
        }
        if (nonZero.isEmpty()) {
            return null;
        }
        String masses = nonZero.size() <= 5 ? String.join(", ", nonZero)
                : String.join(", ", nonZero.subList(0, 5)) + " and " + (nonZero.size() - 5) + " more";
        return "The precursor mass window is an open search, which takes only the zero mass offset, but the mass offsets include "
                + masses + ". In an open search the zero offset carries the observed delta mass: give it the sites and ions of "
                + "the delta mass (e.g. 0 with sites STY and fragment remainders -18.01056, 79.96633). Search non-zero mass "
                + "offsets with a closed precursor window (within 3 Da or 3000 ppm).";
    }

    public static MassOffsetsCheck run(List<MassOffsetRow> rows, boolean adjust, Context ctx) {
        return new MassOffsetsCheck(rows, adjust, ctx);
    }

    private boolean checkNumbers(int row, String column, String text, boolean diagnostic) {
        if (text == null || text.trim().isEmpty()) {
            return true;
        }
        List<String> bad = MassOffsetUtils.invalidNumbers(text);
        if (!bad.isEmpty()) {
            add(row, column, Severity.ERROR, String.join(", ", bad) + (bad.size() == 1 ? " is" : " are")
                    + " not a number. Separate values with commas or spaces.");
            return false;
        }
        if (diagnostic) {
            for (double v : MassOffsetUtils.parseNumberList(text)) {
                if (v <= 0) {
                    add(row, column, Severity.ERROR, "Diagnostic ions are m/z values: " + formatMass(v) + " is not positive.");
                    return false;
                }
            }
        }
        return true;
    }

    private void add(int row, String column, Severity severity, String message) {
        Issue issue = new Issue(row, column, severity, message);
        issues.add(issue);
        byRow.computeIfAbsent(row, k -> new ArrayList<>()).add(issue);
    }

    public List<Issue> getIssues() {
        return issues;
    }

    /** Issues of one row (-1: of the whole list) */
    public List<Issue> getIssues(int row) {
        return byRow.getOrDefault(row, Collections.emptyList());
    }

    public long count(Severity severity) {
        return issues.stream().filter(i -> i.severity == severity).count();
    }

    public boolean hasErrors() {
        return count(Severity.ERROR) > 0;
    }

    /** The offsets of the rows without errors, in order */
    public List<MassOffset> getOffsets() {
        return offsets;
    }

    /** The search for {@link #getOffsets()} */
    public MassOffsetSearch getSearch() {
        return search;
    }

    /** How a row is searched, if it is adjusted for fixed modifications; null otherwise */
    public MassOffsetSearch.Row getSearchedRow(int row) {
        if (row < 0 || row >= offsetIndex.length || offsetIndex[row] < 0) {
            return null;
        }
        return search.getRows().get(offsetIndex[row]);
    }
}
