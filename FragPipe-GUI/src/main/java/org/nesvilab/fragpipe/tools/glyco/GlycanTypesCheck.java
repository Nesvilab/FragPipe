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
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.function.Predicate;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypes.Requirement;
import org.nesvilab.fragpipe.tools.glyco.GlycanTypes.GlycanType;

/**
 * Checks a table of glycan types ({@link GlycanTypes}) the way GlycoReporter reads them. Blank rows are ignored: they
 * are not saved.
 * <ul>
 *   <li>{@link Severity#ERROR}: the types cannot be used like this (a missing or reserved name, a name used twice,
 *   sites or requirements that cannot be read).</li>
 *   <li>{@link Severity#WARNING}: usable, but probably not what was meant (a name the glycan definitions do not
 *   define, a type that no glycan can reach because a type above it takes them all).</li>
 *   <li>{@link Severity#INFO}: worth knowing.</li>
 * </ul>
 */
public final class GlycanTypesCheck {

    // column keys, shared with the editor's table model
    public static final String COL_NAME = "name";
    public static final String COL_SITES = "sites";
    public static final String COL_REQUIREMENTS = "requirements";

    /** A problem or note about one cell (or a whole row, if {@link #column} is null) */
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
            return String.format(Locale.ROOT, "%s row %d %s: %s", severity, row + 1, column, message);
        }
    }

    private final List<GlycanType> types;
    private final Predicate<String> isDefined;
    private final List<Issue> issues = new ArrayList<>();
    /** The parsed sites and requirements of each row whose both are valid; null for the other rows */
    private final String[] sites;
    private final List<List<Requirement>> requirements = new ArrayList<>();

    private GlycanTypesCheck(List<GlycanType> types, Predicate<String> isDefined) {
        this.types = types;
        this.isDefined = isDefined;
        this.sites = new String[types.size()];
    }

    /**
     * @param isDefined whether a residue or modification name (or alternate name) is in the glycan definitions; null
     *     to skip that check
     */
    public static GlycanTypesCheck run(List<GlycanType> types, Predicate<String> isDefined) {
        GlycanTypesCheck check = new GlycanTypesCheck(types, isDefined);
        check.checkRows();
        check.checkNames();
        check.checkReachable();
        // most severe first, so errors that block saving are listed before warnings and notes
        check.issues.sort((a, b) -> a.severity != b.severity ? a.severity.compareTo(b.severity) : Integer.compare(a.row, b.row));
        return check;
    }

    public List<Issue> getIssues() {
        return Collections.unmodifiableList(issues);
    }

    public List<Issue> getIssues(int row) {
        return issues.stream().filter(i -> i.row == row).collect(Collectors.toList());
    }

    public long count(Severity severity) {
        return issues.stream().filter(i -> i.severity == severity).count();
    }

    public boolean hasErrors() {
        return count(Severity.ERROR) > 0;
    }

    private void add(int row, String column, Severity severity, String message) {
        issues.add(new Issue(row, column, severity, message));
    }

    private void checkRows() {
        for (int row = 0; row < types.size(); row++) {
            final GlycanType t = types.get(row);
            requirements.add(null);
            if (t.isBlank()) {
                continue;
            }
            final String nameError = GlycanTypes.nameError(t.name);
            if (nameError != null) {
                add(row, COL_NAME, Severity.ERROR, nameError);
            }
            String rowSites = null;
            try {
                rowSites = GlycanTypes.parseSites(t.sites);
                for (char c : rowSites.toCharArray()) {
                    if (GlycanTypes.AMINO_ACIDS.indexOf(c) < 0) {
                        add(row, COL_SITES, Severity.WARNING, c + " is not one of the 20 standard amino acids: "
                                + "no glycan will be attached to it.");
                    }
                }
            } catch (IllegalArgumentException ex) {
                add(row, COL_SITES, Severity.ERROR, ex.getMessage());
            }
            List<Requirement> rowRequirements = null;
            try {
                rowRequirements = GlycanTypes.parseRequirements(t.requirements);
                checkRequirements(row, rowRequirements);
            } catch (IllegalArgumentException ex) {
                add(row, COL_REQUIREMENTS, Severity.ERROR, ex.getMessage());
            }
            if (rowSites != null && rowRequirements != null) {
                sites[row] = rowSites;
                requirements.set(row, rowRequirements);
            }
        }
    }

    private void checkRequirements(int row, List<Requirement> list) {
        Map<String, String> seen = new HashMap<>();
        Set<String> twice = new LinkedHashSet<>();
        Set<String> undefined = new LinkedHashSet<>();
        boolean other = false;
        for (Requirement r : list) {
            if (r.isOther()) {
                if (other) {
                    twice.add(GlycanTypes.OTHER);
                }
                other = true;
            }
            for (String name : r.residues) {
                if (seen.putIfAbsent(name.toLowerCase(Locale.ROOT), name) != null) {
                    twice.add(name);
                }
                if (isDefined != null && !isDefined.test(name)) {
                    undefined.add(name);
                }
            }
        }
        if (!undefined.isEmpty()) {
            add(row, COL_REQUIREMENTS, Severity.WARNING, String.join(", ", undefined)
                    + (undefined.size() == 1 ? " is not a residue or modification" : " are not residues or modifications")
                    + " of the glycan definitions (Edit Glycan Definitions): no glycan has any, so "
                    + (undefined.size() == 1 ? "it counts" : "they count") + " 0.");
        }
        if (!twice.isEmpty()) {
            add(row, COL_REQUIREMENTS, Severity.WARNING, String.join(", ", twice)
                    + (twice.size() == 1 ? " is" : " are") + " in more than one requirement: a glycan must meet all of "
                    + "them. Was one meant to be another name?");
        }
    }

    /** Names must be unique, ignoring case: reports would merge two types of one name */
    private void checkNames() {
        Map<String, Integer> first = new HashMap<>();
        for (int row = 0; row < types.size(); row++) {
            final String name = types.get(row).name.trim();
            if (types.get(row).isBlank() || name.isEmpty()) {
                continue;
            }
            final Integer earlier = first.putIfAbsent(name.toLowerCase(Locale.ROOT), row);
            if (earlier != null) {
                add(row, COL_NAME, Severity.ERROR, "The name " + name + " is used in row " + (earlier + 1)
                        + " already: each glycan type needs a name of its own.");
            }
        }
    }

    /** A type below a type without requirements, on the same residues or fewer, is never reached */
    private void checkReachable() {
        for (int row = 0; row < types.size(); row++) {
            if (sites[row] == null) {
                continue;
            }
            for (int above = 0; above < row; above++) {
                if (sites[above] != null && requirements.get(above).isEmpty() && covers(sites[above], sites[row])) {
                    add(row, null, Severity.WARNING, "No glycan gets this type: " + describeRow(above)
                            + " comes first and takes every glycan on " + GlycanTypes.describeSites(sites[row])
                            + ". Move this type above it to use it.");
                    break;
                }
            }
        }
    }

    /** Whether every glycan on {@code inner} is also on {@code outer} (empty: any residue) */
    private static boolean covers(String outer, String inner) {
        if (outer.isEmpty()) {
            return true;
        }
        return !inner.isEmpty() && inner.chars().allMatch(c -> outer.indexOf(c) >= 0);
    }

    private String describeRow(int row) {
        final String name = types.get(row).name.trim();
        return "row " + (row + 1) + (name.isEmpty() ? "" : " (" + name + ")");
    }
}
