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

import java.util.Objects;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

/**
 * One row of the mass offset editor, as typed: the ion lists are kept as text, so a value being typed is never
 * rejected, and are checked by {@link MassOffsetsCheck}.
 */
public final class MassOffsetRow {

    /** null if not entered */
    public Double mass;
    public String sites = "";
    public String diagnostic = "";
    public String peptide = "";
    public String fragment = "";

    public MassOffsetRow() {
    }

    public MassOffsetRow(Double mass, String sites, String diagnostic, String peptide, String fragment) {
        this.mass = mass;
        this.sites = sites == null ? "" : sites;
        this.diagnostic = diagnostic == null ? "" : diagnostic;
        this.peptide = peptide == null ? "" : peptide;
        this.fragment = fragment == null ? "" : fragment;
    }

    public static MassOffsetRow of(MassOffset o) {
        return new MassOffsetRow(Double.valueOf(MassOffsetUtils.formatMass(o.mass)), o.allowedResidues,
                MassOffsetUtils.formatList(o.diagnosticIons), MassOffsetUtils.formatList(o.peptideRemainderIons),
                MassOffsetUtils.formatList(o.fragmentRemainderIons));
    }

    public MassOffsetRow copy() {
        return new MassOffsetRow(mass, sites, diagnostic, peptide, fragment);
    }

    public boolean isBlank() {
        return mass == null && sites.trim().isEmpty() && diagnostic.trim().isEmpty() && peptide.trim().isEmpty() && fragment.trim().isEmpty();
    }

    public boolean isZero() {
        return mass != null && Math.abs(mass) < 0.00001;
    }

    /** True if any ion list is filled in */
    public boolean hasIons() {
        return !diagnostic.trim().isEmpty() || !peptide.trim().isEmpty() || !fragment.trim().isEmpty();
    }

    /** The offset, or null if the row has no mass or an ion list that is not numbers */
    public MassOffset toOffset() {
        if (mass == null) {
            return null;
        }
        double[] d = MassOffsetUtils.parseNumberList(diagnostic);
        double[] p = MassOffsetUtils.parseNumberList(peptide);
        double[] f = MassOffsetUtils.parseNumberList(fragment);
        if (d == null || p == null || f == null) {
            return null;
        }
        return new MassOffset(mass, OffsetSites.clean(sites), d, p, f);
    }

    @Override
    public boolean equals(Object o) {
        if (!(o instanceof MassOffsetRow)) {
            return false;
        }
        MassOffsetRow r = (MassOffsetRow) o;
        return Objects.equals(mass, r.mass) && sites.equals(r.sites) && diagnostic.equals(r.diagnostic) && peptide.equals(r.peptide)
                && fragment.equals(r.fragment);
    }

    @Override
    public int hashCode() {
        return Objects.hash(mass, sites, diagnostic, peptide, fragment);
    }
}
