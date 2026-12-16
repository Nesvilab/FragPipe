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
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Reads the mass offset settings of workflows and MSFragger parameter files from before the detailed mass offset
 * list became the only way to enter offsets: a list of masses ({@code mass_offsets}) with global sites
 * ({@code restrict_deltamass_to}), a labile search mode, and global diagnostic, peptide remainder, and fragment
 * remainder ion lists, or a detailed offset list with a labile search mode. They are converted to the detailed
 * offsets MSFragger searched with those settings, so that the search does not change:
 * <ul>
 *   <li>the global sites and ions go to each non-zero offset, and to the zero offset in an open search (where it
 *   covers every delta mass);</li>
 *   <li>what MSFragger ignored is dropped: ions when the labile mode was off, sites when it was off without
 *   localizing the delta mass, and everything in a closed search without offsets;</li>
 *   <li>the N-glycan mode's default sequon, {N[^P][ST]}, becomes the sites unless a sequon was given;</li>
 *   <li>in a labile mode, MSFragger searched peptide remainders as Y ions only with Y in the fragment ion series, so
 *   without Y they are dropped (MSFragger now searches Y ions for every offset with peptide remainders). With the
 *   labile mode off, it switched to partial labile and searched them, so they are kept;</li>
 *   <li>in a labile mode, offsets without any ions get a fragment remainder of 0, which marks them labile.</li>
 * </ul>
 * The masses are taken as entered (not adjusted for fixed modifications) unless no offset would be adjusted.
 * <p>Parameter files with only {@code mass_offsets_detailed} (as FragPipe writes them now) are read as they are.
 */
public final class LegacyMassOffsets {

    private static final Logger log = LoggerFactory.getLogger(LegacyMassOffsets.class);
    /** The MSFragger tab's "adjust offsets for fixed mods" checkbox (component name, without the tab prefix) */
    public static final String PROP_ADJUST = "misc.fragger.adjust-offsets-for-fixed-mods";
    public static final String WORKFLOW_KEY_ADJUST = "msfragger." + PROP_ADJUST;
    public static final String NGLYCAN_SEQUON = "{N[^P][ST]}";

    /**
     * Settings that only workflows and parameter files from earlier versions describe offsets with. MSFragger
     * 4.5-rc22 deprecates them (it converts them with a warning); FragPipe writes none of them.
     */
    public static final List<String> LEGACY_PROPS = java.util.Collections.unmodifiableList(Arrays.asList(
            MsfraggerParams.PROP_mass_offsets, MsfraggerParams.PROP_use_detailed_offsets, MsfraggerParams.PROP_labile_search_mode,
            MsfraggerParams.PROP_restrict_deltamass_to, MsfraggerParams.PROP_diagnostic_fragments, MsfraggerParams.PROP_Y_type_masses,
            MsfraggerParams.PROP_remainder_masses));

    private LegacyMassOffsets() {
    }

    /** The old settings, with values as saved in a workflow or a params file */
    public static final class Settings {
        public boolean detailed;
        public String massOffsets = "0";
        public String detailedOffsets = "";
        public String restrictDeltamassTo = "all";
        public String labileMode = "off";
        public String diagnosticFragments = "";
        public String yTypeMasses = "";
        public String remainderMasses = "";
        public String fragmentIonSeries = "b,y";
        public boolean localizeDeltaMass;
        public boolean openSearch;
    }

    public static final class Result {
        public final List<MassOffset> offsets;

        Result(List<MassOffset> offsets) {
            this.offsets = offsets;
        }
    }

    /** The detailed offsets searched with the old settings (see the class description) */
    public static Result convert(Settings s) {
        String mode = s.labileMode == null ? "off" : s.labileMode.trim().split("\\s+")[0].toLowerCase();
        // "standard" is what very old workflows called the off mode
        boolean labile = !mode.isEmpty() && !mode.equals("off") && !mode.equals("standard");
        boolean nglycan = mode.equals("nglycan");
        List<MassOffset> offsets = new ArrayList<>();
        // whether MSFragger searched the peptide remainders as Y ions
        boolean yIons = !labile || hasY(s.fragmentIonSeries);

        if (s.detailed) {
            for (MassOffset o : MassOffsetUtils.parseList(s.detailedOffsets)) {
                if (!yIons) {
                    o.peptideRemainderIons = new double[0];
                }
                if (labile && !o.isZero() && !o.hasLabileIons()) {
                    o.fragmentRemainderIons = new double[]{0};
                }
                offsets.add(o);
            }
        } else {
            double[] masses = MassOffsetUtils.parseNumberList(s.massOffsets);
            if (masses == null) {
                log.warn("Ignoring mass offsets that are not numbers: {}", s.massOffsets);
                masses = new double[0];
            }
            String sites = s.restrictDeltamassTo == null || s.restrictDeltamassTo.trim().equalsIgnoreCase("all") ? "" : s.restrictDeltamassTo.trim();
            if (!labile && !s.localizeDeltaMass) {
                sites = "";
            }
            if (nglycan && !OffsetSites.hasSequon(sites)) {
                sites = NGLYCAN_SEQUON;
            }
            double[] d = labile ? list(s.diagnosticFragments) : new double[0];
            double[] p = labile && yIons ? list(s.yTypeMasses) : new double[0];
            double[] f = labile ? list(s.remainderMasses) : new double[0];
            if (labile && d.length == 0 && p.length == 0 && f.length == 0) {
                f = new double[]{0};
            }
            boolean hasNonZero = false;
            for (double m : masses) {
                if (Math.abs(m) >= 0.00001) {
                    hasNonZero = true;
                }
            }
            if (!hasNonZero && !s.openSearch) {
                // a closed search: MSFragger turned the labile mode and sites off
                offsets.add(new MassOffset(0));
            } else {
                offsets.add(s.openSearch ? new MassOffset(0, sites, d.clone(), p.clone(), f.clone()) : new MassOffset(0));
                List<Double> seen = new ArrayList<>();
                for (double m : masses) {
                    if (Math.abs(m) < 0.00001 || seen.contains(m)) {
                        continue;
                    }
                    seen.add(m);
                    offsets.add(new MassOffset(m, sites, d.clone(), p.clone(), f.clone()));
                }
            }
        }
        if (offsets.stream().noneMatch(MassOffset::isZero)) {
            offsets.add(0, new MassOffset(0));
        }
        return new Result(offsets);
    }

    private static double[] list(String text) {
        double[] v = MassOffsetUtils.parseNumberList(text);
        if (v == null) {
            log.warn("Ignoring ion masses that are not numbers: {}", text);
            return new double[0];
        }
        return v;
    }

    public static boolean hasY(String ionSeries) {
        return ionSeries != null && Arrays.stream(ionSeries.split("[\\s,;]+")).map(String::trim).anyMatch("Y"::equals);
    }

    /**
     * Convert a workflow or UI cache (keys with the {@code msfragger.} prefix, values as saved) from an earlier FragPipe
     * version in place: sets {@code msfragger.mass_offsets_detailed} to the converted offsets and the fixed-mod
     * adjustment checkbox. Does nothing for workflows of this version (which have the adjustment setting) or without
     * offset settings.
     * @return true if converted
     */
    public static boolean migrateWorkflow(Map<String, String> map) {
        if (map.containsKey(WORKFLOW_KEY_ADJUST) || LEGACY_PROPS.stream().noneMatch(k -> map.containsKey("msfragger." + k))) {
            return false;
        }
        Settings s = new Settings();
        s.massOffsets = map.getOrDefault("msfragger." + MsfraggerParams.PROP_mass_offsets, "0");
        s.detailedOffsets = map.getOrDefault("msfragger." + MsfraggerParams.PROP_mass_offsets_detailed, "");
        s.detailed = useDetailedOffsets(map.get("msfragger." + MsfraggerParams.PROP_use_detailed_offsets), s.detailedOffsets);
        s.restrictDeltamassTo = map.getOrDefault("msfragger." + MsfraggerParams.PROP_restrict_deltamass_to, "all");
        s.labileMode = map.getOrDefault("msfragger." + MsfraggerParams.PROP_labile_search_mode, "off");
        s.diagnosticFragments = map.getOrDefault("msfragger." + MsfraggerParams.PROP_diagnostic_fragments, "");
        s.yTypeMasses = map.getOrDefault("msfragger." + MsfraggerParams.PROP_Y_type_masses, "");
        s.remainderMasses = map.getOrDefault("msfragger." + MsfraggerParams.PROP_remainder_masses, "");
        s.fragmentIonSeries = map.getOrDefault("msfragger." + MsfraggerParams.PROP_fragment_ion_series, "b,y");
        s.localizeDeltaMass = truthy(map.get("msfragger." + MsfraggerParams.PROP_localize_delta_mass));
        s.openSearch = isOpenSearch(map.get("msfragger." + MsfraggerParams.PROP_precursor_mass_units),
                map.get("msfragger." + MsfraggerParams.PROP_precursor_mass_lower), map.get("msfragger." + MsfraggerParams.PROP_precursor_mass_upper));
        Result r = convert(s);
        map.put("msfragger." + MsfraggerParams.PROP_mass_offsets_detailed, MassOffsetUtils.toListString(r.offsets));
        boolean adjust = !MassOffsetSearch.anyAdjusted(r.offsets, MassOffsetSearch.residueFixedMods(map.get("msfragger.table.fix-mods")));
        map.put(WORKFLOW_KEY_ADJUST, Boolean.toString(adjust));
        for (String k : LEGACY_PROPS) {
            if (!k.equals(MsfraggerParams.PROP_mass_offsets_detailed)) {
                map.remove("msfragger." + k);
            }
        }
        log.debug("Converted mass offset settings from an earlier FragPipe version to {} detailed offsets", r.offsets.size());
        return true;
    }

    /** The offsets of an MSFragger parameter file */
    public static Result fromParams(MsfraggerParams p) {
        Map<String, org.nesvilab.fragpipe.params.Props.Prop> props = p.getProps().getMap();
        Settings s = new Settings();
        s.massOffsets = value(props, MsfraggerParams.PROP_mass_offsets, "0");
        s.detailedOffsets = value(props, MsfraggerParams.PROP_mass_offsets_detailed, "");
        s.detailed = useDetailedOffsets(value(props, MsfraggerParams.PROP_use_detailed_offsets, null), s.detailedOffsets);
        s.restrictDeltamassTo = value(props, MsfraggerParams.PROP_restrict_deltamass_to, "all");
        s.labileMode = value(props, MsfraggerParams.PROP_labile_search_mode, "off");
        s.diagnosticFragments = value(props, MsfraggerParams.PROP_diagnostic_fragments, "");
        s.yTypeMasses = value(props, MsfraggerParams.PROP_Y_type_masses, "");
        s.remainderMasses = value(props, MsfraggerParams.PROP_remainder_masses, "");
        s.fragmentIonSeries = value(props, MsfraggerParams.PROP_fragment_ion_series, "b,y");
        s.localizeDeltaMass = truthy(value(props, MsfraggerParams.PROP_localize_delta_mass, "0"));
        s.openSearch = isOpenSearch(value(props, MsfraggerParams.PROP_precursor_mass_units, "1"),
                value(props, MsfraggerParams.PROP_precursor_mass_lower, "-20"), value(props, MsfraggerParams.PROP_precursor_mass_upper, "20"));
        return convert(s);
    }

    private static String value(Map<String, org.nesvilab.fragpipe.params.Props.Prop> props, String key, String def) {
        org.nesvilab.fragpipe.params.Props.Prop prop = props.get(key);
        return prop == null || !prop.isEnabled || prop.value == null ? def : prop.value;
    }

    /**
     * Whether the detailed offsets are used, as MSFragger decides it: by {@code use_detailed_offsets} if given,
     * otherwise if there are detailed offsets (as in the params FragPipe writes now, which have only those).
     */
    static boolean useDetailedOffsets(String useDetailedOffsets, String detailedOffsets) {
        if (useDetailedOffsets == null || useDetailedOffsets.trim().isEmpty()) {
            return detailedOffsets != null && !detailedOffsets.trim().isEmpty();
        }
        return truthy(useDetailedOffsets);
    }

    static boolean truthy(String v) {
        return v != null && (v.trim().equalsIgnoreCase("true") || v.trim().equals("1"));
    }

    /**
     * MSFragger's definition of an open search: a precursor window wider than 3 Da (or 3000 ppm).
     * @param units "Da"/"PPM" (workflow) or "0"/"1" (params file)
     */
    public static boolean isOpenSearch(String units, String lower, String upper) {
        try {
            double lo = Double.parseDouble(lower.trim());
            double hi = Double.parseDouble(upper.trim());
            String u = units == null ? "" : units.trim();
            boolean da = u.equalsIgnoreCase("Da") || u.equals("0");
            boolean ppm = u.equalsIgnoreCase("PPM") || u.equals("1");
            return (da && (lo < -3 || hi > 3)) || (ppm && (lo < -3000 || hi > 3000));
        } catch (RuntimeException e) {
            return false;
        }
    }

    /** For log messages */
    static String describe(List<MassOffset> offsets) {
        return offsets.stream().map(MassOffset::toString).collect(Collectors.joining(";"));
    }
}
