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
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.tools.fragger.OffsetSites.Token;
import org.nesvilab.fragpipe.tools.fragger.OffsetSites.TokenType;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

/**
 * The common mass offsets offered by the mass offsets editor's "Add common offset(s)" dropdown: the offsets of the
 * built-in {@value #WORKFLOW} workflow, named, except {@link #LEFT_OUT}.
 * <p>The workflow searches them with carbamidomethyl C fixed and without adjusting for fixed modifications, so its
 * offsets on C are shifts from carbamidomethyl C (e.g. -91.0092 is dehydroalanine). They are kept here exactly as the
 * workflow has them ({@link Entry#searched}) and entered as whatever searches the same thing with the current fixed
 * modifications and adjustment setting ({@link #toEnter}).
 */
public final class CommonMassOffsets {

  public static final String WORKFLOW = "Mass-Offset-CommonPTMs";
  /** The fixed modifications the workflow searches its offsets with */
  public static final Map<Character, Double> WORKFLOW_FIXED_MODS = Collections.singletonMap('C', 57.02146);
  /** Offset masses this close (Da) are the same */
  private static final double MASS_TOLERANCE = 0.0001;
  /**
   * The workflow's offsets not offered: -116.0586 on C is a disulfide within the peptide, two carbamidomethyl C less
   * 2 H, so it is not a modification of one residue and would be entered confusingly (as -59.0371 on C when adjusting
   * for fixed modifications)
   */
  public static final List<String> LEFT_OUT = Collections.singletonList("-116.05860(aa=C)");

  /** A named common mass offset */
  public static final class Entry {
    public final String name;
    /** The offset as the workflow searches it: with carbamidomethyl C fixed, not adjusted */
    public final MassOffset searched;
    /** The offset as full modifications of the unmodified residues (entered when adjusting for fixed modifications) */
    public final List<MassOffset> full;

    Entry(String name, String searched) {
      this.name = name;
      this.searched = new MassOffset(searched);
      this.full = Collections.unmodifiableList(unadjust(this.searched, WORKFLOW_FIXED_MODS));
    }

    /** E.g. "15.9949 on C", "0.984 on NQ; 58.00546 on C", "541.0611 on DKETSNRH, labile" */
    public String definition() {
      return full.stream().map(o -> formatMass(o.mass) + " on " + o.allowedResidues).collect(Collectors.joining("; "))
          + (searched.hasLabileIons() ? ", labile (with diagnostic or remainder ions)" : "");
    }

    @Override
    public String toString() {
      return name;
    }
  }

  /** The dropdown, sorted by name */
  public static final List<Entry> ALL;

  static {
    List<Entry> all = new ArrayList<>(Arrays.asList(
        new Entry("ADP-ribosylation (DKETSNRH)", "541.06110(aa=DKETSNRH_d=136.06232,250.09401,348.07037,428.03668_p=0.00000,114.03169,193.99802,291.97491,406.00662_f=0.00000)"),
        // peptide and fragment remainders from unmodified C: carbamidomethyl C less 57.02146
        new Entry("ADP-ribosylation (C)", "484.03961(aa=C_d=136.06232,250.09401,348.07037,428.03668_p=-57.02146,57.01023,136.97656,234.95345,348.98516_f=-57.02146)"),
        new Entry("HexNAc(2) (TSN)", "406.15869(aa=TSN_d=204.08664,168.06552,144.06560,138.05499_p=203.07938,406.15875_f=0.00000)"),
        new Entry("Hex(1)HexNAc(1) (NTS)", "365.13220(aa=NTS_d=204.08664,168.06552,366.13947,144.06560,138.05499_p=203.07938,365.13220_f=0.00000)"),
        new Entry("HexNAc(1)dHex(1) (TSN)", "349.13730(aa=TSN_d=350.14456_p=203.07938,349.13727_f=0.00000)"),
        new Entry("Glucosylgalactosyl (K)", "340.10059(aa=K)"),
        new Entry("Unknown +302 (DE)", "301.98651(aa=DE)"),
        new Entry("Palmitoylation (TSK)", "238.22971(aa=TSK)"),
        new Entry("Pyridoxal phosphate (K)", "229.01401(aa=K)"),
        new Entry("Bacillosamine (N)", "228.11099(aa=N)"),
        new Entry("Myristoylation (K)", "210.19839(aa=K)"),
        new Entry("HexNAc (TSN)", "203.07941(aa=TSN_d=204.08664,168.06552,144.06560,138.05499_p=203.07938_f=0.00000)"),
        new Entry("AEBS (YSKH)", "183.03540(aa=YSKH)"),
        new Entry("Palmitoylation (C)", "181.20821(aa=C)"),
        new Entry("Galactosyl (K)", "178.04770(aa=K)"),
        new Entry("Glucuronyl (ST)", "176.03210(aa=ST)"),
        new Entry("Hexose (WTSNRKY)", "162.05280(aa=WTSNRKY_d=163.06009,145.04953_f=0.00000)"),
        new Entry("Myristoylation (C)", "153.17690(aa=C)"),
        new Entry("Farnesylation (C)", "147.16631(aa=C)"),
        new Entry("dHex (NTS)", "146.05791(aa=NTS_f=0.00000)"),
        new Entry("GlyGly / dicarbamidomethyl (TSKHR)", "114.04290(aa=TSKHR)"),
        new Entry("Hexose (C)", "105.03140(aa=C)"),
        new Entry("Succinylation (K, protein N-term)", "100.01600(aa=[^K)"),
        new Entry("Malonylation (SK)", "86.00040(aa=SK)"),
        new Entry("Phosphorylation (ST)", "79.96630(aa=ST_f=-18.01056,79.96630)"),
        new Entry("Phosphorylation (Y)", "79.96630(aa=Y_d=216.04257_f=79.96630)"),
        new Entry("Sulfation (STY)", "79.95680(aa=STY_f=0.00000)"),
        new Entry("Propionamide (K)", "71.03710(aa=K)"),
        new Entry("Butyrylation / crotonaldehyde (KH)", "70.04190(aa=KH)"),
        new Entry("Crotonylation (K)", "68.02620(aa=K)"),
        new Entry("Cysteinylation (C)", "61.98260(aa=C)"),
        new Entry("Cation: Cu(I) (EDH)", "61.92180(aa=EDH)"),
        new Entry("Cation: Zn(II) (EDH)", "61.91350(aa=EDH)"),
        new Entry("Carbamidomethylation (N-term, YTSEDHKMC)", "57.02150(aa=n^YTSEDHKMC)"),
        new Entry("Cation: Ni(II) (DE, C-term)", "55.91970(aa=DEc^)"),
        new Entry("Methylglyoxal hydroimidazolone, MG-H1 (R)", "54.01060(aa=R)"),
        new Entry("Cation: Fe(II) (DE, C-term)", "53.91930(aa=DEc^)"),
        new Entry("Cation: Fe(III) (DE, C-term)", "52.91150(aa=DEc^)"),
        new Entry("Trioxidation (YW)", "47.98470(aa=YW)"),
        new Entry("Nitration (YWF)", "44.98510(aa=YWF)"),
        new Entry("Carboxylation (EDKW)", "43.98980(aa=EDKW)"),
        new Entry("Carbamylation (N-term, YTSMRK)", "43.00580(aa=n^YTSMRK)"),
        new Entry("Trimethylation / propyl (RKDE)", "42.04700(aa=RKDE)"),
        new Entry("Acetylation (protein N-term, TSKYHR)", "42.01060(aa=[^TSKYHR)"),
        new Entry("Cation: K (ED, C-term)", "37.95590(aa=EDc^)"),
        new Entry("Cation: Ca(II) (ED, C-term)", "37.94690(aa=EDc^)"),
        new Entry("Dioxidation (WYFMKRPEILV)", "31.98980(aa=WYFMKRPEILV)"),
        // on C, a persulfide of carbamidomethyl C; "Persulfide (C)" is the unalkylated form
        new Entry("Sulfide (DW) / carbamidomethyl persulfide (C)", "31.97210(aa=DWC)"),
        new Entry("Hydroxymethyl (NKWY)", "30.01060(aa=NKWY)"),
        new Entry("Quinone (WY)", "29.97420(aa=WY)"),
        new Entry("Nitrosylation (Y)", "28.99020(aa=Y)"),
        new Entry("Malonylation (C)", "28.97890(aa=C)"),
        new Entry("Dimethylation (protein N-term, NKRHED)", "28.03130(aa=[^NKRHED)"),
        new Entry("Formylation (N-term, TKS)", "27.99490(aa=n^TKS)"),
        new Entry("Acetaldehyde +26 (KH)", "26.01570(aa=KH)"),
        new Entry("Cation: Al(III) (DE, C-term)", "23.95810(aa=DEc^)"),
        new Entry("Phosphorylation (C)", "22.94490(aa=C)"),
        new Entry("Sulfation (C)", "22.93540(aa=C)"),
        new Entry("Cation: Na (DE, C-term)", "21.98190(aa=DEc^)"),
        new Entry("Cation: Mg(II) (DE, C-term)", "21.96940(aa=DEc^)"),
        new Entry("Hydroxykynurenine (W)", "19.98980(aa=W)"),
        // not M: the workflow searches Met oxidation as a variable modification
        new Entry("Oxidation (TESQLIWHVRYFPNKD)", "15.99490(aa=TESQLIWHVRYFPNKD)"),
        new Entry("Methylation (protein N-term, CEDLIRQNKHST)", "14.01570(aa=[^CEDLIRQNKHST)"),
        new Entry("Carbonylation (PWSRQLIEAV)", "13.97930(aa=PWSRQLIEAV)"),
        new Entry("Crotonaldehyde (C)", "13.02040(aa=C)"),
        new Entry("Formaldehyde +12 (protein N-term, KRHYWF)", "12.00000(aa=[^KRHYWF)"),
        new Entry("Kynurenine (W)", "3.99490(aa=W)"),
        new Entry("Deamidation (NQ) / carboxymethyl (C)", "0.98400(aa=NQC)"),
        new Entry("Amidation (protein C-term)", "-0.98400(aa=]^)"),
        new Entry("Didehydro (SYT) / dehydromethionine (N-term M)", "-2.01570(aa=SYTnM)"),
        new Entry("Trioxidation (C)", "-9.03670(aa=C)"),
        new Entry("Carbamylation (C)", "-14.01570(aa=C)"),
        new Entry("Acetylation (C)", "-15.01090(aa=C)"),
        new Entry("Ammonia loss (N-term Q/C, QTS)", "-17.02650(aa=nQnCQTS)"),
        new Entry("Water loss (C-term E, DYTS)", "-18.01060(aa=cEDYTS)"),
        new Entry("Dioxidation (C)", "-25.03160(aa=C)"),
        new Entry("Persulfide (C)", "-25.04940(aa=C)"),
        new Entry("Nitrosylation (C)", "-28.03130(aa=C)"),
        new Entry("Decarboxylation (DE) / pyrrolidinone (P)", "-30.01060(aa=PDE)"),
        new Entry("Met to aspartic semialdehyde (M)", "-32.00850(aa=M)"),
        new Entry("Oxidation (C)", "-41.02650(aa=C)"),
        new Entry("Methylation (C)", "-43.00580(aa=C)"),
        new Entry("Thiazolidine / formaldehyde +12 (C)", "-45.02150(aa=C)"),
        new Entry("Disulfide / dehydro (C)", "-58.02930(aa=C)"),
        new Entry("Dehydroalanine (C)", "-91.00920(aa=C)")));
    all.sort(Comparator.comparing(e -> e.name, String.CASE_INSENSITIVE_ORDER));
    ALL = Collections.unmodifiableList(all);
  }

  private CommonMassOffsets() {
  }

  /**
   * The offsets to enter for a common offset, so that it is searched as the workflow searches it: its full
   * modifications when adjusting for fixed modifications, or these as adjusted for the current fixed modifications if
   * not. Either way, with carbamidomethyl C fixed it is searched exactly as in the workflow.
   */
  public static List<MassOffset> toEnter(Entry e, boolean adjustForFixedMods, Map<Character, Double> fixedMods) {
    if (adjustForFixedMods) {
      return copies(e.full);
    }
    List<MassOffset> adjusted = new ArrayList<>();
    for (MassOffset o : e.full) {
      for (MassOffset a : MassOffsetSearch.adjust(o, fixedMods, new ArrayList<>())) {
        adjusted.add(rounded(a));
      }
    }
    return merge(adjusted);
  }

  /** The offsets of {@code toAdd} that are not in {@code current}: none with the same mass on the same sites */
  public static List<MassOffset> missing(List<MassOffset> current, List<MassOffset> toAdd) {
    return toAdd.stream().filter(a -> current.stream().noneMatch(c -> isSame(c, a))).map(MassOffset::copy)
        .collect(Collectors.toList());
  }

  /** Same mass and the same sites, in any order */
  static boolean isSame(MassOffset a, MassOffset b) {
    return Math.abs(a.mass - b.mass) < MASS_TOLERANCE && siteSet(a.allowedResidues).equals(siteSet(b.allowedResidues));
  }

  static Set<String> siteSet(String sites) {
    return OffsetSites.tokenize(sites).stream().map(t -> t.text).collect(Collectors.toCollection(HashSet::new));
  }

  /**
   * The full modifications of an offset searched with these fixed modifications, without adjusting: the inverse of
   * {@link MassOffsetSearch#adjust}. Residue sites with a fixed modification get an offset of their own, with the
   * fixed modification added to its mass and remainders; terminal and sequon sites are not adjusted, so stay as they are.
   */
  static List<MassOffset> unadjust(MassOffset o, Map<Character, Double> fixedMods) {
    if (o.isZero() || o.allowedResidues.isEmpty()) {
      return Collections.singletonList(o.copy());
    }
    StringBuilder base = new StringBuilder();
    boolean unlocalized = false;
    Map<Character, StringBuilder> shiftedSites = new LinkedHashMap<>();
    for (Token t : OffsetSites.tokenize(o.allowedResidues)) {
      if (t.type == TokenType.UNLOCALIZED) {
        unlocalized = true;
      } else if (t.type == TokenType.RESIDUE && fixedMods.containsKey(t.residue())) {
        shiftedSites.computeIfAbsent(t.residue(), r -> new StringBuilder()).append(t.text);
      } else {
        base.append(t.text);
      }
    }
    if (shiftedSites.isEmpty()) {
      return Collections.singletonList(o.copy());
    }
    String marker = unlocalized ? "-" : "";
    List<MassOffset> out = new ArrayList<>();
    if (base.length() > 0) {
      out.add(new MassOffset(o.mass, base + marker, o.diagnosticIons.clone(), o.peptideRemainderIons.clone(),
          o.fragmentRemainderIons.clone()));
    }
    for (Map.Entry<Character, StringBuilder> e : shiftedSites.entrySet()) {
      double fixed = fixedMods.get(e.getKey());
      out.add(rounded(new MassOffset(o.mass + fixed, e.getValue() + marker, o.diagnosticIons.clone(),
          shift(o.peptideRemainderIons, fixed), shift(o.fragmentRemainderIons, fixed))));
    }
    return out;
  }

  /** Offsets with the same mass and ions as one offset on all of their sites (e.g. 0.984 on NQ and on C: 0.984 on NQC) */
  static List<MassOffset> merge(List<MassOffset> offsets) {
    List<MassOffset> out = new ArrayList<>();
    for (MassOffset o : offsets) {
      MassOffset same = out.stream().filter(m -> Math.abs(m.mass - o.mass) < MASS_TOLERANCE
          && Arrays.equals(m.diagnosticIons, o.diagnosticIons) && Arrays.equals(m.peptideRemainderIons, o.peptideRemainderIons)
          && Arrays.equals(m.fragmentRemainderIons, o.fragmentRemainderIons)
          && OffsetSites.allowsUnlocalized(m.allowedResidues) == OffsetSites.allowsUnlocalized(o.allowedResidues))
          .findFirst().orElse(null);
      if (same == null) {
        out.add(o.copy());
        continue;
      }
      boolean unlocalized = OffsetSites.allowsUnlocalized(o.allowedResidues);
      same.allowedResidues = withoutMarker(same.allowedResidues) + withoutMarker(o.allowedResidues) + (unlocalized ? "-" : "");
    }
    return out;
  }

  private static String withoutMarker(String sites) {
    return OffsetSites.tokenize(sites).stream().filter(t -> t.type != TokenType.UNLOCALIZED).map(t -> t.text)
        .collect(Collectors.joining());
  }

  private static List<MassOffset> copies(List<MassOffset> offsets) {
    return offsets.stream().map(MassOffset::copy).collect(Collectors.toList());
  }

  private static double[] shift(double[] values, double by) {
    double[] out = new double[values.length];
    for (int i = 0; i < values.length; i++) {
      out[i] = values[i] + by;
    }
    return out;
  }

  /** Masses to 5 decimals, as offsets are written, so that adding and removing a fixed modification gives back the same mass */
  private static MassOffset rounded(MassOffset o) {
    return new MassOffset(round(o.mass), o.allowedResidues, o.diagnosticIons.clone(), round(o.peptideRemainderIons),
        round(o.fragmentRemainderIons));
  }

  private static double round(double v) {
    return Math.round(v * 1e5) / 1e5;
  }

  private static double[] round(double[] values) {
    double[] out = new double[values.length];
    for (int i = 0; i < values.length; i++) {
      out[i] = round(values[i]);
    }
    return out;
  }
}
