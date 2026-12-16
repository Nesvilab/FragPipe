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

import java.text.DecimalFormat;
import java.text.DecimalFormatSymbols;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.stream.Collectors;
import org.nesvilab.fragpipe.api.ModsTableModel;

/**
 * The common modifications offered by the MSFragger tab's "Add common mod" dropdowns, the defaults its "Reset to
 * defaults" buttons restore, and how they are written to the variable and fixed mods tables.
 * <p>The tables' columns are those {@link ModsTableModel} reads: enabled, sites, mass delta and, for variable mods,
 * max occurrences. The fixed mods table has one row per site, named as in
 * {@link MsfraggerParams#ADDONS_HUMAN_READABLE}.
 */
public final class CommonMods {

  /** Masses this close (Da) are the same mod: the shipped workflows write deamidation as 0.98402 and as 0.984016 */
  public static final double MASS_TOLERANCE = 0.001;
  /** A mass delta this small is no mod at all (empty rows of the variable mods table hold 0.0) */
  private static final double ZERO_MASS = 1e-6;

  private static final int COL_ENABLED = 0;
  private static final int COL_SITES = 1;
  private static final int COL_MASS = 2;
  private static final int COL_MAX_OCCURRENCES = 3;

  public static final String SITE_PEPTIDE_NTERM = "N-Term Peptide";
  public static final String SITE_C = "C (cysteine)";
  public static final String SITE_K = "K (lysine)";

  /** A variable modification as entered in the variable mods table */
  public static final class VarMod {
    public final String name;
    public final double mass;
    public final String sites;
    public final int maxOccurrences;

    public VarMod(String name, double mass, String sites, int maxOccurrences) {
      this.name = name;
      this.mass = mass;
      this.sites = sites;
      this.maxOccurrences = maxOccurrences;
    }

    /** The table entry, e.g. "15.9949 M, max 3" */
    public String definition() {
      return formatMass(mass) + " " + sites + ", max " + maxOccurrences;
    }

    @Override
    public String toString() {
      return name;
    }
  }

  /** A fixed modification, set on each of its sites in the fixed mods table */
  public static final class FixedMod {
    public final String name;
    public final double mass;
    /** Sites as named in the fixed mods table, e.g. "K (lysine)" */
    public final List<String> sites;

    public FixedMod(String name, double mass, String... sites) {
      this.name = name;
      this.mass = mass;
      this.sites = Collections.unmodifiableList(Arrays.asList(sites));
    }

    /** The table entries, e.g. "229.16293 on K (lysine), N-Term Peptide" */
    public String definition() {
      return formatMass(mass) + " on " + String.join(", ", sites);
    }

    @Override
    public String toString() {
      return name;
    }
  }

  public static final VarMod OXIDATION = new VarMod("Oxidation (M)", 15.9949, "M", 3);
  public static final VarMod ACETYLATION_PROTEIN_NTERM = new VarMod("Acetylation (protein N-term)", 42.0106, "[^", 1);
  public static final VarMod PHOSPHORYLATION = new VarMod("Phosphorylation (STY)", 79.96633, "STY", 3);
  public static final VarMod PYRO_GLU_E = new VarMod("Pyro-glu (N-term E)", -18.0106, "nE", 1);
  public static final VarMod PYRO_GLU_Q = new VarMod("Pyro-glu / NH3 loss (N-term Q, C)", -17.0265, "nQnC", 1);

  /** The variable mods dropdown, in order */
  public static final List<VarMod> VARIABLE = Collections.unmodifiableList(Arrays.asList(
      OXIDATION,
      ACETYLATION_PROTEIN_NTERM,
      PHOSPHORYLATION,
      new VarMod("Deamidation (NQ)", 0.984016, "NQ", 1),
      new VarMod("Acetylation (K)", 42.0106, "K", 2),
      new VarMod("Ubiquitination, GG (K)", 114.04293, "K", 2),
      PYRO_GLU_E,
      PYRO_GLU_Q));

  public static final FixedMod CARBAMIDOMETHYLATION = new FixedMod("Carbamidomethylation (C)", 57.02146, SITE_C);

  /** The fixed mods dropdown, in order: the fixed mods of the shipped workflows */
  public static final List<FixedMod> FIXED = Collections.unmodifiableList(Arrays.asList(
      CARBAMIDOMETHYLATION,
      new FixedMod("TMT (K, peptide N-term)", 229.16293, SITE_K, SITE_PEPTIDE_NTERM),
      new FixedMod("TMTpro (K, peptide N-term)", 304.20715, SITE_K, SITE_PEPTIDE_NTERM),
      new FixedMod("iTRAQ 4-plex (K, peptide N-term)", 144.10207, SITE_K, SITE_PEPTIDE_NTERM)));

  /** What "Reset to defaults" leaves enabled in the first rows of the variable mods table */
  public static final List<VarMod> DEFAULT_VARIABLE = Collections.unmodifiableList(Arrays.asList(OXIDATION, ACETYLATION_PROTEIN_NTERM));
  /**
   * What "Reset to defaults" leaves disabled in the rows after {@link #DEFAULT_VARIABLE}: the disabled mods of the
   * default params, as the shipped workflows have them
   */
  public static final List<VarMod> DEFAULT_VARIABLE_DISABLED = Collections.unmodifiableList(Arrays.asList(
      PHOSPHORYLATION,
      PYRO_GLU_Q,
      PYRO_GLU_E,
      new VarMod("SILAC Lys +4", 4.025107, "K", 2),
      new VarMod("SILAC Arg +6", 6.020129, "R", 2),
      new VarMod("SILAC Lys +8", 8.014199, "K", 2),
      new VarMod("SILAC Arg +10", 10.008269, "R", 2)));
  /** What "Reset to defaults" leaves in the fixed mods table */
  public static final List<FixedMod> DEFAULT_FIXED = Collections.singletonList(CARBAMIDOMETHYLATION);

  private CommonMods() {
  }

  public static String formatMass(double mass) {
    DecimalFormat df = new DecimalFormat("0.######", DecimalFormatSymbols.getInstance(Locale.ROOT));
    return df.format(mass);
  }

  /** A table mass (a float) as entered, e.g. 57.02146 rather than the 57.021461 of its widening to double */
  public static String formatMass(float mass) {
    return formatMass(Double.parseDouble(Float.toString(mass)));
  }

  /** e.g. "15.9949 M, max 3" (and " (disabled)" when it is) */
  public static String describe(Mod m) {
    return formatMass(m.massDelta) + " " + m.sites + ", max " + m.maxOccurrences + (m.isEnabled ? "" : " (disabled)");
  }

  // ---------------------------------------------------------------------------------------------------------------
  // Variable mods

  public enum VarAction {
    /** An enabled row already has the mod as defined: nothing to do */
    ALREADY_ENABLED,
    /** An enabled row has the mod (same mass, overlapping sites) defined differently: replace it only if the user agrees */
    REPLACE_ENABLED,
    /** A disabled row has the mod as defined: enable it */
    ENABLE_DISABLED,
    /** A disabled row has the mod defined differently: enable it with the default definition */
    REPLACE_DISABLED,
    /** Add the mod to the first empty row */
    ADD_TO_EMPTY_ROW,
    /** No empty row left: overwrite the first disabled mod */
    OVERWRITE_DISABLED,
    /** Every row has an enabled mod */
    TABLE_FULL
  }

  /** Where and how a variable mod would be added */
  public static final class VarPlan {
    public final VarAction action;
    /** The row to write, -1 if none */
    public final int row;
    /** What the row has now, null if it is empty or there is no row */
    public final Mod current;

    VarPlan(VarAction action, int row, Mod current) {
      this.action = action;
      this.row = row;
      this.current = current;
    }
  }

  /**
   * Decide where to add a variable mod. The table "has" the mod in a row with the same mass whose sites share a site
   * with it (so oxidation of M is found in "M" and in "MW", but acetylation of K is not found in "[^"). A row has the
   * mod "as defined" if its sites and max occurrences are also the same.
   * <p>Rows with no sites or a zero mass (such as the "site_10" placeholders of the default params) are empty. Mods are
   * added to the first empty row, or to the first disabled one if none is empty.
   */
  public static VarPlan planVariable(ModsTableModel model, VarMod mod) {
    int enabledDifferent = -1;
    int disabledSame = -1;
    int disabledDifferent = -1;
    int firstEmpty = -1;
    int firstDisabled = -1;
    for (int row = 0; row < model.getRowCount(); row++) {
      Mod m = varModAt(model, row);
      if (m == null) {
        if (firstEmpty < 0) {
          firstEmpty = row;
        }
        continue;
      }
      if (!m.isEnabled && firstDisabled < 0) {
        firstDisabled = row;
      }
      if (!isSameMod(m, mod)) {
        continue;
      }
      boolean asDefined = isDefinedAs(m, mod);
      if (m.isEnabled) {
        if (asDefined) {
          return new VarPlan(VarAction.ALREADY_ENABLED, row, m);
        }
        if (enabledDifferent < 0) {
          enabledDifferent = row;
        }
      } else if (asDefined) {
        if (disabledSame < 0) {
          disabledSame = row;
        }
      } else if (disabledDifferent < 0) {
        disabledDifferent = row;
      }
    }
    if (enabledDifferent >= 0) {
      return new VarPlan(VarAction.REPLACE_ENABLED, enabledDifferent, varModAt(model, enabledDifferent));
    }
    if (disabledSame >= 0) {
      return new VarPlan(VarAction.ENABLE_DISABLED, disabledSame, varModAt(model, disabledSame));
    }
    if (disabledDifferent >= 0) {
      return new VarPlan(VarAction.REPLACE_DISABLED, disabledDifferent, varModAt(model, disabledDifferent));
    }
    if (firstEmpty >= 0) {
      return new VarPlan(VarAction.ADD_TO_EMPTY_ROW, firstEmpty, null);
    }
    if (firstDisabled >= 0) {
      return new VarPlan(VarAction.OVERWRITE_DISABLED, firstDisabled, varModAt(model, firstDisabled));
    }
    return new VarPlan(VarAction.TABLE_FULL, -1, null);
  }

  /**
   * Carry out a plan from {@link #planVariable}: enable the row, or write the mod to it. Does nothing for
   * {@link VarAction#ALREADY_ENABLED} and {@link VarAction#TABLE_FULL}. {@link VarAction#REPLACE_ENABLED} replaces the
   * user's definition, so ask first.
   */
  public static void applyVariable(ModsTableModel model, VarPlan plan, VarMod mod) {
    switch (plan.action) {
      case ENABLE_DISABLED:
        model.setValueAt(true, plan.row, COL_ENABLED);
        break;
      case REPLACE_ENABLED:
      case REPLACE_DISABLED:
      case ADD_TO_EMPTY_ROW:
      case OVERWRITE_DISABLED:
        setVariableRow(model, plan.row, mod);
        break;
      case ALREADY_ENABLED:
      case TABLE_FULL:
        break;
      default:
        throw new IllegalStateException("Unknown action " + plan.action);
    }
  }

  /**
   * Add several variable mods in turn, each planned ({@link #planVariable}) on the table as the ones before it left it
   * and carried out ({@link #applyVariable}). An enabled row that has a mod defined otherwise
   * ({@link VarAction#REPLACE_ENABLED}) is replaced only if {@code replaceEnabled}. Run it on a
   * {@link ModsTableModel#copy} to see what it would do.
   *
   * @return the plan of each mod, in order
   */
  public static List<VarPlan> addVariables(ModsTableModel model, List<VarMod> mods, boolean replaceEnabled) {
    List<VarPlan> plans = new ArrayList<>();
    for (VarMod mod : mods) {
      VarPlan plan = planVariable(model, mod);
      if (plan.action != VarAction.REPLACE_ENABLED || replaceEnabled) {
        applyVariable(model, plan, mod);
      }
      plans.add(plan);
    }
    return plans;
  }

  private static void setVariableRow(ModsTableModel model, int row, VarMod mod) {
    model.setValueAt(true, row, COL_ENABLED);
    model.setValueAt(mod.sites, row, COL_SITES);
    model.setValueAt(massValue(model, mod.mass), row, COL_MASS);
    model.setValueAt(mod.maxOccurrences, row, COL_MAX_OCCURRENCES);
  }

  /** The variable mods that resetting the table would remove: those not defined as one of the defaults, enabled or not */
  public static List<Mod> variableModsLostOnReset(ModsTableModel model) {
    List<Mod> lost = new ArrayList<>();
    for (int row = 0; row < model.getRowCount(); row++) {
      Mod m = varModAt(model, row);
      if (m != null && defaultsAsReset().stream().noneMatch(d -> isDefinedAs(m, d))) {
        lost.add(m);
      }
    }
    return lost;
  }

  /** The enabled variable mods that resetting the table would disable: those defined as one of the disabled defaults */
  public static List<Mod> variableModsDisabledOnReset(ModsTableModel model) {
    List<Mod> disabled = new ArrayList<>();
    for (int row = 0; row < model.getRowCount(); row++) {
      Mod m = varModAt(model, row);
      if (m != null && m.isEnabled && DEFAULT_VARIABLE.stream().noneMatch(d -> isDefinedAs(m, d))
          && DEFAULT_VARIABLE_DISABLED.stream().anyMatch(d -> isDefinedAs(m, d))) {
        disabled.add(m);
      }
    }
    return disabled;
  }

  /** The default variable mods in the order reset writes them: the enabled ones, then the disabled ones */
  private static List<VarMod> defaultsAsReset() {
    List<VarMod> all = new ArrayList<>(DEFAULT_VARIABLE);
    all.addAll(DEFAULT_VARIABLE_DISABLED);
    return all;
  }

  /**
   * Leave only the default variable mods: the enabled ones in the first rows, then the disabled ones, and empty the
   * rest
   */
  public static void resetVariable(ModsTableModel model) {
    List<VarMod> defaults = defaultsAsReset();
    for (int row = 0; row < model.getRowCount(); row++) {
      if (row < defaults.size()) {
        setVariableRow(model, row, defaults.get(row));
        if (row >= DEFAULT_VARIABLE.size()) {
          model.setValueAt(false, row, COL_ENABLED);
        }
      } else {
        model.setValueAt(false, row, COL_ENABLED);
        model.setValueAt(null, row, COL_SITES);
        model.setValueAt(null, row, COL_MASS);
        model.setValueAt(null, row, COL_MAX_OCCURRENCES);
      }
    }
  }

  /** The mod in a row of the variable mods table, or null if the row is empty (no sites or zero mass) */
  static Mod varModAt(ModsTableModel model, int row) {
    Object sites = model.getValueAt(row, COL_SITES);
    Object mass = model.getValueAt(row, COL_MASS);
    if (!(sites instanceof String) || ((String) sites).trim().isEmpty() || !(mass instanceof Number)
        || Math.abs(((Number) mass).doubleValue()) < ZERO_MASS) {
      return null;
    }
    Object max = model.getColumnCount() > COL_MAX_OCCURRENCES ? model.getValueAt(row, COL_MAX_OCCURRENCES) : null;
    return new Mod(((Number) mass).floatValue(), ((String) sites).trim(), Boolean.TRUE.equals(model.getValueAt(row, COL_ENABLED)),
        max instanceof Number ? ((Number) max).intValue() : 1);
  }

  /** Same mass, and at least one site in common */
  private static boolean isSameMod(Mod m, VarMod mod) {
    if (Math.abs(m.massDelta - mod.mass) > MASS_TOLERANCE) {
      return false;
    }
    Set<String> common = siteSet(m.sites);
    common.retainAll(siteSet(mod.sites));
    return !common.isEmpty();
  }

  /** Same mass, sites (in any order) and max occurrences */
  private static boolean isDefinedAs(Mod m, VarMod mod) {
    return Math.abs(m.massDelta - mod.mass) <= MASS_TOLERANCE && siteSet(m.sites).equals(siteSet(mod.sites))
        && m.maxOccurrences == mod.maxOccurrences;
  }

  /** The sites of a mod, e.g. {nQ, nC} for "nQnC" */
  private static Set<String> siteSet(String sites) {
    return OffsetSites.tokenize(sites).stream().map(t -> t.text).collect(Collectors.toCollection(HashSet::new));
  }

  // ---------------------------------------------------------------------------------------------------------------
  // Fixed mods

  public enum FixedAction {
    /** Every site already has the mod */
    ALREADY_SET,
    /** Set the mod on its sites */
    SET,
    /** A site has a different fixed mod: the user must remove it first */
    CONFLICT
  }

  /** Whether a fixed mod can be added */
  public static final class FixedPlan {
    public final FixedAction action;
    /** For {@link FixedAction#CONFLICT}: the sites' current fixed mods */
    public final List<Mod> conflicts;

    FixedPlan(FixedAction action, List<Mod> conflicts) {
      this.action = action;
      this.conflicts = conflicts;
    }
  }

  /** Check the mod's sites: a site with an enabled, non-zero fixed mod of a different mass is a conflict */
  public static FixedPlan planFixed(ModsTableModel model, FixedMod mod) {
    List<Mod> conflicts = new ArrayList<>();
    boolean allSet = true;
    for (String site : mod.sites) {
      double current = appliedFixedMass(model, fixedRow(model, site));
      if (Math.abs(current - mod.mass) <= MASS_TOLERANCE) {
        continue;
      }
      allSet = false;
      if (Math.abs(current) >= ZERO_MASS) {
        conflicts.add(new Mod((float) current, site, true, 1));
      }
    }
    if (!conflicts.isEmpty()) {
      return new FixedPlan(FixedAction.CONFLICT, conflicts);
    }
    return new FixedPlan(allSet ? FixedAction.ALREADY_SET : FixedAction.SET, Collections.emptyList());
  }

  /** Set the mod, enabled, on each of its sites */
  public static void setFixed(ModsTableModel model, FixedMod mod) {
    for (String site : mod.sites) {
      int row = fixedRow(model, site);
      model.setValueAt(true, row, COL_ENABLED);
      model.setValueAt(massValue(model, mod.mass), row, COL_MASS);
    }
  }

  /** The fixed mods that resetting the table would remove: enabled, non-zero mods other than the defaults */
  public static List<Mod> fixedModsLostOnReset(ModsTableModel model) {
    List<Mod> lost = new ArrayList<>();
    for (int row = 0; row < model.getRowCount(); row++) {
      double mass = appliedFixedMass(model, row);
      if (Math.abs(mass) < ZERO_MASS) {
        continue;
      }
      String site = (String) model.getValueAt(row, COL_SITES);
      boolean isDefault = DEFAULT_FIXED.stream().anyMatch(d -> d.sites.contains(site) && Math.abs(d.mass - mass) <= MASS_TOLERANCE);
      if (!isDefault) {
        lost.add(new Mod((float) mass, site, true, 1));
      }
    }
    return lost;
  }

  /**
   * Set the default fixed mods and zero every other site. Every row is left enabled, as the default params load them
   * (a zero mass is no mod either way).
   */
  public static void resetFixed(ModsTableModel model) {
    for (int row = 0; row < model.getRowCount(); row++) {
      model.setValueAt(true, row, COL_ENABLED);
      model.setValueAt(massValue(model, 0.0), row, COL_MASS);
    }
    for (FixedMod mod : DEFAULT_FIXED) {
      setFixed(model, mod);
    }
  }

  /** The mass a row of the fixed mods table adds: its mass if enabled, else 0 */
  private static double appliedFixedMass(ModsTableModel model, int row) {
    Object mass = model.getValueAt(row, COL_MASS);
    if (!Boolean.TRUE.equals(model.getValueAt(row, COL_ENABLED)) || !(mass instanceof Number)) {
      return 0.0;
    }
    return ((Number) mass).doubleValue();
  }

  private static int fixedRow(ModsTableModel model, String site) {
    for (int row = 0; row < model.getRowCount(); row++) {
      if (site.equals(model.getValueAt(row, COL_SITES))) {
        return row;
      }
    }
    throw new IllegalStateException("The fixed mods table has no row for site " + site);
  }

  /** A mass of the type the table's mass column holds (Float for variable mods, Double for fixed) */
  private static Object massValue(ModsTableModel model, double mass) {
    return model.getColumnClass(COL_MASS) == Double.class ? (Object) mass : (Object) (float) mass;
  }
}
