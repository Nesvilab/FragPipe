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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.util.List;
import java.util.stream.Collectors;
import org.junit.Test;
import org.nesvilab.fragpipe.api.ModsTableModel;
import org.nesvilab.fragpipe.tools.fragger.CommonMods.FixedAction;
import org.nesvilab.fragpipe.tools.fragger.CommonMods.FixedMod;
import org.nesvilab.fragpipe.tools.fragger.CommonMods.FixedPlan;
import org.nesvilab.fragpipe.tools.fragger.CommonMods.VarAction;
import org.nesvilab.fragpipe.tools.fragger.CommonMods.VarMod;
import org.nesvilab.fragpipe.tools.fragger.CommonMods.VarPlan;

public class CommonModsTest {

  private static final VarMod PHOSPHO = byName("Phosphorylation (STY)");
  private static final VarMod DEAMIDATION = byName("Deamidation (NQ)");
  private static final VarMod ACETYL_K = byName("Acetylation (K)");
  private static final VarMod PYRO_GLU_Q = byName("Pyro-glu / NH3 loss (N-term Q, C)");
  private static final FixedMod TMT = fixedByName("TMT (K, peptide N-term)");
  private static final FixedMod TMTPRO = fixedByName("TMTpro (K, peptide N-term)");

  private static VarMod byName(String name) {
    return CommonMods.VARIABLE.stream().filter(m -> m.name.equals(name)).findFirst().orElseThrow(IllegalArgumentException::new);
  }

  private static FixedMod fixedByName(String name) {
    return CommonMods.FIXED.stream().filter(m -> m.name.equals(name)).findFirst().orElseThrow(IllegalArgumentException::new);
  }

  /** The variable mods table as TabMsfragger builds it: 16 rows, the given ones first and the rest empty */
  private static ModsTableModel varTable(Object[]... rows) {
    Object[][] data = new Object[MsfraggerParams.VAR_MOD_COUNT_MAX][];
    for (int i = 0; i < data.length; i++) {
      data[i] = i < rows.length ? rows[i] : new Object[]{false, null, null, null};
    }
    return new ModsTableModel(new String[]{"Enabled", "Site", "Mass", "Max"},
        new Class<?>[]{Boolean.class, String.class, Float.class, Integer.class},
        new boolean[]{true, true, true, true}, new int[]{0, 1, 2, 3}, data);
  }

  private static Object[] var(boolean enabled, String sites, float mass, int max) {
    return new Object[]{enabled, sites, mass, max};
  }

  /** The variable mods of the default closed search params, as the shipped workflows have them */
  private static ModsTableModel defaultWorkflowVarTable() {
    return varTable(var(true, "M", 15.9949f, 3), var(true, "[^", 42.0106f, 1), var(false, "STY", 79.96633f, 3),
        var(false, "nQnC", -17.0265f, 1), var(false, "nE", -18.0106f, 1), var(false, "K", 4.025107f, 2),
        var(false, "R", 6.020129f, 2), var(false, "K", 8.014199f, 2), var(false, "R", 10.008269f, 2),
        var(false, "site_10", 0.0f, 1), var(false, "site_11", 0.0f, 1), var(false, "site_12", 0.0f, 1),
        var(false, "site_13", 0.0f, 1), var(false, "site_14", 0.0f, 1), var(false, "site_15", 0.0f, 1),
        var(false, "site_16", 0.0f, 1));
  }

  /** The fixed mods table: one row per site, carbamidomethyl C set and every other site 0 (enabled, as the defaults load) */
  private static ModsTableModel fixedTable() {
    String[] sites = MsfraggerParams.ADDONS_HUMAN_READABLE;
    Object[][] data = new Object[sites.length][];
    for (int i = 0; i < sites.length; i++) {
      data[i] = new Object[]{true, sites[i], sites[i].equals(CommonMods.SITE_C) ? 57.02146f : 0.0f};
    }
    return new ModsTableModel(new String[]{"Enabled", "Site", "Mass"}, new Class<?>[]{Boolean.class, String.class, Double.class},
        new boolean[]{true, false, true}, new int[]{0, 1, 2}, data);
  }

  private static void setFixedRow(ModsTableModel model, String site, boolean enabled, double mass) {
    for (int row = 0; row < model.getRowCount(); row++) {
      if (site.equals(model.getValueAt(row, 1))) {
        model.setValueAt(enabled, row, 0);
        model.setValueAt(mass, row, 2);
        return;
      }
    }
    throw new IllegalArgumentException(site);
  }

  /** The applied fixed mods as "site=mass" */
  private static List<String> appliedFixed(ModsTableModel model) {
    return model.getModifications().stream().filter(m -> m.isEnabled && m.massDelta != 0)
        .map(m -> m.sites + "=" + CommonMods.formatMass(m.massDelta)).sorted().collect(Collectors.toList());
  }

  private static void assertRow(ModsTableModel model, int row, boolean enabled, String sites, float mass, int max) {
    Mod m = CommonMods.varModAt(model, row);
    assertEquals(enabled, m.isEnabled);
    assertEquals(sites, m.sites);
    assertEquals(mass, m.massDelta, 1e-6);
    assertEquals(max, m.maxOccurrences);
  }

  private static VarPlan addVar(ModsTableModel model, VarMod mod) {
    VarPlan plan = CommonMods.planVariable(model, mod);
    CommonMods.applyVariable(model, plan, mod);
    return plan;
  }

  @Test
  public void addsToFirstEmptyRowSkippingDisabledMods() {
    ModsTableModel model = varTable(var(true, "M", 15.9949f, 3), var(false, "STY", 79.96633f, 3));
    VarPlan plan = addVar(model, DEAMIDATION);
    assertEquals(VarAction.ADD_TO_EMPTY_ROW, plan.action);
    assertEquals(2, plan.row);
    assertRow(model, 2, true, "NQ", 0.984016f, 1);
    assertRow(model, 1, false, "STY", 79.96633f, 3);
  }

  @Test
  public void zeroMassPlaceholderRowsAreEmpty() {
    ModsTableModel model = defaultWorkflowVarTable();
    VarPlan plan = addVar(model, DEAMIDATION);
    assertEquals(VarAction.ADD_TO_EMPTY_ROW, plan.action);
    assertEquals(9, plan.row);
    assertRow(model, 9, true, "NQ", 0.984016f, 1);
  }

  @Test
  public void enablesDisabledModAsDefined() {
    ModsTableModel model = defaultWorkflowVarTable();
    VarPlan plan = addVar(model, PHOSPHO);
    assertEquals(VarAction.ENABLE_DISABLED, plan.action);
    assertEquals(2, plan.row);
    assertRow(model, 2, true, "STY", 79.96633f, 3);
    assertNull("nothing else was added", CommonMods.varModAt(model, 9));
  }

  @Test
  public void enablingKeepsMassWithinTolerance() {
    ModsTableModel model = varTable(var(false, "QN", 0.98402f, 1));
    VarPlan plan = addVar(model, DEAMIDATION);
    assertEquals(VarAction.ENABLE_DISABLED, plan.action);
    assertRow(model, 0, true, "QN", 0.98402f, 1);
  }

  @Test
  public void replacesDisabledModDefinedDifferently() {
    ModsTableModel model = varTable(var(true, "M", 15.9949f, 3), var(false, "nQ", -17.0265f, 1), var(false, "STY", 79.96633f, 2));
    VarPlan plan = addVar(model, PYRO_GLU_Q);
    assertEquals(VarAction.REPLACE_DISABLED, plan.action);
    assertEquals(1, plan.row);
    assertRow(model, 1, true, "nQnC", -17.0265f, 1);

    plan = addVar(model, PHOSPHO);
    assertEquals(VarAction.REPLACE_DISABLED, plan.action);
    assertRow(model, 2, true, "STY", 79.96633f, 3);
  }

  @Test
  public void alreadyEnabledModIsLeftAlone() {
    ModsTableModel model = varTable(var(true, "M", 15.9949f, 3), var(true, "NQ", 0.98401f, 1));
    VarPlan plan = addVar(model, DEAMIDATION);
    assertEquals(VarAction.ALREADY_ENABLED, plan.action);
    assertEquals(1, plan.row);
    assertRow(model, 1, true, "NQ", 0.98401f, 1);
    assertNull(CommonMods.varModAt(model, 2));
  }

  @Test
  public void enabledModDefinedDifferentlyNeedsConfirmation() {
    ModsTableModel model = varTable(var(true, "N", 0.984016f, 1));
    VarPlan plan = CommonMods.planVariable(model, DEAMIDATION);
    assertEquals(VarAction.REPLACE_ENABLED, plan.action);
    assertEquals(0, plan.row);
    assertEquals("N", plan.current.sites);
    CommonMods.applyVariable(model, plan, DEAMIDATION);
    assertRow(model, 0, true, "NQ", 0.984016f, 1);
  }

  @Test
  public void sameMassOnOtherSitesIsAnotherMod() {
    // protein N-term acetylation is not acetylation of K, and citrullination (R) is not deamidation (NQ)
    ModsTableModel model = varTable(var(true, "[^", 42.0106f, 1), var(true, "R", 0.984016f, 2));
    assertEquals(VarAction.ADD_TO_EMPTY_ROW, addVar(model, ACETYL_K).action);
    assertEquals(VarAction.ADD_TO_EMPTY_ROW, addVar(model, DEAMIDATION).action);
    assertRow(model, 2, true, "K", 42.0106f, 2);
    assertRow(model, 3, true, "NQ", 0.984016f, 1);
  }

  @Test
  public void overwritesFirstDisabledModWhenNoRowIsEmpty() {
    Object[][] rows = new Object[MsfraggerParams.VAR_MOD_COUNT_MAX][];
    for (int i = 0; i < rows.length; i++) {
      rows[i] = var(i != 5 && i != 9, "K", 100f + i, 1);
    }
    ModsTableModel model = varTable(rows);
    VarPlan plan = addVar(model, DEAMIDATION);
    assertEquals(VarAction.OVERWRITE_DISABLED, plan.action);
    assertEquals(5, plan.row);
    assertEquals(105f, plan.current.massDelta, 1e-6);
    assertRow(model, 5, true, "NQ", 0.984016f, 1);
    assertRow(model, 9, false, "K", 109f, 1);
  }

  @Test
  public void fullTableIsReported() {
    Object[][] rows = new Object[MsfraggerParams.VAR_MOD_COUNT_MAX][];
    for (int i = 0; i < rows.length; i++) {
      rows[i] = var(true, "K", 100f + i, 1);
    }
    ModsTableModel model = varTable(rows);
    VarPlan plan = addVar(model, DEAMIDATION);
    assertEquals(VarAction.TABLE_FULL, plan.action);
    assertEquals(-1, plan.row);
    for (int i = 0; i < rows.length; i++) {
      assertRow(model, i, true, "K", 100f + i, 1);
    }
  }

  @Test
  public void resetVariableLeavesTheEnabledAndDisabledDefaults() {
    ModsTableModel model = defaultWorkflowVarTable();
    model.setValueAt(2, 0, 3); // oxidation max 2: replaced on reset
    addVar(model, ACETYL_K); // not a default: removed
    model.setValueAt(true, 2, 0); // phospho enabled: disabled on reset
    List<Mod> lost = CommonMods.variableModsLostOnReset(model);
    // the disabled defaults stay, and the site_XX placeholders are not mods
    assertEquals(List.of("M", "K"), lost.stream().map(m -> m.sites).collect(Collectors.toList()));
    assertEquals(42.0106f, lost.get(1).massDelta, 1e-6);
    List<Mod> disabled = CommonMods.variableModsDisabledOnReset(model);
    assertEquals(1, disabled.size());
    assertEquals("STY", disabled.get(0).sites);

    CommonMods.resetVariable(model);
    assertRow(model, 0, true, "M", 15.9949f, 3);
    assertRow(model, 1, true, "[^", 42.0106f, 1);
    assertRow(model, 2, false, "STY", 79.96633f, 3);
    assertRow(model, 3, false, "nQnC", -17.0265f, 1);
    assertRow(model, 4, false, "nE", -18.0106f, 1);
    assertRow(model, 5, false, "K", 4.025107f, 2);
    assertRow(model, 6, false, "R", 6.020129f, 2);
    assertRow(model, 7, false, "K", 8.014199f, 2);
    assertRow(model, 8, false, "R", 10.008269f, 2);
    for (int row = 9; row < model.getRowCount(); row++) {
      assertNull(CommonMods.varModAt(model, row));
    }
    assertTrue(CommonMods.variableModsLostOnReset(model).isEmpty());
    assertTrue(CommonMods.variableModsDisabledOnReset(model).isEmpty());
  }

  @Test
  public void resettingTheDefaultWorkflowTableChangesNothing() {
    ModsTableModel model = defaultWorkflowVarTable();
    assertTrue(CommonMods.variableModsLostOnReset(model).isEmpty());
    assertTrue(CommonMods.variableModsDisabledOnReset(model).isEmpty());
    List<String> before = describeVarMods(model);
    assertEquals(9, before.size());
    CommonMods.resetVariable(model);
    assertEquals(before, describeVarMods(model));
  }

  @Test
  public void variableDefaultsAreThoseOfTheShippedLfqWorkflow() throws Exception {
    java.util.Properties p = new java.util.Properties();
    try (java.io.Reader r = java.nio.file.Files.newBufferedReader(java.nio.file.Paths.get("..", "workflows", "LFQ-MBR.workflow"),
        java.nio.charset.StandardCharsets.UTF_8)) {
      p.load(r);
    }
    List<String> shipped = new java.util.ArrayList<>();
    for (String chunk : p.getProperty("msfragger.table.var-mods").split(";")) {
      String[] f = chunk.trim().split(",");
      if (Float.parseFloat(f[0]) != 0) {
        shipped.add(f[1] + " " + CommonMods.formatMass(Float.parseFloat(f[0])) + " max " + f[3] + " " + f[2]);
      }
    }
    List<String> defaults = new java.util.ArrayList<>();
    CommonMods.DEFAULT_VARIABLE.forEach(m -> defaults.add(m.sites + " " + CommonMods.formatMass(m.mass) + " max " + m.maxOccurrences + " true"));
    CommonMods.DEFAULT_VARIABLE_DISABLED.forEach(m -> defaults.add(m.sites + " " + CommonMods.formatMass(m.mass) + " max " + m.maxOccurrences + " false"));
    assertEquals(shipped, defaults);
  }

  /** The mods of the variable mods table, row by row, empty rows left out */
  private static List<String> describeVarMods(ModsTableModel model) {
    return java.util.stream.IntStream.range(0, model.getRowCount()).mapToObj(row -> CommonMods.varModAt(model, row))
        .filter(java.util.Objects::nonNull).map(CommonMods::describe).collect(Collectors.toList());
  }

  @Test
  public void setsFixedModOnEachSite() {
    ModsTableModel model = fixedTable();
    FixedPlan plan = CommonMods.planFixed(model, TMT);
    assertEquals(FixedAction.SET, plan.action);
    CommonMods.setFixed(model, TMT);
    assertEquals(List.of("C (cysteine)=57.02146", "K (lysine)=229.16293", "N-Term Peptide=229.16293"), appliedFixed(model));
    assertEquals(FixedAction.ALREADY_SET, CommonMods.planFixed(model, TMT).action);
  }

  @Test
  public void fixedModOnAnOccupiedSiteIsAConflict() {
    ModsTableModel model = fixedTable();
    CommonMods.setFixed(model, TMTPRO);
    setFixedRow(model, CommonMods.SITE_PEPTIDE_NTERM, false, 304.20715); // disabled: not a conflict
    FixedPlan plan = CommonMods.planFixed(model, TMT);
    assertEquals(FixedAction.CONFLICT, plan.action);
    assertEquals(1, plan.conflicts.size());
    assertEquals(CommonMods.SITE_K, plan.conflicts.get(0).sites);
    assertEquals(304.20715f, plan.conflicts.get(0).massDelta, 1e-6);
  }

  @Test
  public void fixedModOnPartlySetSitesIsSet() {
    ModsTableModel model = fixedTable();
    setFixedRow(model, CommonMods.SITE_K, true, 229.16293);
    assertEquals(FixedAction.SET, CommonMods.planFixed(model, TMT).action);
    assertEquals(FixedAction.ALREADY_SET, CommonMods.planFixed(model, CommonMods.CARBAMIDOMETHYLATION).action);
  }

  @Test
  public void everyFixedPresetHasItsSitesInTheTable() {
    for (FixedMod mod : CommonMods.FIXED) {
      ModsTableModel model = fixedTable();
      setFixedRow(model, CommonMods.SITE_C, true, 0.0);
      assertEquals(mod.name, FixedAction.SET, CommonMods.planFixed(model, mod).action);
    }
  }

  @Test
  public void resetFixedLeavesOnlyCarbamidomethylation() {
    ModsTableModel model = fixedTable();
    CommonMods.setFixed(model, TMT);
    setFixedRow(model, "M (methionine)", false, 15.9949); // disabled: nothing is lost
    List<String> lost = CommonMods.fixedModsLostOnReset(model).stream().map(m -> m.sites).sorted().collect(Collectors.toList());
    assertEquals(List.of(CommonMods.SITE_K, CommonMods.SITE_PEPTIDE_NTERM), lost);

    CommonMods.resetFixed(model);
    assertEquals(List.of("C (cysteine)=57.02146"), appliedFixed(model));
    assertTrue(CommonMods.fixedModsLostOnReset(model).isEmpty());
  }

  /**
   * Several mods are added in turn, each to the table as the ones before left it; an enabled row defined otherwise is
   * replaced only when asked. On a copy the table is left as it was.
   */
  @Test
  public void addVariablesPlansEachOnTheTableTheOnesBeforeLeft() {
    ModsTableModel model = varTable(var(true, "M", 15.9949f, 3), var(true, "N", 1216.4229f, 1),
        var(false, "K", 436.22565f, 1));
    List<VarMod> mods = List.of(new VarMod("Glycan", 1216.42286, "NST", 1), new VarMod("Label", 436.22565, "K", 1),
        new VarMod("A", 100.0, "K", 1), new VarMod("B", 200.0, "R", 2));

    List<VarPlan> tried = CommonMods.addVariables(model.copy(), mods, false);
    assertEquals(List.of(VarAction.REPLACE_ENABLED, VarAction.ENABLE_DISABLED, VarAction.ADD_TO_EMPTY_ROW,
        VarAction.ADD_TO_EMPTY_ROW), tried.stream().map(p -> p.action).collect(Collectors.toList()));
    assertEquals(List.of(1, 2, 3, 4), tried.stream().map(p -> p.row).collect(Collectors.toList()));
    assertRow(model, 2, false, "K", 436.22565f, 1);
    assertNull(CommonMods.varModAt(model, 3));

    CommonMods.addVariables(model, mods, false);
    assertRow(model, 1, true, "N", 1216.4229f, 1);
    assertRow(model, 2, true, "K", 436.22565f, 1);
    assertRow(model, 3, true, "K", 100.0f, 1);
    assertRow(model, 4, true, "R", 200.0f, 2);

    CommonMods.addVariables(model, mods.subList(0, 1), true);
    assertRow(model, 1, true, "NST", 1216.42286f, 1);
  }
}
