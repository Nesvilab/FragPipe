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

package org.nesvilab.fragpipe.tools.glycoshepherd;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.Map;
import javax.swing.AbstractButton;
import javax.swing.SwingUtilities;
import javax.swing.text.JTextComponent;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tools.enums.FraggerPrecursorMassMode;
import org.nesvilab.fragpipe.tools.enums.MassTolUnits;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;

/**
 * The parameters the panel does not ask the user for. GlycoShepherd shares its search tolerances and
 * spectrum conditioning with MSFragger and its MS1 feature detection settings with IonQuant, so those
 * reach glycoshepherd.config from those panels rather than from controls of its own -
 * a control here would let the two drift apart silently. min_y_consensus follows N-glycan mode for the
 * same reason.
 * <p>
 * Every key asserted here is one GlycoShepherd's Params actually reads. A key that is merely close
 * (ms1_tol_ppm for ms1_ppm_tol, say) is inert: it lands in the config, nothing looks it up, and the run
 * quietly uses the default instead.
 */
public class GlycoShepherdPanelTest {

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void takesTolerancesAndConditioningFromMsfragger() throws Exception {
    final GlycoShepherdPanel panel = build();

    final MsfraggerParams fragger = fraggerParams(FraggerPrecursorMassMode.selected);
    fragger.setPrecursorTrueTolerance(15);
    fragger.setFragmentMassTolerance(7.5);
    fragger.setUseTopNPeaks(300);
    fragger.setMinimumRatio(0.02);

    final Map<String, String> config = params(panel, fragger, ionquantMap());

    Assert.assertEquals("15", config.get("ms1_ppm_tol"));
    Assert.assertEquals("7.5", config.get("ms2_ppm_tol"));
    Assert.assertEquals("300", config.get("spectra_condPeaks"));
    Assert.assertEquals(0.02, Double.parseDouble(config.get("spectra_condRatio")), 1e-9);
  }

  /** A Da tolerance still has to arrive as ppm, since ms1_ppm_tol/ms2_ppm_tol have no unit of their own. */
  @Test
  public void convertsDaltonTolerancesToPpm() throws Exception {
    final GlycoShepherdPanel panel = build();

    final MsfraggerParams fragger = fraggerParams(FraggerPrecursorMassMode.selected);
    fragger.setPrecursorTrueUnits(MassTolUnits.Da);
    fragger.setPrecursorTrueTolerance(0.03);
    fragger.setFragmentMassUnits(MassTolUnits.Da);
    fragger.setFragmentMassTolerance(0.06);

    final Map<String, String> config = params(panel, fragger, ionquantMap());

    Assert.assertEquals(20.0, Double.parseDouble(config.get("ms1_ppm_tol")), 1e-6);
    Assert.assertEquals(40.0, Double.parseDouble(config.get("ms2_ppm_tol")), 1e-6);
  }

  /**
   * GlycoShepherd 0.3.0 chooses each analysis's precursor isotope errors from its own PSMs and no longer
   * reads glyco_isotope_min/max, so whatever MSFragger's precursor mass mode, neither may reach the config.
   */
  @Test
  public void writesNoIsotopeRange() throws Exception {
    final GlycoShepherdPanel panel = build();

    for (FraggerPrecursorMassMode mode : FraggerPrecursorMassMode.values()) {
      final Map<String, String> config = params(panel, fraggerParams(mode), ionquantMap());
      Assert.assertFalse(mode + " wrote glyco_isotope_min", config.containsKey("glyco_isotope_min"));
      Assert.assertFalse(mode + " wrote glyco_isotope_max", config.containsKey("glyco_isotope_max"));
    }
  }

  @Test
  public void takesMs1FeatureDetectionSettingsFromIonQuant() throws Exception {
    final GlycoShepherdPanel panel = build();

    final Map<String, String> ionquant = new HashMap<>();
    ionquant.put("ionquant.mztol", "5");
    ionquant.put("ionquant.rttol", "0.8");
    ionquant.put("ionquant.imtol", "0.03");
    ionquant.put("ionquant.minisotopes", "3");
    ionquant.put("ionquant.minscans", "2");

    final Map<String, String> config =
        params(panel, fraggerParams(FraggerPrecursorMassMode.selected), ionquant);

    Assert.assertEquals("5", config.get("ionquant_mz_tol"));
    Assert.assertEquals("0.8", config.get("ionquant_rt_tol"));
    Assert.assertEquals("0.03", config.get("ionquant_im_tol"));
    Assert.assertEquals("3", config.get("ionquant_min_isotopes"));
    Assert.assertEquals("2", config.get("ionquant_min_scans"));
  }

  /** N-glycan spectra give Y ions to require; O-glycan spectra often do not. */
  @Test
  public void derivesMinYConsensusFromNglycanMode() throws Exception {
    final GlycoShepherdPanel panel = build();

    settle(() -> setSelected(panel, "n_glyco", true));
    Assert.assertEquals("3",
        params(panel, fraggerParams(FraggerPrecursorMassMode.selected), ionquantMap()).get("min_y_consensus"));

    settle(() -> setSelected(panel, "n_glyco", false));
    Assert.assertEquals("0",
        params(panel, fraggerParams(FraggerPrecursorMassMode.selected), ionquantMap()).get("min_y_consensus"));
  }

  /** The hidden control is what puts min_y_consensus in a saved .workflow, so it has to track the mode too. */
  @Test
  public void keepsTheSavedWorkflowValueOfMinYConsensusInStep() throws Exception {
    final GlycoShepherdPanel panel = build();

    settle(() -> setSelected(panel, "n_glyco", true));
    Assert.assertEquals("3", panel.toMap().get(GlycoShepherdPanel.PREFIX + "min_y_consensus"));

    settle(() -> setSelected(panel, "n_glyco", false));
    Assert.assertEquals("0", panel.toMap().get(GlycoShepherdPanel.PREFIX + "min_y_consensus"));
  }

  /** GlycoShepherd warns about every config key nothing reads, so UI-only controls must not reach it. */
  @Test
  public void keepsUiOnlyControlsOutOfTheConfig() throws Exception {
    final GlycoShepherdPanel panel = build();

    final Map<String, String> config =
        params(panel, fraggerParams(FraggerPrecursorMassMode.selected), ionquantMap());

    Assert.assertFalse(config.containsKey("run-glycoshepherd"));
    Assert.assertFalse(config.containsKey("adv_params"));
    Assert.assertFalse(config.containsKey("advanced_options"));
  }

  /** The second pass searches the reduced database by default, as GlycoShepherd itself does. */
  @Test
  public void passesSecondPassDatabaseReductionToGlycoShepherd() throws Exception {
    final GlycoShepherdPanel panel = build();

    Assert.assertEquals("true", params(panel, fraggerParams(FraggerPrecursorMassMode.selected), ionquantMap())
        .get("glyco_reduce_database_second_pass"));

    settle(() -> setSelected(panel, "glyco_reduce_database_second_pass", false));
    Assert.assertEquals("false", params(panel, fraggerParams(FraggerPrecursorMassMode.selected), ionquantMap())
        .get("glyco_reduce_database_second_pass"));
  }

  /**
   * 2 pass mode is left to GlycoShepherd's own default (on); FragPipe writes it only when the advanced options box
   * sets it.
   */
  @Test
  public void leavesTwoPassModeToGlycoShepherd() throws Exception {
    final GlycoShepherdPanel panel = build();

    Assert.assertFalse(params(panel, fraggerParams(FraggerPrecursorMassMode.selected), ionquantMap())
        .containsKey("glyco_two_pass_search"));

    settle(() -> setText(panel, "advanced_options", "glyco_two_pass_search=false"));
    Assert.assertEquals("false", params(panel, fraggerParams(FraggerPrecursorMassMode.selected), ionquantMap())
        .get("glyco_two_pass_search"));
  }

  /** The advanced options box is the escape hatch, so it has to beat even the values taken from MSFragger. */
  @Test
  public void letsAdvancedOptionsOverrideTheDerivedValues() throws Exception {
    final GlycoShepherdPanel panel = build();

    settle(() -> setText(panel, "advanced_options", "ms1_ppm_tol=42; spectra_condPeaks=99; min_psms_consensus=7"));

    final Map<String, String> config =
        params(panel, fraggerParams(FraggerPrecursorMassMode.selected), ionquantMap());

    Assert.assertEquals("42", config.get("ms1_ppm_tol"));
    Assert.assertEquals("99", config.get("spectra_condPeaks"));
    Assert.assertEquals("7", config.get("min_psms_consensus"));
  }

  /** GlycoShepherd reads the residue, modification and oxonium ion definitions FragPipe keeps in resources/. */
  @Test
  public void pointsGlycoShepherdAtTheGlycanDefinitionsInResources() throws Exception {
    final Map<String, String> config =
        params(build(), fraggerParams(FraggerPrecursorMassMode.selected), ionquantMap());

    final Path definitions = FragpipeLocations.get().getDirResources().resolve("glycan-databases");
    Assert.assertEquals(definitions.resolve("glycan_residues.txt").toString(), config.get("glyco_residue_list"));
    Assert.assertEquals(definitions.resolve("glycan_mods.txt").toString(), config.get("glyco_mod_list"));
    Assert.assertEquals(definitions.resolve("oxonium_ion_list.txt").toString(), config.get("glyco_oxonium_list"));
  }

  /** The panel must still produce a config when the IonQuant panel has nothing to say. */
  @Test
  public void fallsBackToGlycoShepherdDefaultsWhenIonQuantIsAbsent() throws Exception {
    final GlycoShepherdPanel panel = build();

    final Map<String, String> config =
        params(panel, fraggerParams(FraggerPrecursorMassMode.selected), null);

    Assert.assertFalse(config.containsKey("ionquant_mz_tol"));
    Assert.assertFalse(config.containsKey("ionquant_min_scans"));
    Assert.assertEquals("20", config.get("ms1_ppm_tol"));
  }

  private static Map<String, String> params(GlycoShepherdPanel panel, MsfraggerParams fragger,
      Map<String, String> ionquant) throws Exception {
    final Object[] holder = new Object[1];
    SwingUtilities.invokeAndWait(() -> holder[0] = panel.getGlycanAssignParams(fragger, ionquant));
    @SuppressWarnings("unchecked")
    final Map<String, String> map = (Map<String, String>) holder[0];
    return map;
  }

  private static MsfraggerParams fraggerParams(FraggerPrecursorMassMode mode) {
    final MsfraggerParams p = new MsfraggerParams();
    p.setPrecursorMassMode(mode);
    p.setPrecursorTrueUnits(MassTolUnits.PPM);
    p.setPrecursorTrueTolerance(20);
    p.setFragmentMassUnits(MassTolUnits.PPM);
    p.setFragmentMassTolerance(20);
    p.setUseTopNPeaks(150);
    p.setMinimumRatio(0.01);
    return p;
  }

  private static Map<String, String> ionquantMap() {
    final Map<String, String> m = new HashMap<>();
    m.put("ionquant.mztol", "10");
    m.put("ionquant.rttol", "0.4");
    m.put("ionquant.imtol", "0.05");
    m.put("ionquant.minisotopes", "2");
    m.put("ionquant.minscans", "1");
    return m;
  }

  private static GlycoShepherdPanel build() throws Exception {
    final GlycoShepherdPanel[] holder = new GlycoShepherdPanel[1];
    SwingUtilities.invokeAndWait(() -> holder[0] = new GlycoShepherdPanel());
    return holder[0];
  }

  /** Runs the action on the EDT, then drains the passes {@code updateEnabledStatus} defers to. */
  private static void settle(Runnable action) throws Exception {
    SwingUtilities.invokeAndWait(action);
    SwingUtilities.invokeAndWait(() -> {});
    SwingUtilities.invokeAndWait(() -> {});
  }

  private static void setSelected(Container root, String name, boolean selected) {
    ((AbstractButton) find(root, name)).setSelected(selected);
  }

  private static void setText(Container root, String name, String text) {
    ((JTextComponent) find(root, name)).setText(text);
  }

  private static Component find(Container root, String name) {
    final Component hit = findOrNull(root, name);
    if (hit == null) {
      throw new AssertionError("no component named " + name);
    }
    return hit;
  }

  /** Controls are renamed with the panel's {@code glycoshepherd.} prefix at construction. */
  private static Component findOrNull(Container root, String name) {
    for (Component c : root.getComponents()) {
      final String n = c.getName();
      if (n != null && (n.equals(name) || n.endsWith("." + name))) {
        return c;
      }
      if (c instanceof Container) {
        final Component hit = findOrNull((Container) c, name);
        if (hit != null) {
          return hit;
        }
      }
    }
    return null;
  }
}
