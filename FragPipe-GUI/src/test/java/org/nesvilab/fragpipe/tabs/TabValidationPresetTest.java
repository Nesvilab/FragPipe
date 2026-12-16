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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.descendants;
import static org.nesvilab.utils.swing.PanelTestSupport.find;
import static org.nesvilab.utils.swing.PanelTestSupport.setSelected;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;
import static org.nesvilab.utils.swing.PanelTestSupport.text;

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.List;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.JComboBox;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.nesvilab.fragpipe.messages.NoteConfigStatics;
import org.nesvilab.utils.swing.UiSpinnerDouble;

/**
 * The Validation tab's Preset row: picking a preset sets the FDR row, "Do not use ProteinProphet file" and the minimum
 * probabilities of PeptideProphet, Percolator and ProteinProphet, and nothing else; the combo box shows the preset the
 * settings are, or none, however they change; it saves nothing to a workflow; and a preset that cannot do all it is
 * for with the other settings warns.
 */
public class TabValidationPresetTest {

  private static final String[] FDR = {"psm-fdr", "ion-fdr", "pep-fdr", "prot-fdr"};
  private static final String NO_PROT_XML = "dont-use-prot-proph-file";
  private static final String PEP_PROPH = "peptide-prophet.cmd-opts";
  private static final String PROT_PROPH = "protein-prophet.cmd-opts";
  private static final String PERCOLATOR = "percolator.min-prob";
  private static final String METHOD = "phi-report.filter-method";

  @Rule
  public final NoteConfigStatics statics = new NoteConfigStatics();

  private TabValidation tab;
  private final List<String> warnings = new ArrayList<>();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /**
   * The tab with every step that a preset sets on, at the settings of the LFQ-MBR workflow: Default. Without the
   * protein-level summary, whose multi-experiment report filters proteins itself.
   */
  @Before
  public void buildTab() throws Exception {
    tab = build(TabValidation::new);
    tab.presetWarner = warnings::add;
    settle(() -> {
      setSelected(tab, "run-validation-tab", true);
      setSelected(tab, "run-report", true);
      setSelected(tab, "run-protein-prophet", true);
      setSelected(tab, "prot-level-summary", false);
      setSelected(tab, NO_PROT_XML, false);
      for (String key : FDR) {
        spinner(key).setValue(0.01);
      }
      text(tab, PEP_PROPH).setText("--decoyprobs --ppm --accmass --nonparam --expectscore");
      text(tab, PROT_PROPH).setText("--maxppmdiff 2000000");
      spinner(PERCOLATOR).setValue(0.5);
    });
  }

  @Test
  public void theComboListsThePresets() {
    final JComboBox<?> combo = presetCombo();
    final List<String> items = new ArrayList<>();
    for (int i = 0; i < combo.getItemCount(); i++) {
      items.add(String.valueOf(combo.getItemAt(i)));
    }
    assertEquals(List.of("Default (whole proteome)", "No filtering", "Purified protein"), items);
    assertEquals("Default (whole proteome)", combo.getSelectedItem());
  }

  @Test
  public void noFilteringTurnsEveryFilterOffAndDefaultTurnsThemBackOn() throws Exception {
    final String filter = text(tab, "phi-report.filter").getText();
    pick("No filtering");
    for (String key : FDR) {
      assertEquals(key, 1, spinner(key).getActualValue(), 0);
    }
    assertFalse(selected(NO_PROT_XML));
    assertEquals("--decoyprobs --ppm --accmass --nonparam --expectscore --minprob 0", text(tab, PEP_PROPH).getText());
    assertEquals("--maxppmdiff 2000000 --minprob 0", text(tab, PROT_PROPH).getText());
    assertEquals(0, spinner(PERCOLATOR).getActualValue(), 0);
    assertEquals("the Filter field stays as it is", filter, text(tab, "phi-report.filter").getText());
    assertEquals("No filtering", presetCombo().getSelectedItem());

    pick("Default (whole proteome)");
    for (String key : FDR) {
      assertEquals(key, 0.01, spinner(key).getActualValue(), 1e-9);
    }
    assertEquals("--decoyprobs --ppm --accmass --nonparam --expectscore", text(tab, PEP_PROPH).getText());
    assertEquals("--maxppmdiff 2000000", text(tab, PROT_PROPH).getText());
    assertEquals(0.5, spinner(PERCOLATOR).getActualValue(), 0);
    assertEquals("Default (whole proteome)", presetCombo().getSelectedItem());
    assertEquals("no warning with every step on", List.of(), warnings);
  }

  /**
   * In 2D, which filters at protein FDR 0.01 whatever the FDR row says, No filtering sets the method to Sequential, so
   * that its protein FDR of 1 is used; Default leaves the method as it is.
   */
  @Test
  public void noFilteringSetsTheMethodToSequential() throws Exception {
    settle(() -> ((JComboBox<?>) find(tab, METHOD)).setSelectedItem("2D"));
    assertEquals("Default (whole proteome)", presetCombo().getSelectedItem());

    pick("No filtering");
    assertEquals("Sequential", ((JComboBox<?>) find(tab, METHOD)).getSelectedItem());
    assertEquals(1, spinner("prot-fdr").getActualValue(), 0);
    assertTrue("the protein FDR is no longer fixed", find(tab, "prot-fdr").isEnabled());
    assertEquals("No filtering", presetCombo().getSelectedItem());

    pick("Default (whole proteome)");
    assertEquals("Sequential", ((JComboBox<?>) find(tab, METHOD)).getSelectedItem());
    settle(() -> ((JComboBox<?>) find(tab, METHOD)).setSelectedItem("2D"));
    pick("Default (whole proteome)");
    assertEquals("2D", ((JComboBox<?>) find(tab, METHOD)).getSelectedItem());
    assertEquals("Default (whole proteome)", presetCombo().getSelectedItem());

    // 2D chosen after No filtering fixes the protein FDR at 0.01: the settings are no preset
    pick("No filtering");
    settle(() -> ((JComboBox<?>) find(tab, METHOD)).setSelectedItem("2D"));
    assertEquals(0.01, spinner("prot-fdr").getActualValue(), 1e-9);
    assertNull(presetCombo().getSelectedItem());
  }

  @Test
  public void purifiedProteinDropsTheProteinListAndItsFdr() throws Exception {
    pick("Purified protein");
    assertTrue(selected(NO_PROT_XML));
    assertEquals(1, spinner("prot-fdr").getActualValue(), 0);
    assertEquals(0.01, spinner("psm-fdr").getActualValue(), 1e-9);
    assertEquals(0.5, spinner(PERCOLATOR).getActualValue(), 0);
    assertEquals("Purified protein", presetCombo().getSelectedItem());
  }

  /** An edit by hand, or a loaded workflow, shows the preset the settings are now, or none. */
  @Test
  public void theComboFollowsTheSettings() throws Exception {
    settle(() -> spinner("psm-fdr").setValue(0.05));
    assertNull("no preset at a PSM FDR of 5%", presetCombo().getSelectedItem());
    settle(() -> spinner("psm-fdr").setValue(0.01));
    assertEquals("Default (whole proteome)", presetCombo().getSelectedItem());
    settle(() -> {
      setSelected(tab, NO_PROT_XML, true);
      spinner("prot-fdr").setValue(1.0);
    });
    assertEquals("Purified protein", presetCombo().getSelectedItem());
    settle(() -> text(tab, PEP_PROPH).setText("--ppm --minprob 0"));
    assertNull("a minimum probability of 0 is not Purified protein", presetCombo().getSelectedItem());
  }

  /** The combo box and its row name nothing, so a workflow saves nothing of them. */
  @Test
  public void thePresetRowSavesNothing() {
    final JComboBox<?> combo = presetCombo();
    assertNull(combo.getName());
    for (Component c : descendants(combo.getParent())) {
      assertNull("nothing in the Preset row has a name: " + c, c.getName());
    }
  }

  @Test
  public void aPresetWarnsOfWhatKeepsItFromTakingEffect() throws Exception {
    settle(() -> {
      setSelected(tab, "run-report", false);
      setSelected(tab, "run-protein-prophet", false);
    });
    pick("No filtering");
    assertEquals(1, warnings.size());
    assertTrue(warnings.get(0), warnings.get(0).startsWith("'No filtering' is set, but:"));
    assertTrue(warnings.get(0), warnings.get(0).contains("'FDR filter and report' does not run"));
    assertFalse("No filtering needs no protein list", warnings.get(0).contains("ProteinProphet"));

    pick("Default (whole proteome)");
    assertEquals(2, warnings.size());
    assertTrue(warnings.get(1), warnings.get(1).contains("'Protein inference (ProteinProphet)' does not run"));
  }

  /**
   * Without IonQuant, Philosopher's multi-experiment report writes combined_protein.tsv, at a protein FDR of 1% it sets
   * itself: No filtering warns of it while the protein-level summary is on.
   */
  @Test
  public void noFilteringWarnsThatTheMultiExperimentProteinSummaryStillFilters() throws Exception {
    settle(() -> setSelected(tab, "prot-level-summary", true));
    pick("No filtering");
    assertEquals(1, warnings.size());
    assertTrue(warnings.get(0), warnings.get(0).contains("combined_protein.tsv"));
  }

  private void pick(String preset) throws Exception {
    settle(() -> presetCombo().setSelectedItem(preset));
  }

  private JComboBox<?> presetCombo() {
    final List<JComboBox<?>> combos = descendants(tab).stream()
        .filter(c -> c instanceof JComboBox && ((JComboBox<?>) c).getItemCount() > 0
            && "No filtering".equals(((JComboBox<?>) c).getItemAt(1)))
        .map(c -> (JComboBox<?>) c)
        .collect(Collectors.toList());
    assertEquals("one Preset combo box", 1, combos.size());
    return combos.get(0);
  }

  private UiSpinnerDouble spinner(String name) {
    return (UiSpinnerDouble) find(tab, name);
  }

  private boolean selected(String name) {
    return ((AbstractButton) find(tab, name)).isSelected();
  }
}
