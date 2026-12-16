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

package org.nesvilab.fragpipe.tools.msbooster;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.awt.Insets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import javax.swing.AbstractButton;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.SwingUtilities;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.messages.NoteConfigFragCast;
import org.nesvilab.fragpipe.messages.NoteConfigStatics;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.JPanelWithEnablement;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.nesvilab.utils.swing.UiCheck;

/**
 * The model archive only means anything to the Custom entry, so it has to grey out under every
 * other one and stay that way. Staying that way is the part worth testing: the panel sits inside
 * the validation tab, and that tab runs an enablement sweep of its own whenever <b>Run validation
 * tools</b> changes. The sweep walks straight through this panel, so unless it honours the
 * condition recorded for the archive field, the field comes back live under a bundled model.
 * <p>
 * Enablement is applied on a later event-queue pass, so every assertion is made after the queue
 * has been drained.
 */
public class MSBoosterPanelEnablementTest {

  /** Restores the NoteConfig statics the FragCast-candidate test sets through NoteConfigFragCast. */
  @Rule
  public final NoteConfigStatics statics = new NoteConfigStatics();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void greysTheArchiveOutUnderABundledModel() throws Exception {
    final MSBoosterPanel panel = build();
    settle(() -> setSelected(panel, "run-msbooster", true));

    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_CUSTOM));
    Assert.assertTrue("Custom is the one entry the archive means something to",
        isEnabled(panel, "custom-model-path"));

    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_FRAGCAST));
    Assert.assertFalse("FragCast carries its own weights, so the archive must grey out",
        isEnabled(panel, "custom-model-path"));
  }

  /** Each box is live under its own entry alone; the fragmentation type under every entry. */
  @Test
  public void eachBoxIsLiveOnlyUnderItsOwnEntry() throws Exception {
    final MSBoosterPanel panel = build();
    settle(() -> setSelected(panel, "run-msbooster", true));

    for (String model : MSBoosterPanel.MODELS) {
      settle(() -> combo(panel, "model").setSelectedItem(model));
      final boolean koina = MSBoosterPanel.MODEL_KOINA.equals(model);
      Assert.assertEquals(model, MSBoosterPanel.MODEL_CUSTOM.equals(model), isEnabled(panel, "custom-model-path"));
      for (String name : new String[]{"koina-url", "rt-model", "spectra-model", "im-model",
          "find-best-rt-model", "find-best-spectra-model", "find-best-im-model"}) {
        Assert.assertEquals(model + " " + name, koina, isEnabled(panel, name));
      }
      Assert.assertTrue(model + ": the fragmentation type applies to every model",
          isEnabled(panel, "fragmentation-type"));
    }
  }

  // ── which box is shown ──

  /** Each box is shown under its own entry alone, whether or not MSBooster runs; the fragmentation type under every entry. */
  @Test
  public void eachBoxIsShownOnlyUnderItsOwnEntry() throws Exception {
    final MSBoosterPanel panel = build();
    for (boolean run : new boolean[]{true, false}) {
      settle(() -> setSelected(panel, "run-msbooster", run));
      for (String model : MSBoosterPanel.MODELS) {
        settle(() -> combo(panel, "model").setSelectedItem(model));
        Assert.assertEquals(model, MSBoosterPanel.MODEL_CUSTOM.equals(model), isShownIn(panel, "custom-model-path"));
        for (String name : new String[]{"koina-url", "rt-model", "spectra-search-models", "find-best-im-model"}) {
          Assert.assertEquals(model + " " + name, MSBoosterPanel.MODEL_KOINA.equals(model), isShownIn(panel, name));
        }
        Assert.assertTrue(model, isShownIn(panel, "fragmentation-type"));
      }
    }
  }

  @Test
  public void aFreshPanelShowsNeitherBox() throws Exception {
    final MSBoosterPanel panel = build();
    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, panel.model());
    Assert.assertFalse(isShownIn(panel, "custom-model-path"));
    Assert.assertFalse(isShownIn(panel, "koina-url"));
  }

  /** A hidden box takes no room: the panel is shortest with neither box shown. */
  @Test
  public void aHiddenBoxTakesNoRoom() throws Exception {
    final MSBoosterPanel panel = build();
    final Map<String, Integer> heights = new HashMap<>();
    for (String model : MSBoosterPanel.MODELS) {
      settle(() -> combo(panel, "model").setSelectedItem(model));
      SwingUtilities.invokeAndWait(() -> heights.put(model, panel.getPreferredSize().height));
    }
    Assert.assertTrue(heights.toString(),
        heights.get(MSBoosterPanel.MODEL_FRAGCAST) < heights.get(MSBoosterPanel.MODEL_CUSTOM));
    Assert.assertTrue(heights.toString(),
        heights.get(MSBoosterPanel.MODEL_CUSTOM) < heights.get(MSBoosterPanel.MODEL_KOINA));
  }

  @Test
  public void startupUnderKoinaShowsOnlyTheKoinaBox() throws Exception {
    final Tab tab = startup(MSBoosterPanel.MODEL_KOINA);
    Assert.assertTrue(isShownIn(tab.panel, "koina-url"));
    Assert.assertFalse(isShownIn(tab.panel, "custom-model-path"));
  }

  @Test
  public void startupUnderCustomShowsOnlyTheArchive() throws Exception {
    final Tab tab = startup(MSBoosterPanel.MODEL_CUSTOM);
    Assert.assertTrue(isShownIn(tab.panel, "custom-model-path"));
    Assert.assertFalse(isShownIn(tab.panel, "koina-url"));
  }

  /** A workflow that switches the entry switches the box, and the hidden box's values are still saved. */
  @Test
  public void aWorkflowSwitchesTheBoxAndTheHiddenOneIsStillSaved() throws Exception {
    final MSBoosterPanel panel = build();
    settle(() -> SwingUtils.valuesSet(panel, Map.of(
        "msbooster.model", MSBoosterPanel.MODEL_KOINA,
        "msbooster.koina-url", "https://koina.example/v2/models/")));
    Assert.assertTrue(isShownIn(panel, "koina-url"));

    settle(() -> SwingUtils.valuesSet(panel, Map.of("msbooster.model", MSBoosterPanel.MODEL_FRAGCAST)));
    Assert.assertFalse(isShownIn(panel, "koina-url"));
    Assert.assertEquals("https://koina.example/v2/models/", panel.settings().koinaUrl());
    Assert.assertEquals("https://koina.example/v2/models/",
        SwingUtils.valuesGet(panel, null).get("msbooster.koina-url"));
  }

  /**
   * Each candidate list is as tall as {@link MSBoosterPanel#CANDIDATE_ROWS_SHOWN} rows, or as its
   * candidates when there are fewer, and scrolls for the rest.
   */
  @Test
  public void eachCandidateListShowsThreeRows() throws Exception {
    Assert.assertEquals(3, MSBoosterPanel.CANDIDATE_ROWS_SHOWN);
    final MSBoosterPanel panel = build();
    for (String p : PROPERTIES) {
      final ModelCandidates candidates = (ModelCandidates) find(panel, p + "-search-models");
      final JScrollPane scroll = (JScrollPane)
          SwingUtilities.getAncestorOfClass(JScrollPane.class, candidates);
      final Insets insets = scroll.getInsets();
      final int rows = Math.min(MSBoosterPanel.CANDIDATE_ROWS_SHOWN, candidates.rowCount());
      Assert.assertEquals(p, candidates.rowHeight() * rows + insets.top + insets.bottom,
          scroll.getPreferredSize().height);
    }
    Assert.assertTrue("RT scrolls", rowCount(panel, "rt") > MSBoosterPanel.CANDIDATE_ROWS_SHOWN);
    Assert.assertTrue("MS2 scrolls", rowCount(panel, "spectra") > MSBoosterPanel.CANDIDATE_ROWS_SHOWN);
  }

  private static int rowCount(MSBoosterPanel panel, String property) {
    return ((ModelCandidates) find(panel, property + "-search-models")).rowCount();
  }

  /** Whether the named control and every container between it and {@code root} are visible. */
  private static boolean isShownIn(Container root, String name) {
    for (Component c = find(root, name); c != null && c != root; c = c.getParent()) {
      if (!c.isVisible()) {
        return false;
      }
    }
    return true;
  }

  // ── no custom modifications: a model fine-tuned with FragCast carries its own ──

  /**
   * The panel has no custom modifications field under any entry: a Custom model fine-tuned with FragCast carries the
   * ones it was trained with, and the bundled model predicts a mass shift outside UniMod as if unmodified. A workflow
   * that still sets the removed field's key ({@code msbooster.custom-mods}) loads as if it did not, and saving writes
   * no such key.
   */
  @Test
  public void thePanelHasNoCustomModsAndIgnoresTheRemovedKey() throws Exception {
    final MSBoosterPanel panel = build();
    for (String model : MSBoosterPanel.MODELS) {
      settle(() -> SwingUtils.valuesSet(panel, Map.of("msbooster.model", model,
          "msbooster.custom-mods", "A@K,H(2),,2.0")));
      Assert.assertEquals(model, panel.settings().model());
      for (Component c : PanelTestSupport.descendants(panel)) {
        Assert.assertFalse(model + ": " + c.getName(), c.getName() != null && c.getName().contains("custom-mods"));
        Assert.assertFalse(model, c instanceof JLabel && "Custom modifications".equals(((JLabel) c).getText()));
      }
      final Map<String, String> saved = SwingUtils.valuesGet(panel, null);
      Assert.assertTrue(model + ": " + saved.keySet(), saved.keySet().stream().noneMatch(k -> k.contains("custom-mods")));
    }
  }

  // ── the search for the best model ──

  private static final String[] PROPERTIES = {"rt", "spectra", "im"};

  /** A checked Find best greys its dropdown out, whose model is then not used, and its candidates in. */
  @Test
  public void findBestTakesTheDropdownsPlaceForItsPropertyAlone() throws Exception {
    final MSBoosterPanel panel = build();
    settle(() -> setSelected(panel, "run-msbooster", true));
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    for (String p : PROPERTIES) {
      Assert.assertTrue(p, isEnabled(panel, p + "-model"));
      Assert.assertFalse(p, isEnabled(panel, p + "-search-models"));
    }

    settle(() -> setSelected(panel, "find-best-spectra-model", true));
    Assert.assertFalse(isEnabled(panel, "spectra-model"));
    Assert.assertTrue(isEnabled(panel, "spectra-search-models"));
    Assert.assertTrue("the other properties keep their dropdowns", isEnabled(panel, "rt-model"));
    Assert.assertFalse(isEnabled(panel, "rt-search-models"));

    settle(() -> setSelected(panel, "find-best-spectra-model", false));
    Assert.assertTrue(isEnabled(panel, "spectra-model"));
    Assert.assertFalse(isEnabled(panel, "spectra-search-models"));
  }

  /**
   * A dropdown greyed out by its Find best still shows its model, kept for when the search is unchecked, so its
   * tooltip says first that the model is not used, whether Find best is checked by hand or by a workflow.
   */
  @Test
  public void aDropdownGreyedOutByFindBestSaysItsModelIsNotUsed() throws Exception {
    final MSBoosterPanel panel = build();
    settle(() -> setSelected(panel, "run-msbooster", true));
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    for (String p : PROPERTIES) {
      Assert.assertFalse(p, plain(combo(panel, p + "-model").getToolTipText())
          .contains(MSBoosterPanel.NOT_USED_UNDER_FIND_BEST));
    }
    settle(() -> setSelected(panel, "find-best-rt-model", true));
    final String rt = plain(combo(panel, "rt-model").getToolTipText());
    Assert.assertTrue(rt, rt.startsWith(MSBoosterPanel.NOT_USED_UNDER_FIND_BEST + "\n"));
    Assert.assertTrue("it still describes the model it shows: " + rt,
        rt.contains(MSBoosterPanel.choiceTooltip("Prosit_2019_irt")));
    Assert.assertFalse(plain(combo(panel, "spectra-model").getToolTipText())
        .contains(MSBoosterPanel.NOT_USED_UNDER_FIND_BEST));

    settle(() -> combo(panel, "rt-model").setSelectedItem("DeepLC HeLa HF"));
    Assert.assertTrue("a load can change the greyed-out model; the tooltip still says it is not used",
        plain(combo(panel, "rt-model").getToolTipText()).startsWith(MSBoosterPanel.NOT_USED_UNDER_FIND_BEST));
    settle(() -> setSelected(panel, "find-best-rt-model", false));
    assertTooltipDescribes(panel, "rt-model", "Deeplc_hela_hf", "Prosit_2019_irt");

    settle(() -> SwingUtils.valuesSet(panel, Map.of("msbooster.find-best-im-model", "true")));
    Assert.assertTrue(plain(combo(panel, "im-model").getToolTipText())
        .startsWith(MSBoosterPanel.NOT_USED_UNDER_FIND_BEST));
  }

  @Test
  public void findBestAndItsCandidatesGreyOutUnderTheOtherEntries() throws Exception {
    final MSBoosterPanel panel = build();
    settle(() -> setSelected(panel, "run-msbooster", true));
    settle(() -> setSelected(panel, "find-best-rt-model", true));
    for (String model : List.of(MSBoosterPanel.MODEL_FRAGCAST, MSBoosterPanel.MODEL_CUSTOM)) {
      settle(() -> combo(panel, "model").setSelectedItem(model));
      Assert.assertFalse(model, isEnabled(panel, "find-best-rt-model"));
      Assert.assertFalse(model, isEnabled(panel, "rt-search-models"));
    }
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    Assert.assertTrue(isEnabled(panel, "rt-search-models"));
    Assert.assertFalse(isEnabled(panel, "rt-model"));
  }

  @Test
  public void aFreshPanelTicksTheDefaultCandidatesWithEverySearchOff() throws Exception {
    final MSBoosterSettings s = build().settings();
    Assert.assertEquals(new MSBoosterSettings.ModelSearch(false, MSBoosterPanel.DEFAULT_RT_CANDIDATES), s.rtSearch());
    Assert.assertEquals(new MSBoosterSettings.ModelSearch(false, MSBoosterPanel.DEFAULT_SPECTRA_CANDIDATES),
        s.spectraSearch());
    Assert.assertEquals(new MSBoosterSettings.ModelSearch(false, MSBoosterPanel.DEFAULT_IM_CANDIDATES), s.imSearch());
  }

  /**
   * A workflow ticks exactly the candidates it lists, in whatever order and case, and drops a name the
   * list does not offer; saving writes them back in list order, by MSBooster's names.
   */
  @Test
  public void aWorkflowSetsTheSearchesAndTheyAreSavedBack() throws Exception {
    final MSBoosterPanel panel = build();
    settle(() -> SwingUtils.valuesSet(panel, Map.of(
        "msbooster.find-best-spectra-model", "true",
        "msbooster.spectra-search-models", "UniSpec,fragcast,DIA-NN",
        "msbooster.im-search-models", "")));
    final MSBoosterSettings s = panel.settings();
    Assert.assertEquals(new MSBoosterSettings.ModelSearch(true, List.of("FragCast", "UniSpec")), s.spectraSearch());
    Assert.assertEquals(new MSBoosterSettings.ModelSearch(false, List.of()), s.imSearch());
    Assert.assertEquals("a key the workflow leaves out keeps what the panel had",
        new MSBoosterSettings.ModelSearch(false, MSBoosterPanel.DEFAULT_RT_CANDIDATES), s.rtSearch());

    final Map<String, String> saved = SwingUtils.valuesGet(panel, null);
    Assert.assertEquals("true", saved.get("msbooster.find-best-spectra-model"));
    Assert.assertEquals("false", saved.get("msbooster.find-best-rt-model"));
    Assert.assertEquals("FragCast,UniSpec", saved.get("msbooster.spectra-search-models"));
    Assert.assertEquals("", saved.get("msbooster.im-search-models"));
    Assert.assertEquals(String.join(",", MSBoosterPanel.DEFAULT_RT_CANDIDATES), saved.get("msbooster.rt-search-models"));
    Assert.assertFalse("the candidate checkboxes are saved only as the list",
        saved.keySet().stream().anyMatch(k -> k.contains("FragCast") || k.contains("UniSpec")));
  }

  @Test
  public void theSearchesSurviveTheEnclosingTabsSweep() throws Exception {
    final Tab tab = buildInTab();
    settle(() -> setSelected(tab.panel, "run-msbooster", true));
    settle(() -> combo(tab.panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    settle(() -> setSelected(tab.panel, "find-best-rt-model", true));

    settle(() -> tab.check.setSelected(false));
    settle(() -> tab.check.setSelected(true));
    Assert.assertFalse("a search keeps its dropdown greyed out", isEnabled(tab.panel, "rt-model"));
    Assert.assertTrue(isEnabled(tab.panel, "rt-search-models"));
    Assert.assertTrue(isEnabled(tab.panel, "spectra-model"));
    Assert.assertFalse("no search, so no candidates", isEnabled(tab.panel, "spectra-search-models"));
  }

  /**
   * Where FragCast cannot be used, its candidate greys out, but only while unticked: one a workflow or
   * the UI cache ticks stays live, so it can be unticked by hand rather than have the run refused for
   * good.
   */
  @Test
  public void theFragCastCandidateGreysOutWhereFragCastCannotRunOnlyWhileUnticked() throws Exception {
    final MSBoosterPanel panel = build();
    settle(() -> setSelected(panel, "run-msbooster", true));
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    settle(() -> setSelected(panel, "find-best-rt-model", true));
    final JCheckBox fragCast = ((ModelCandidates) find(panel, "rt-search-models")).fragCastBox();
    Assert.assertTrue("ticked by default", fragCast.isSelected());

    final NoteConfigFragCast unusable = new NoteConfigFragCast("/tools/engine", new IllegalStateException("broken"));
    Assert.assertNotNull(unusable.problem());
    settle(() -> panel.on(unusable));
    Assert.assertTrue("ticked, so it can still be unticked", fragCast.isEnabled());
    Assert.assertTrue(fragCast.getToolTipText(), fragCast.getToolTipText().contains("Unavailable"));

    settle(() -> fragCast.setSelected(false));
    Assert.assertFalse("unticked, it cannot be ticked again here", fragCast.isEnabled());
    settle(() -> SwingUtils.valuesSet(panel, Map.of("msbooster.rt-search-models", "FragCast")));
    Assert.assertTrue("a workflow ticks it, so it is live to be unticked", fragCast.isEnabled());

    final NoteConfigFragCast usable = new NoteConfigFragCast("/tools/engine", "0.2.0", Edition.COMMERCIAL_LICENSE,
        "N/A", "N/A", "N/A", true, null, null);
    Assert.assertNull(usable.problem());
    settle(() -> panel.on(usable));
    settle(() -> fragCast.setSelected(false));
    Assert.assertTrue(fragCast.isEnabled());
    Assert.assertEquals(MSBoosterPanel.FRAGCAST_TOOLTIP, plain(fragCast.getToolTipText()));
  }

  /**
   * Each candidate carries the tooltip its dropdown entry has, except where MSBooster treats a
   * candidate otherwise; FragCast says it runs here.
   */
  @Test
  public void eachCandidateDescribesItsOwnModel() throws Exception {
    final MSBoosterPanel panel = build();
    for (String p : PROPERTIES) {
      final ModelCandidates candidates = (ModelCandidates) find(panel, p + "-search-models");
      for (Component c : candidates.getComponents()) {
        final JCheckBox box = (JCheckBox) c;
        final String tooltip = plain(box.getToolTipText());
        if (box == candidates.fragCastBox()) {
          Assert.assertEquals(MSBoosterPanel.FRAGCAST_TOOLTIP, tooltip);
        } else {
          final String name = MSBoosterPanel.RT_CHOICES.getOrDefault(box.getText(),
              MSBoosterPanel.SPECTRA_CHOICES.getOrDefault(box.getText(),
                  MSBoosterPanel.IM_CHOICES.get(box.getText())));
          Assert.assertEquals(box.getText(),
              MSBoosterPanel.CANDIDATE_MODS.getOrDefault(name, MSBoosterPanel.KOINA_MODEL_MODS.get(name)), tooltip);
        }
      }
    }
  }

  /**
   * MSBooster stops on IM2Deep chosen in the dropdown for a search with an isobaric label, but leaves
   * the IM2Deep candidate out of the search for the best model; each text says what applies to it.
   */
  @Test
  public void im2DeepSaysWhatALabelDoesToItAsAModelAndAsACandidate() {
    final String model = MSBoosterPanel.KOINA_MODEL_MODS.get("IM2Deep");
    final String candidate = MSBoosterPanel.candidateTooltip("IM2Deep");
    Assert.assertTrue(model, model.endsWith("MSBooster stops on a search with a TMT or iTRAQ label; "
        + "AlphaPept CCS Generic takes those."));
    Assert.assertFalse(candidate, candidate.contains("MSBooster stops"));
    Assert.assertTrue(candidate, candidate.endsWith("A search with a TMT or iTRAQ label leaves it out, "
        + "and stops if it is the only IM model ticked."));
    Assert.assertEquals("the mods are the same",
        model.substring(0, model.lastIndexOf("MSBooster stops")),
        candidate.substring(0, candidate.lastIndexOf("A search with")));
  }

  @Test
  public void aFreshKoinaBoxStartsOnKoinaModels() throws Exception {
    final MSBoosterPanel panel = build();
    final MSBoosterSettings s = panel.settings();
    Assert.assertEquals("Prosit_2019_irt", s.koinaRtModel());
    Assert.assertEquals("Prosit_2020_intensity_HCD", s.koinaSpectraModel());
    Assert.assertEquals("IM2Deep", s.koinaImModel());
    Assert.assertEquals("the server is never filled in for the user", "", s.koinaUrl());
    Assert.assertEquals("auto", s.fragmentationType());
  }

  /**
   * Each Koina model combo says what the model it shows does with mods, after the sentence all three
   * share. A workflow load sets the selection without a pick by hand, and the text has to follow it
   * there too, not keep describing the model shown before.
   */
  @Test
  public void theModelTooltipsFollowAWorkflowLoad() throws Exception {
    final MSBoosterPanel panel = build();
    final String rtBefore = MSBoosterPanel.RT_MODELS.get(MSBoosterPanel.DEFAULT_RT_MODEL);
    final String spectraBefore = MSBoosterPanel.SPECTRA_MODELS.get(MSBoosterPanel.DEFAULT_SPECTRA_MODEL);
    final String imBefore = MSBoosterPanel.IM_MODELS.get(MSBoosterPanel.DEFAULT_IM_MODEL);
    assertTooltipDescribes(panel, "rt-model", rtBefore, null);
    assertTooltipDescribes(panel, "spectra-model", spectraBefore, null);
    assertTooltipDescribes(panel, "im-model", imBefore, null);

    final Map<String, String> workflow = Map.of(
        "msbooster.rt-model", "Chronologer_RT",
        "msbooster.spectra-model", "Altimeter_2024_intensities",
        "msbooster.im-model", "AlphaPept_ccs_generic");
    settle(() -> SwingUtils.valuesSet(panel, FragpipeCacheUtils.translateValuesToUi(workflow)));
    assertTooltipDescribes(panel, "rt-model", "Chronologer_RT", rtBefore);
    assertTooltipDescribes(panel, "spectra-model", "Altimeter_2024_intensities", spectraBefore);
    assertTooltipDescribes(panel, "im-model", "AlphaPept_ccs_generic", imBefore);
  }

  private static final String[] MODEL_KEYS = {"rt-model", "spectra-model", "im-model"};
  private static final List<Map<String, String>> CHOICES = List.of(
      MSBoosterPanel.RT_CHOICES, MSBoosterPanel.SPECTRA_CHOICES, MSBoosterPanel.IM_CHOICES);

  /** Each entry of the open list carries the text of its own model, whichever one is selected; FragCast says it runs here. */
  @Test
  public void eachListEntryDescribesItsOwnModel() throws Exception {
    final MSBoosterPanel panel = build();
    SwingUtilities.invokeAndWait(() -> {
      final JList<String> list = new JList<>();
      for (int i = 0; i < MODEL_KEYS.length; i++) {
        final JComboBox<String> combo = combo(panel, MODEL_KEYS[i]);
        int index = 0;
        for (Map.Entry<String, String> shownStored : CHOICES.get(i).entrySet()) {
          final Component c = combo.getRenderer().getListCellRendererComponent(
              list, shownStored.getKey(), index++, false, false);
          final String tooltip = ((JComponent) c).getToolTipText();
          Assert.assertNotNull(shownStored.getKey(), tooltip);
          Assert.assertEquals(shownStored.getKey(),
              MSBoosterPanel.choiceTooltip(shownStored.getValue()), plain(tooltip));
          Assert.assertTrue(shownStored.getKey(), c.isEnabled());
        }
      }
    });
    Assert.assertEquals(MSBoosterPanel.FRAGCAST_TOOLTIP, MSBoosterPanel.choiceTooltip(MSBoosterPanel.MODEL_FRAGCAST));
  }

  /** Each Koina box dropdown offers the bundled FragCast first, then the property's Koina models, in list order. */
  @Test
  public void eachKoinaDropdownOffersFragCastThenTheKoinaModels() throws Exception {
    final MSBoosterPanel panel = build();
    final List<Map<String, String>> koina = List.of(
        MSBoosterPanel.RT_MODELS, MSBoosterPanel.SPECTRA_MODELS, MSBoosterPanel.IM_MODELS);
    for (int i = 0; i < MODEL_KEYS.length; i++) {
      final JComboBox<String> combo = combo(panel, MODEL_KEYS[i]);
      final List<String> entries = new ArrayList<>();
      for (int j = 0; j < combo.getItemCount(); j++) {
        entries.add(combo.getItemAt(j));
      }
      Assert.assertEquals(MODEL_KEYS[i], List.copyOf(CHOICES.get(i).keySet()), entries);
      Assert.assertEquals(MODEL_KEYS[i], MSBoosterPanel.MODEL_FRAGCAST, entries.get(0));
      Assert.assertEquals(MODEL_KEYS[i], List.copyOf(koina.get(i).keySet()), entries.subList(1, entries.size()));
    }
  }

  /**
   * FragCast picked in a Koina box dropdown reaches the run by its own name, and a workflow saves and loads it so,
   * next to the Koina models of the other dropdowns.
   */
  @Test
  public void aFragCastPickIsHandedToTheRunAndSavedAsFragCast() throws Exception {
    final MSBoosterPanel panel = build();
    settle(() -> setSelected(panel, "run-msbooster", true));
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    settle(() -> combo(panel, "rt-model").setSelectedItem(MSBoosterPanel.MODEL_FRAGCAST));
    MSBoosterSettings s = panel.settings();
    Assert.assertEquals("FragCast", s.koinaRtModel());
    Assert.assertEquals("Prosit_2020_intensity_HCD", s.koinaSpectraModel());
    final Map<String, String> saved = FragpipeCacheUtils.translateValuesFromUi(SwingUtils.valuesGet(panel, null));
    Assert.assertEquals("FragCast", saved.get("msbooster.rt-model"));
    Assert.assertEquals("Prosit_2020_intensity_HCD", saved.get("msbooster.spectra-model"));

    final Map<String, String> workflow = Map.of(
        "msbooster.rt-model", "Prosit_2019_irt",
        "msbooster.spectra-model", "FragCast",
        "msbooster.im-model", "FragCast");
    settle(() -> SwingUtils.valuesSet(panel, FragpipeCacheUtils.translateValuesToUi(workflow)));
    s = panel.settings();
    Assert.assertEquals("Prosit_2019_irt", s.koinaRtModel());
    Assert.assertEquals("FragCast", s.koinaSpectraModel());
    Assert.assertEquals("FragCast", s.koinaImModel());
    assertTooltipDescribes(panel, "spectra-model", MSBoosterPanel.MODEL_FRAGCAST, "Prosit_2020_intensity_HCD");
  }

  /**
   * Where FragCast cannot be used, its entry in each Koina box dropdown greys out, says why, and cannot be picked by
   * hand, as in the Model dropdown; a workflow or the UI cache still selects it, and the run is then refused.
   */
  @Test
  public void theFragCastEntryGreysOutWhereFragCastCannotRun() throws Exception {
    final MSBoosterPanel panel = build();
    settle(() -> setSelected(panel, "run-msbooster", true));
    settle(() -> combo(panel, "model").setSelectedItem(MSBoosterPanel.MODEL_KOINA));
    final NoteConfigFragCast unusable = new NoteConfigFragCast("/tools/engine", new IllegalStateException("broken"));
    Assert.assertNotNull(unusable.problem());
    settle(() -> panel.on(unusable));
    for (String key : MODEL_KEYS) {
      final JComboBox<String> combo = combo(panel, key);
      final Object before = combo.getSelectedItem();
      SwingUtilities.invokeAndWait(() -> {
        final Component c = combo.getRenderer().getListCellRendererComponent(
            new JList<>(), MSBoosterPanel.MODEL_FRAGCAST, 0, false, false);
        Assert.assertFalse(key, c.isEnabled());
        Assert.assertTrue(key, ((JComponent) c).getToolTipText().contains("Unavailable"));
        final Component other = combo.getRenderer().getListCellRendererComponent(
            new JList<>(), combo.getItemAt(1), 1, false, false);
        Assert.assertTrue(key + ": the Koina models stay", other.isEnabled());
      });
      settle(() -> combo.setSelectedItem(MSBoosterPanel.MODEL_FRAGCAST));
      Assert.assertEquals(key + ": a pick by hand is ignored", before, combo.getSelectedItem());
    }
    settle(() -> SwingUtils.valuesSet(panel, Map.of("msbooster.rt-model", MSBoosterPanel.MODEL_FRAGCAST)));
    Assert.assertEquals("a load still selects it", MSBoosterPanel.MODEL_FRAGCAST,
        combo(panel, "rt-model").getSelectedItem());
    Assert.assertEquals("FragCast", panel.settings().koinaRtModel());

    final NoteConfigFragCast usable = new NoteConfigFragCast("/tools/engine", "0.2.0", Edition.COMMERCIAL_LICENSE,
        "N/A", "N/A", "N/A", true, null, null);
    settle(() -> panel.on(usable));
    settle(() -> combo(panel, "spectra-model").setSelectedItem(MSBoosterPanel.MODEL_FRAGCAST));
    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, combo(panel, "spectra-model").getSelectedItem());
    SwingUtilities.invokeAndWait(() -> Assert.assertTrue(combo(panel, "im-model").getRenderer()
        .getListCellRendererComponent(new JList<>(), MSBoosterPanel.MODEL_FRAGCAST, 0, false, false).isEnabled()));
  }

  /**
   * @param model the MSBooster name of the model the combo must describe
   * @param notModel the MSBooster name of a model it must no longer describe, or null
   */
  private static void assertTooltipDescribes(MSBoosterPanel panel, String key, String model, String notModel) {
    final String tooltip = plain(combo(panel, key).getToolTipText());
    Assert.assertTrue(key + " keeps the sentence the models share: " + tooltip,
        tooltip.startsWith("A Koina model is predicted by the Koina server above"));
    Assert.assertTrue(key + " describes " + model + ": " + tooltip,
        tooltip.contains(MSBoosterPanel.choiceTooltip(model)));
    if (notModel != null) {
      Assert.assertFalse(key + " still describes " + notModel + ": " + tooltip,
          tooltip.contains(MSBoosterPanel.choiceTooltip(notModel)));
    }
  }

  /** A tooltip as the text it was made from: no html tag, line breaks as newlines. */
  private static String plain(String tooltip) {
    return tooltip.replaceFirst("^<html>", "").replace("<br/>", "\n");
  }

  @Test
  public void startupUnderKoinaKeepsOnlyTheKoinaBoxLive() throws Exception {
    final Tab tab = startup(MSBoosterPanel.MODEL_KOINA);
    Assert.assertTrue(isEnabled(tab.panel, "koina-url"));
    Assert.assertTrue(isEnabled(tab.panel, "spectra-model"));
    Assert.assertFalse(isEnabled(tab.panel, "custom-model-path"));
  }

  @Test
  public void theKoinaBoxSurvivesTheEnclosingTabsSweep() throws Exception {
    final Tab tab = buildInTab();
    settle(() -> setSelected(tab.panel, "run-msbooster", true));
    settle(() -> combo(tab.panel, "model").setSelectedItem(MSBoosterPanel.MODEL_FRAGCAST));

    settle(() -> tab.check.setSelected(false));
    settle(() -> tab.check.setSelected(true));
    Assert.assertFalse(isEnabled(tab.panel, "koina-url"));
    Assert.assertTrue(isEnabled(tab.panel, "fragmentation-type"));
  }

  /** The tab sweep must not hand the archive field back under a bundled model. */
  @Test
  public void survivesTheEnclosingTabsSweep() throws Exception {
    final Tab tab = buildInTab();
    settle(() -> setSelected(tab.panel, "run-msbooster", true));
    settle(() -> combo(tab.panel, "model").setSelectedItem(MSBoosterPanel.MODEL_FRAGCAST));
    Assert.assertFalse("greyed out before the tab sweep", isEnabled(tab.panel, "custom-model-path"));

    settle(() -> tab.check.setSelected(false));
    settle(() -> tab.check.setSelected(true));
    Assert.assertFalse("still greyed out after the tab sweep",
        isEnabled(tab.panel, "custom-model-path"));
  }

  /** The same sweep must not reach past <b>Run MSBooster</b> either. */
  @Test
  public void leavesTheRestOfThePanelGreyedOutWhenMsboosterIsOff() throws Exception {
    final Tab tab = buildInTab();
    settle(() -> setSelected(tab.panel, "run-msbooster", false));

    settle(() -> tab.check.setSelected(false));
    settle(() -> tab.check.setSelected(true));
    Assert.assertFalse("MSBooster is not running, so its model dropdown stays greyed out",
        isEnabled(tab.panel, "model"));
  }

  @Test
  public void startupUnderABundledModelGreysTheArchiveOut() throws Exception {
    final Tab tab = startup(MSBoosterPanel.MODEL_FRAGCAST);
    Assert.assertFalse(isEnabled(tab.panel, "custom-model-path"));
  }

  @Test
  public void startupUnderCustomKeepsTheArchiveLive() throws Exception {
    final Tab tab = startup(MSBoosterPanel.MODEL_CUSTOM);
    Assert.assertTrue(isEnabled(tab.panel, "custom-model-path"));
  }

  /** Started on Custom, switched away by hand: the archive still has to grey out. */
  @Test
  public void startupUnderCustomThenSwitchingAwayGreysTheArchiveOut() throws Exception {
    final Tab tab = startup(MSBoosterPanel.MODEL_CUSTOM);
    settle(() -> combo(tab.panel, "model").setSelectedItem(MSBoosterPanel.MODEL_FRAGCAST));
    Assert.assertFalse(isEnabled(tab.panel, "custom-model-path"));
  }

  /**
   * FragCast-Fast is no longer offered, and an older workflow's FragCast-Fast loads as FragCast, which
   * then runs: unlike DIA-NN, FragCast-Fast is not kept as a request the run refuses.
   */
  @Test
  public void offersNoFragCastFastAndLoadsItAsFragCast() throws Exception {
    Assert.assertFalse(MSBoosterPanel.MODELS.contains("FragCast-Fast"));
    final MSBoosterPanel panel = build();

    settle(() -> SwingUtils.valuesSet(panel, Map.of("msbooster.model", MSBoosterPanel.MODEL_KOINA)));
    Assert.assertEquals(MSBoosterPanel.MODEL_KOINA, panel.model());

    settle(() -> SwingUtils.valuesSet(panel, Map.of("msbooster.model", "FragCast-Fast")));
    Assert.assertEquals("FragCast", panel.model());
    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, combo(panel, "model").getSelectedItem());
    Assert.assertEquals(MSBoosterPanel.MODEL_FRAGCAST, panel.settings().model());
  }

  private static class Tab {
    JPanelWithEnablement root;
    MSBoosterPanel panel;
    UiCheck check;
  }

  private static MSBoosterPanel build() throws Exception {
    final MSBoosterPanel[] holder = new MSBoosterPanel[1];
    SwingUtilities.invokeAndWait(() -> holder[0] = new MSBoosterPanel());
    settle(() -> {});
    return holder[0];
  }

  /**
   * What {@link org.nesvilab.fragpipe.tabs.TabValidation} builds: the panel under a sweep of its
   * own.
   */
  private static Tab buildInTab() throws Exception {
    final Tab tab = new Tab();
    SwingUtilities.invokeAndWait(() -> assemble(tab));
    settle(() -> {});
    return tab;
  }

  /**
   * What startup does, in the order it does it: the tab is built and its sweep wired, and the
   * cached values are pushed in on that same event-queue pass, because the cache note reaches
   * {@code Fragpipe.loadUi()} while the constructor is still running.
   */
  private static Tab startup(String model) throws Exception {
    final Tab tab = new Tab();
    SwingUtilities.invokeAndWait(() -> {
      assemble(tab);
      SwingUtils.valuesSet(tab.root, Map.of(
          "run-validation-tab", "true",
          "msbooster.run-msbooster", "true",
          "msbooster.model", model,
          "msbooster.custom-model-path", ""));
    });
    settle(() -> {});
    return tab;
  }

  private static void assemble(Tab tab) {
    tab.root = new JPanelWithEnablement();
    final JPanel content = new JPanel();
    tab.panel = new MSBoosterPanel();
    content.add(tab.panel);
    tab.check = new UiCheck("Run validation tools", null, true);
    tab.check.setName("run-validation-tab");
    tab.root.add(tab.check);
    tab.root.add(content);
    SwingUtils.setEnablementUpdater(tab.root, content, tab.check);
  }

  /** Runs the action on the EDT, then drains the passes {@code updateEnabledStatus} defers to. */
  private static void settle(Runnable action) throws Exception {
    SwingUtilities.invokeAndWait(action);
    for (int i = 0; i < 4; i++) {
      SwingUtilities.invokeAndWait(() -> {});
    }
  }

  private static boolean isEnabled(Container root, String name) {
    return find(root, name).isEnabled();
  }

  private static void setSelected(Container root, String name, boolean selected) {
    ((AbstractButton) find(root, name)).setSelected(selected);
  }

  @SuppressWarnings("unchecked")
  private static JComboBox<String> combo(Container root, String name) {
    return (JComboBox<String>) find(root, name);
  }

  private static Component find(Container root, String name) {
    final Component hit = findOrNull(root, name);
    if (hit == null) {
      throw new AssertionError("no component named " + name);
    }
    return hit;
  }

  /**
   * Components are renamed with the panel's {@code msbooster.} prefix at construction, so the
   * search is on the suffix rather than the name the control was built with.
   */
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
