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

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.awt.event.FocusEvent;
import java.awt.event.FocusListener;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.AbstractButton;
import javax.swing.JTabbedPane;
import javax.swing.JTextField;
import javax.swing.SwingUtilities;
import javax.swing.text.BadLocationException;
import javax.swing.text.Document;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.WorkflowDefaults;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.messages.MessageBalloon;
import org.nesvilab.fragpipe.messages.MessageUiRevalidate;
import org.nesvilab.fragpipe.messages.NoteConfigDiaQuant;
import org.nesvilab.fragpipe.messages.NoteConfigDiann;
import org.nesvilab.fragpipe.messages.NoteConfigTransferLearning;
import org.nesvilab.fragpipe.tools.DiaQuantification;
import org.nesvilab.fragpipe.tools.diann.DiannPanel;
import org.nesvilab.fragpipe.tools.fragdia.FragDiaPanel;
import org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.ContentChangedFocusAdapter;
import org.nesvilab.utils.swing.HtmlStyledJEditorPane;

/**
 * DIA quantification in the Quant tab. How it ties DIA-NN's Reports group — its "Use normalized
 * intensities across runs" option to DIA-NN's own normalization (wired in {@code DiannPanel}), its
 * enablement to the "Run DIA Analysis" checkbox and the engine choice (wired in
 * {@code DiaQuantification}), and its "Skip quantification" to DIA-NN's options: the wiring
 * {@code FragReporterPanelTest} stands in for by calling the panel directly. How FragDIA, which
 * writes its own reports, greys that box out without rewriting anything in it, and how FragDIA's own
 * report settings and "Reuse existing precursor.parquet" behave. How the DIA panel greys out while no
 * input file is typed DIA or DIA-Quant, and comes back as it was. How the DIA-NN executable,
 * which FragPipe does not include, is set and checked in the tab, greys nothing out, and gets a
 * balloon saying why it cannot be used. Every setting is changed the way loading a workflow
 * changes it, by component name, which fires the same events a click does. No balloon is drawn
 * here; the test reads the messages that ask for one.
 */
public class TabQuantDiaTest {

  private static final String BOX = "diann.normalize-intensity";
  private static final String GENE = "diann.gene-level-report";
  private static final String RECALC = "diann.recalculate-qvalues";
  private static final String MSSTATS = "diann.generate-msstats";
  private static final String KEY_EXECUTABLE = DiannPanel.KEY_EXECUTABLE_PATH;

  private final List<MessageBalloon> balloons = new CopyOnWriteArrayList<>();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Before
  public void listen() {
    Bus.register(this);
  }

  @After
  public void stopListening() {
    Bus.unregister(this);
  }

  @Subscribe
  public void on(MessageBalloon m) {
    balloons.add(m);
  }

  /**
   * FragDIA is the default engine: its radio reads "FragDIA" (its card's title), and its panel is always shown.
   * While DIA-NN is not selected, its panel shows only its radio, whose tooltip says DIA-NN is not
   * included; the settings it hides keep their values and are saved. Selecting DIA-NN shows them
   * all.
   */
  @Test
  public void diannShowsOnlyItsRadioUntilSelected() throws Exception {
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "fragdia.run-fragdia", "true", "diann.run-diann", "false",
        "diann.diann-normalize-intensity", "false");
    final DiannPanel diann = diaQuant(tabs).getPanelDiann();
    final FragDiaPanel fragDia = diaQuant(tabs).getPanelFragDia();
    Assert.assertEquals("FragDIA", fragDia.getCheckRun().getText());
    Assert.assertTrue("FragDIA's settings are shown", shownNames(fragDia).size() > 5);
    Assert.assertEquals("DIA-NN shows only its radio", Set.of("diann.run-diann"), shownNames(diann));
    Assert.assertTrue(diann.getCheckRun().getToolTipText().contains("DIA-NN is not included in"));
    Assert.assertEquals("a hidden setting is saved", "false",
        FragpipeCacheUtils.tabPaneToMap(tabs, false).get("diann.diann-normalize-intensity"));

    load(tabs, "diann.run-diann", "true");
    final Set<String> shown = shownNames(diann);
    for (String name : new String[] {"diann.executable-path", "diann.diann-normalize-intensity"}) {
      Assert.assertTrue(name + " shown with DIA-NN selected: " + shown, shown.contains(name));
    }
    Assert.assertTrue("FragDIA's settings stay shown", shownNames(fragDia).size() > 5);

    load(tabs, "fragdia.run-fragdia", "true");
    Assert.assertEquals("DIA-NN shows only its radio again", Set.of("diann.run-diann"), shownNames(diann));
  }

  /** The names of the named components in {@code root} that are shown within it. */
  private static Set<String> shownNames(Container root) throws Exception {
    final Set<String> names = new TreeSet<>();
    SwingUtilities.invokeAndWait(() -> SwingUtils.mapComponentsByName(root, true).forEach((name, c) -> {
      for (Component x = c; x != root; x = x.getParent()) {
        if (!x.isVisible()) {
          return;
        }
      }
      names.add(name);
    }));
    return names;
  }

  @Test
  public void diannWithoutNormalizationLocksTheBoxOff() throws Exception {
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "diann.run-diann", "true", BOX, "true",
        "diann.diann-normalize-intensity", "true", "diann.skip-quant", "false");
    assertBox(tabs, "DIA-NN normalizes", true, true);

    load(tabs, "diann.diann-normalize-intensity", "false");
    assertBox(tabs, "DIA-NN does not normalize", false, false);

    load(tabs, "diann.diann-normalize-intensity", "true");
    assertBox(tabs, "DIA-NN normalizes again", true, true);
  }

  /** DIA-NN does not run then, and the report being re-read may have been normalized. */
  @Test
  public void skipQuantReleasesTheLock() throws Exception {
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "diann.run-diann", "true", BOX, "true",
        "diann.diann-normalize-intensity", "false", "diann.skip-quant", "false");
    assertBox(tabs, "DIA-NN does not normalize", false, false);

    load(tabs, "diann.skip-quant", "true");
    assertBox(tabs, "skip-quant", true, true);

    load(tabs, "diann.skip-quant", "false");
    assertBox(tabs, "quantification again", false, false);
  }

  /**
   * FragDIA greys the Reports panel out and holds nothing in it: the box shows the user's value,
   * and the DIA-NN lock takes over on the way back to DIA-NN.
   */
  @Test
  public void fragDiaGreysTheBoxOutAndHoldsNothing() throws Exception {
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "fragdia.run-fragdia", "true", BOX, "true",
        "diann.diann-normalize-intensity", "false", "diann.skip-quant", "false");
    assertBox(tabs, "FragDIA", true, false);

    load(tabs, "diann.run-diann", "true");
    assertBox(tabs, "DIA-NN without normalization", false, false);

    load(tabs, "diann.diann-normalize-intensity", "true");
    assertBox(tabs, "DIA-NN normalizes", true, true);

    load(tabs, "fragdia.run-fragdia", "true");
    assertBox(tabs, "FragDIA again", true, false);
  }

  /** The Reports panel's skip box is DIA-NN's; FragDIA has its own. */
  @Test
  public void fragDiaGreysOutTheReportsPanelsSkipBox() throws Exception {
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "fragdia.run-fragdia", "true");
    Assert.assertFalse(box(tabs, "diann.skip-quant").isEnabled());
    Assert.assertTrue(box(tabs, "fragdia.skip-quant").isEnabled());

    load(tabs, "diann.run-diann", "true");
    Assert.assertTrue(box(tabs, "diann.skip-quant").isEnabled());
  }

  /**
   * The Reports group is part of the DIA-NN panel, and its "Skip quantification" greys out the
   * DIA-NN options above it but not the box itself.
   */
  @Test
  public void theReportsBoxSitsInTheDiannPanelAndSkipQuantLeavesItLive() throws Exception {
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "diann.run-diann", "true", "diann.skip-quant", "false");
    final Component diannRadio = component(tabs, "diann.run-diann");
    final DiannPanel diann = (DiannPanel) SwingUtilities.getAncestorOfClass(DiannPanel.class, diannRadio);
    Assert.assertNotNull(diann);
    for (String name : new String[] {"diann.skip-quant", "diann.mod-tag", BOX, GENE, RECALC}) {
      Assert.assertTrue(name + " must sit in the DIA-NN panel",
          SwingUtilities.isDescendingFrom(component(tabs, name), diann));
    }
    Assert.assertTrue(component(tabs, "diann.unrelated-runs").isEnabled());
    Assert.assertTrue(component(tabs, "diann.mod-tag").isEnabled());

    load(tabs, "diann.skip-quant", "true");
    Assert.assertFalse("skip-quant greys out DIA-NN's options",
        component(tabs, "diann.unrelated-runs").isEnabled());
    Assert.assertTrue(component(tabs, "diann.skip-quant").isEnabled());
    Assert.assertTrue(component(tabs, "diann.mod-tag").isEnabled());

    load(tabs, "diann.skip-quant", "false");
    Assert.assertTrue(component(tabs, "diann.unrelated-runs").isEnabled());
  }

  /** With DIA quantification off, nothing drives FragReporter and nothing holds the box. */
  @Test
  public void nothingHoldsTheBoxWithoutDiaQuantification() throws Exception {
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "diann.run-diann", "true", BOX, "true",
        "diann.diann-normalize-intensity", "false", "diann.skip-quant", "false");
    assertBox(tabs, "DIA-NN does not normalize", false, false);

    load(tabs, "dia.run-dia-quant", "false");
    Assert.assertTrue("the user's value must come back", box(tabs).isSelected());
  }

  /**
   * Saved while DIA-NN does not normalize, as a workflow or the UI cache on exit, and loaded
   * again, as after a restart: turning DIA-NN's normalization back on brings the user's value
   * back rather than the locked one.
   */
  @Test
  public void aWorkflowSavedWhileLockedKeepsTheUsersValue() throws Exception {
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "diann.run-diann", "true", BOX, "true",
        "diann.diann-normalize-intensity", "true", "diann.skip-quant", "false");
    load(tabs, "diann.diann-normalize-intensity", "false");
    assertBox(tabs, "DIA-NN does not normalize", false, false);

    final Map<String, String> saved = new LinkedHashMap<>();
    SwingUtilities.invokeAndWait(() -> saved.putAll(FragpipeCacheUtils.tabPaneToMap(tabs, false)));
    Assert.assertEquals("the saved value must be the user's, not the locked one", "true",
        saved.get(BOX));

    final JTabbedPane reloaded = build();
    SwingUtilities.invokeAndWait(() -> FragpipeCacheUtils.tabPaneFromMap(reloaded, saved));
    drain();
    assertBox(reloaded, "reloaded", false, false);

    load(reloaded, "diann.diann-normalize-intensity", "true");
    assertBox(reloaded, "DIA-NN normalizes again", true, true);
  }

  /**
   * A DIA-NN workflow loaded over FragDIA, as when FragPipe starts with a FragDIA run's settings
   * cached: the gene level and q-value recalculation are the workflow's, whether they are loaded
   * before or after the engine switch. Loading a workflow sets them in hash order, so either
   * happens. FragDIA greys them out but holds neither, so what the workflow sets is what stays.
   */
  @Test
  public void aDiannWorkflowLoadedOverFragDiaKeepsItsGeneAndRecalculateValues()
      throws Exception {
    for (boolean valuesFirst : new boolean[] {true, false}) {
      for (boolean loaded : new boolean[] {true, false}) {
        final String c = "valuesFirst=" + valuesFirst + ", loaded=" + loaded;
        final JTabbedPane tabs = build();
        load(tabs, GENE, String.valueOf(!loaded), RECALC, String.valueOf(!loaded),
            "dia.run-dia-quant", "true", "fragdia.run-fragdia", "true");
        Assert.assertEquals(c + ": FragDIA must not touch the gene level", !loaded,
            box(tabs, GENE).isSelected());
        Assert.assertEquals(c + ": FragDIA must not touch recalculation", !loaded,
            box(tabs, RECALC).isSelected());
        Assert.assertFalse(c, box(tabs, GENE).isEnabled());
        Assert.assertFalse(c, box(tabs, RECALC).isEnabled());

        final String v = String.valueOf(loaded);
        if (valuesFirst) {
          load(tabs, GENE, v, RECALC, v, "diann.run-diann", "true");
        } else {
          load(tabs, "diann.run-diann", "true", GENE, v, RECALC, v);
        }

        Assert.assertEquals(c + ": the workflow's gene level", loaded,
            box(tabs, GENE).isSelected());
        Assert.assertEquals(c + ": the workflow's recalculation", loaded,
            box(tabs, RECALC).isSelected());
        Assert.assertTrue(c, box(tabs, GENE).isEnabled());
        Assert.assertTrue(c, box(tabs, RECALC).isEnabled());
      }
    }
  }

  /**
   * Re-selecting the DIA-NN radio, by a click or by a workflow loaded over a FragDIA session that
   * sets the skip box before the radio, leaves DIA-NN's options greyed out while "Skip
   * quantification, run FragReporter only" is checked: the radio's own rule must not override the
   * skip box's.
   */
  @Test
  public void reselectingDiannKeepsItsOptionsGreyedOutUnderSkipQuant() throws Exception {
    final String[] options = {"diann.unrelated-runs", "diann.mbr", "diann.library", "diann.cmd-opts",
        "diann.run-dia-plex"};
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "diann.run-diann", "true", "diann.skip-quant", "true");
    load(tabs, "fragdia.run-fragdia", "true");
    load(tabs, "diann.run-diann", "true");
    for (String name : options) {
      Assert.assertFalse(name + " after re-selecting DIA-NN", component(tabs, name).isEnabled());
    }
    Assert.assertTrue(component(tabs, "diann.mod-tag").isEnabled());

    final JTabbedPane loaded = build();
    load(loaded, "dia.run-dia-quant", "true", "fragdia.run-fragdia", "true",
        "diann.skip-quant", "false");
    load(loaded, "diann.skip-quant", "true", "diann.run-diann", "true");
    for (String name : options) {
      Assert.assertFalse(name + " after a workflow load", component(loaded, name).isEnabled());
    }

    load(loaded, "diann.skip-quant", "false");
    for (String name : options) {
      Assert.assertTrue(name + " once skip-quant clears", component(loaded, name).isEnabled());
    }
  }

  /**
   * FragDIA's "Reuse existing precursor.parquet", on the card's title row, greys out the Search and
   * "Multiplexed DIA" groups, the free-text options and cross-run normalization, but not itself nor
   * the rest of the right column: Quantification, FDR filters, PTM site reporting and Reports.
   */
  @Test
  public void fragDiasReuseBoxGreysOutTheSearchSettingsButNotItsReportSettings() throws Exception {
    final String[] search = {"fragdia.library", "fragdia.auto-tol", "fragdia.precursor-tol",
        "fragdia.two-pass", "fragdia.lib-decoys",
        "fragdia.normalization", "fragdia.cmd-opts", "fragdia.run-plex"};
    final String[] reports = {"fragdia.skip-quant", "fragdia.mod-tag", "fragdia.min-site-prob",
        "fragdia.intensity-mode", "fragdia.maxlfq",
        "fragdia.report-decoys",
        "fragdia.generate-msstats", "fragdia.run-precursor-q", "fragdia.global-precursor-q",
        "fragdia.run-peptide-q", "fragdia.global-peptide-q", "fragdia.run-protein-q",
        "fragdia.global-protein-q"};
    final NoteConfigDiann previous = Bus.getStickyEvent(NoteConfigDiann.class);
    final NoteConfigTransferLearning previousPrediction =
        Bus.getStickyEvent(NoteConfigTransferLearning.class);
    try {
      final JTabbedPane tabs = build();
      load(tabs, "dia.run-dia-quant", "true", "fragdia.run-fragdia", "true",
          "fragdia.skip-quant", "false");
      for (String name : search) {
        Assert.assertTrue(name, component(tabs, name).isEnabled());
      }
      for (String name : reports) {
        Assert.assertTrue(name, component(tabs, name).isEnabled());
      }

      load(tabs, "fragdia.skip-quant", "true");
      for (String name : search) {
        Assert.assertFalse(name + " must grey out", component(tabs, name).isEnabled());
      }
      for (String name : reports) {
        Assert.assertTrue(name + " must stay live", component(tabs, name).isEnabled());
      }

      load(tabs, "fragdia.skip-quant", "false");
      for (String name : search) {
        Assert.assertTrue(name, component(tabs, name).isEnabled());
      }
    } finally {
      restore(previous, previousPrediction);
    }
  }

  /**
   * FragDIA is the default engine: a fresh tab selects its radio and clears DIA-NN's, with
   * cross-run normalization on and the MSstats input off. A workflow that names neither radio has them
   * filled from the tab as built, and so loads with FragDIA even over a session that had DIA-NN
   * selected.
   */
  @Test
  public void fragDiaIsTheDefaultEngine() throws Exception {
    final JTabbedPane tabs = build();
    Assert.assertTrue(box(tabs, "fragdia.run-fragdia").isSelected());
    Assert.assertFalse(box(tabs, "diann.run-diann").isSelected());
    final Map<String, String> defaults = new LinkedHashMap<>();
    SwingUtilities.invokeAndWait(() -> defaults.putAll(FragpipeCacheUtils.tabPaneToMap(tabs, false)));
    Assert.assertEquals("true", defaults.get("fragdia.run-fragdia"));
    Assert.assertEquals("false", defaults.get("diann.run-diann"));
    Assert.assertEquals("true", defaults.get("fragdia.normalization"));
    Assert.assertEquals("false", defaults.get("fragdia.generate-msstats"));
    Assert.assertEquals("false", defaults.get("diann.generate-msstats"));

    load(tabs, "dia.run-dia-quant", "true", "diann.run-diann", "true");
    Assert.assertTrue(box(tabs, "diann.run-diann").isSelected());

    final Map<String, String> older = new LinkedHashMap<>();
    older.put("dia.run-dia-quant", "true");
    WorkflowDefaults.fillMissing(older, defaults);
    SwingUtilities.invokeAndWait(() -> FragpipeCacheUtils.tabPaneFromMap(tabs, older));
    drain();
    Assert.assertTrue(box(tabs, "fragdia.run-fragdia").isSelected());
    Assert.assertFalse(box(tabs, "diann.run-diann").isSelected());
  }

  /**
   * Without an input file typed DIA or DIA-Quant, the DIA panel greys out, both engines alike, and
   * its run checkbox stays live only while it is checked; with one it all comes back exactly as it was:
   * the per-component rules under it (engine radios, DIA-NN's and FragDIA's skip boxes) are kept,
   * not overwritten.
   */
  @Test
  public void withoutADiaInputTheDiaPanelGreysOutAndComesBackAsItWas() throws Exception {
    final String[][] states = {
        {"dia.run-dia-quant", "true", "fragdia.run-fragdia", "true", "fragdia.skip-quant", "false"},
        {"dia.run-dia-quant", "true", "fragdia.run-fragdia", "true", "fragdia.two-pass", "false",
            "fragdia.skip-quant", "true"},
        {"dia.run-dia-quant", "true", "diann.run-diann", "true", "diann.skip-quant", "false"},
        {"dia.run-dia-quant", "true", "diann.run-diann", "true", "diann.skip-quant", "true"},
        {"dia.run-dia-quant", "false", "fragdia.run-fragdia", "true"},
    };
    for (String[] state : states) {
      final String c = String.join(" ", state);
      final JTabbedPane tabs = build();
      load(tabs, state);
      final DiaQuantification diaQuant = diaQuant(tabs);
      final Map<String, Boolean> before = enablement(diaQuant);
      final boolean checked = diaQuant.getCheckRun().isSelected();

      diaInput(false);
      enablement(diaQuant).forEach((name, enabled) ->
          Assert.assertFalse(c + ": " + name + " must grey out without a DIA input", enabled));
      Assert.assertFalse(c, diaQuant.isRun());
      // The run's data-type warning reads the box as checked: greying out must not uncheck it.
      Assert.assertEquals(c, checked, diaQuant.getCheckRun().isSelected());
      Assert.assertEquals(c + ": the box stays live while checked, and only then", checked,
          enabledOnEdt(diaQuant.getCheckRun()));

      diaInput(true);
      Assert.assertEquals(c + ": the panel must come back as it was", before, enablement(diaQuant));
      Assert.assertTrue(c, enabledOnEdt(diaQuant.getCheckRun()));
      Assert.assertEquals(c, checked, diaQuant.isRun());
    }
  }

  /**
   * The input files' data types grey the DIA panel out whatever the DIA-NN executable is: a usable one
   * does not bring DIA-NN back without a DIA input, nor does a workflow loaded meanwhile. Without a
   * usable DIA-NN, set or not, nothing greys out: DIA-NN can be selected and set up before its
   * executable is, and a run that would start it is refused instead.
   */
  @Test
  public void anUnusableDiannGreysNothingOutButTheDataTypesStillDo() throws Exception {
    final String[] diann = {"diann.run-diann", KEY_EXECUTABLE, "diann.unrelated-runs", "diann.mbr",
        "diann.library", "diann.cmd-opts", "diann.run-dia-plex"};
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "fragdia.run-fragdia", "true", "diann.skip-quant", "false");

    diaInput(false);
    diannBinary(true);
    load(tabs, "diann.run-diann", "true");
    for (String name : new String[] {"diann.run-diann", KEY_EXECUTABLE,
        "diann.unrelated-runs", "fragdia.run-fragdia"}) {
      Assert.assertFalse(name + " without a DIA input", component(tabs, name).isEnabled());
    }
    Assert.assertTrue("the checked DIA box stays live, so it can be unchecked",
        component(tabs, "dia.run-dia-quant").isEnabled());

    diaInput(true);
    for (String name : diann) {
      Assert.assertTrue(name + " with a usable DIA-NN", component(tabs, name).isEnabled());
    }

    for (NoteConfigDiann note : new NoteConfigDiann[] {
        new NoteConfigDiann("DiaNN.exe", "N/A", new ValidationException("not DIA-NN"), false),
        new NoteConfigDiann()}) {
      SwingUtilities.invokeAndWait(() -> Bus.post(note));
      drain();
      for (String name : diann) {
        Assert.assertTrue(name + " with " + note, component(tabs, name).isEnabled());
      }
      Assert.assertTrue(component(tabs, "dia.run-dia-quant").isEnabled());
      Assert.assertTrue(component(tabs, "fragdia.run-fragdia").isEnabled());
    }
  }

  /**
   * The DIA-NN executable's field sits in the DIA-NN panel, outside the options the engine radio
   * greys out, so FragDIA does not grey it out; it is hidden then, with DIA-NN's other settings,
   * and keeps its value. Its key is saved like the other fields, for the UI cache; the Workflow tab
   * leaves it out of saved workflows.
   */
  @Test
  public void theExecutableFieldIsSavedAndIsNotGreyedOutByTheRadio() throws Exception {
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "fragdia.run-fragdia", "true", KEY_EXECUTABLE, "/opt/diann/diann-linux");
    diaInput(true);
    final DiannPanel panel = diannPanel(tabs);
    Assert.assertTrue(SwingUtilities.isDescendingFrom(component(tabs, KEY_EXECUTABLE), panel));
    Assert.assertFalse("FragDIA greys out DIA-NN's options", component(tabs, "diann.unrelated-runs").isEnabled());
    Assert.assertTrue("but not the executable", component(tabs, KEY_EXECUTABLE).isEnabled());
    Assert.assertFalse("which is hidden while FragDIA is selected", shownNames(panel).contains(KEY_EXECUTABLE));

    final Map<String, String> saved = new LinkedHashMap<>();
    SwingUtilities.invokeAndWait(() -> saved.putAll(FragpipeCacheUtils.tabPaneToMap(tabs, false)));
    Assert.assertEquals("/opt/diann/diann-linux", saved.get(KEY_EXECUTABLE));
  }

  /**
   * The version line shows the version a usable DIA-NN printed, and N/A otherwise. Without a usable
   * DIA-NN, whose version is then not known, the settings that differ by version are laid out as
   * for DIA-NN 2.x: the QuantUMS strategies, the channel normalization strategy, and no MSstats box.
   */
  @Test
  public void withoutAUsableDiannTheVersionIsNaAndTheLayoutIsDiann2() throws Exception {
    final NoteConfigDiann previous = Bus.getStickyEvent(NoteConfigDiann.class);
    final NoteConfigTransferLearning previousPrediction =
        Bus.getStickyEvent(NoteConfigTransferLearning.class);
    try {
      SwingUtilities.invokeAndWait(() -> Bus.postSticky(new NoteConfigTransferLearning(false, 0)));
      final JTabbedPane tabs = build();
      load(tabs, "dia.run-dia-quant", "true", "diann.run-diann", "true", "diann.skip-quant", "false",
          "diann.run-dia-plex", "false");
      diaInput(true);

      stickyDiann("1.8.1");
      Assert.assertTrue(versionLine(tabs), versionLine(tabs).contains("DIA-NN version: 1.8.1"));
      assertLaidOutForDiann2(tabs, false);

      for (NoteConfigDiann note : new NoteConfigDiann[] {
          new NoteConfigDiann("DiaNN.exe", "N/A", new ValidationException("not DIA-NN"), false),
          new NoteConfigDiann()}) {
        SwingUtilities.invokeAndWait(() -> Bus.postSticky(note));
        drain();
        Assert.assertTrue(versionLine(tabs), versionLine(tabs).contains("DIA-NN version: N/A"));
        assertLaidOutForDiann2(tabs, true);
        Assert.assertTrue("the panel stays editable", component(tabs, "diann.unrelated-runs").isEnabled());
      }
    } finally {
      restore(previous, previousPrediction);
    }
  }

  /**
   * A load that asks for the tools to be checked, as the UI cache at startup and a headless run's
   * workflow do, checks the path in the field and posts what it found, which replaces the note of
   * the path checked before. A blank field is DIA-NN not set. A load that asks for no check, as a
   * workflow loaded in the GUI does, leaves the note as it is.
   */
  @Test
  public void aLoadThatAsksForACheckChecksTheExecutableInTheField() throws Exception {
    final NoteConfigDiann previous = Bus.getStickyEvent(NoteConfigDiann.class);
    final NoteConfigTransferLearning previousPrediction =
        Bus.getStickyEvent(NoteConfigTransferLearning.class);
    try {
      final JTabbedPane tabs = build();
      final DiannPanel panel = diannPanel(tabs);
      stickyDiann("2.2.0");

      final String missing = Paths.get("no-such-folder", "DiaNN.exe").toAbsolutePath().toString();
      load(tabs, KEY_EXECUTABLE, missing);
      SwingUtilities.invokeAndWait(() -> panel.on(new MessageUiRevalidate(false, false)));
      Assert.assertEquals("no check asked for", "2.2.0", Bus.getStickyEvent(NoteConfigDiann.class).version);

      SwingUtilities.invokeAndWait(() -> panel.on(new MessageUiRevalidate(true, true)));
      final NoteConfigDiann checked = Bus.getStickyEvent(NoteConfigDiann.class);
      Assert.assertEquals(missing, checked.path);
      Assert.assertFalse(checked.isValid());
      Assert.assertTrue(String.valueOf(checked.ex), checked.ex instanceof ValidationException);

      load(tabs, KEY_EXECUTABLE, "");
      SwingUtilities.invokeAndWait(() -> panel.on(new MessageUiRevalidate(true, true)));
      final NoteConfigDiann notSet = Bus.getStickyEvent(NoteConfigDiann.class);
      Assert.assertFalse(notSet.isValid());
      Assert.assertNull(notSet.path);
      Assert.assertNull(notSet.ex);
      drain();
    } finally {
      restore(previous, previousPrediction);
    }
  }

  /**
   * An unusable DIA-NN executable gets a balloon on its field with the reason, shown as text: a
   * placeholder such as {@code <path to DiaNN.exe>} in it is not read as HTML. A usable DIA-NN,
   * and DIA-NN not set, close it.
   */
  @Test
  public void anUnusableExecutableGetsABalloonThatAUsableOrUnsetOneCloses() throws Exception {
    final NoteConfigDiann previous = Bus.getStickyEvent(NoteConfigDiann.class);
    final NoteConfigTransferLearning previousPrediction =
        Bus.getStickyEvent(NoteConfigTransferLearning.class);
    try {
      final JTabbedPane tabs = build();
      final Component field = component(tabs, KEY_EXECUTABLE);

      balloons.clear();
      stickyDiann(new NoteConfigDiann("<path to DiaNN.exe>", "N/A", new ValidationException(
          "\"<path to DiaNN.exe>\" is not a path to the DIA-NN executable & cannot be run."), false));
      final MessageBalloon shown = balloonOn(field);
      Assert.assertEquals(DiannPanel.TIP_DIANN_BIN, shown.topic);
      Assert.assertEquals("\"&lt;path to DiaNN.exe&gt;\" is not a path to the DIA-NN executable "
          + "&amp; cannot be run.", shown.html);
      Assert.assertFalse("a headless run that does not use DIA-NN must go on", shown.exitHeadless);

      for (NoteConfigDiann note : new NoteConfigDiann[] {
          new NoteConfigDiann("DiaNN.exe", "2.2.0", null, true), new NoteConfigDiann()}) {
        balloons.clear();
        stickyDiann(note);
        assertBalloonClosed(note.toString());
      }
    } finally {
      restore(previous, previousPrediction);
    }
  }

  /**
   * When the GUI starts, the cached DIA-NN executable is checked while the UI cache loads, before
   * the balloons' subscriber ({@code Notifications}) is registered, in the same pass of the event
   * queue: the balloon still reaches it.
   */
  @Test
  public void theCachedExecutablesBalloonReachesASubscriberRegisteredAfterTheCheck() throws Exception {
    final NoteConfigDiann previous = Bus.getStickyEvent(NoteConfigDiann.class);
    final NoteConfigTransferLearning previousPrediction =
        Bus.getStickyEvent(NoteConfigTransferLearning.class);
    try {
      final JTabbedPane tabs = build();
      final DiannPanel panel = diannPanel(tabs);
      final Component field = component(tabs, KEY_EXECUTABLE);
      final String missing = Paths.get("no-such-folder", "DiaNN.exe").toAbsolutePath().toString();
      final Map<String, String> cache = Collections.singletonMap(KEY_EXECUTABLE, missing);

      Bus.unregister(this);
      balloons.clear();
      SwingUtilities.invokeAndWait(() -> {
        FragpipeCacheUtils.tabPaneFromMap(tabs, cache);
        panel.on(new MessageUiRevalidate(true, true));
        Bus.register(this);
      });
      drain();

      final String html = balloonOn(field).html;
      Assert.assertTrue(html, html.contains(missing) && html.contains("does not exist"));
    } finally {
      restore(previous, previousPrediction);
    }
  }

  /**
   * An edit of the DIA-NN executable's field is checked when the field loses focus, and what was
   * found is posted, with the balloon; leaving the field without an edit checks nothing.
   */
  @Test
  public void anEditedExecutableIsCheckedWhenTheFieldLosesFocus() throws Exception {
    final NoteConfigDiann previous = Bus.getStickyEvent(NoteConfigDiann.class);
    final NoteConfigTransferLearning previousPrediction =
        Bus.getStickyEvent(NoteConfigTransferLearning.class);
    try {
      final JTabbedPane tabs = build();
      final JTextField field = (JTextField) component(tabs, KEY_EXECUTABLE);
      stickyDiann("2.2.0");

      editAndLeave(field, null);
      Assert.assertEquals("no edit, no check", "2.2.0", Bus.getStickyEvent(NoteConfigDiann.class).version);

      final String missing = Paths.get("no-such-folder", "DiaNN.exe").toAbsolutePath().toString();
      balloons.clear();
      editAndLeave(field, missing);
      final NoteConfigDiann checked = Bus.getStickyEvent(NoteConfigDiann.class);
      Assert.assertEquals(missing, checked.path);
      Assert.assertFalse(checked.isValid());
      Assert.assertTrue(String.valueOf(checked.ex), checked.ex instanceof ValidationException);
      Assert.assertTrue(balloonOn(field).html.contains(missing));

      balloons.clear();
      editAndLeave(field, "");
      final NoteConfigDiann notSet = Bus.getStickyEvent(NoteConfigDiann.class);
      Assert.assertNull(notSet.path);
      Assert.assertNull(notSet.ex);
      assertBalloonClosed("DIA-NN not set");
    } finally {
      restore(previous, previousPrediction);
    }
  }

  /**
   * A workflow that turns plexDIA on while the DIA panel is greyed out lays out the plex settings as
   * plexDIA, once the panel comes back: they follow the plex box's selection, not its enablement.
   */
  @Test
  public void plexDiaLoadedWhileGreyedOutLaysOutThePlexSettings() throws Exception {
    final JTabbedPane tabs = build();
    load(tabs, "dia.run-dia-quant", "true", "diann.run-diann", "true", "diann.skip-quant", "false",
        "diann.run-dia-plex", "false");
    diaInput(false);
    load(tabs, "diann.run-dia-plex", "true");
    diaInput(true);
    Assert.assertTrue(component(tabs, "diann.light").isEnabled());
    Assert.assertTrue(component(tabs, "diann.heavy").isEnabled());
    Assert.assertFalse(component(tabs, "diann.library").isEnabled());
  }

  /**
   * The MSstats box is offered only for DIA-NN before 2.0, and is live only without plexDIA.
   * Turning plexDIA off must not bring the box back for DIA-NN 2.x, where it is hidden, and where
   * checking it would add {@code --export-quant}.
   */
  @Test
  public void theMsstatsBoxFollowsTheDiannVersionAndPlexDiaTogether() throws Exception {
    final NoteConfigDiann previous = Bus.getStickyEvent(NoteConfigDiann.class);
    final NoteConfigTransferLearning previousPrediction =
        Bus.getStickyEvent(NoteConfigTransferLearning.class);
    try {
      // No predicted library: it hides the box too, whatever the version.
      SwingUtilities.invokeAndWait(() -> Bus.postSticky(new NoteConfigTransferLearning(false, 0)));
      final JTabbedPane tabs = build();
      load(tabs, "dia.run-dia-quant", "true", "diann.run-diann", "true", "diann.skip-quant", "false",
          "diann.generate-msstats", "true", "diann.run-dia-plex", "false");

      stickyDiann("2.2.0");
      load(tabs, "diann.run-dia-plex", "true");
      load(tabs, "diann.run-dia-plex", "false");
      diaInput(true);
      Assert.assertFalse("DIA-NN 2.x after plexDIA off", component(tabs, MSSTATS).isEnabled());
      Assert.assertFalse(component(tabs, MSSTATS).isVisible());

      stickyDiann("1.9.2");
      Assert.assertTrue("DIA-NN 1.9", component(tabs, MSSTATS).isEnabled());
      Assert.assertTrue(component(tabs, MSSTATS).isVisible());
      load(tabs, "diann.run-dia-plex", "true");
      Assert.assertFalse("DIA-NN 1.9 with plexDIA", component(tabs, MSSTATS).isEnabled());
      load(tabs, "diann.run-dia-plex", "false");
      Assert.assertTrue("DIA-NN 1.9 after plexDIA off", component(tabs, MSSTATS).isEnabled());
    } finally {
      restore(previous, previousPrediction);
    }
  }

  /**
   * Every built-in workflow, and the example job's, holds exactly the FragDIA keys the tab saves:
   * a key the panel no longer has would be ignored on a load, and a key the workflow lacks would
   * leave the panel's previous value in place.
   */
  @Test
  public void theShippedWorkflowsHoldExactlyTheFragDiaKeysTheTabSaves() throws Exception {
    final JTabbedPane tabs = build();
    final Map<String, String> saved = new LinkedHashMap<>();
    SwingUtilities.invokeAndWait(() -> saved.putAll(FragpipeCacheUtils.tabPaneToMap(tabs, false)));
    final Set<String> expected = saved.keySet().stream().filter(k -> k.startsWith("fragdia."))
        .collect(Collectors.toCollection(TreeSet::new));
    Assert.assertFalse(expected.isEmpty());

    final List<Path> workflows = new ArrayList<>();
    for (String folder : new String[] {"workflows", "jobs"}) {
      final Path dir = Paths.get("..", folder);
      Assume.assumeTrue("no " + folder + " folder next to the GUI project", Files.isDirectory(dir));
      try (Stream<Path> s = Files.list(dir)) {
        s.filter(p -> p.toString().endsWith(".workflow")).sorted().forEach(workflows::add);
      }
    }
    Assert.assertFalse(workflows.isEmpty());
    for (Path wf : workflows) {
      final Set<String> keys = Files.readAllLines(wf, StandardCharsets.UTF_8).stream()
          .filter(l -> l.startsWith("fragdia.")).map(l -> l.substring(0, l.indexOf('=')))
          .collect(Collectors.toCollection(TreeSet::new));
      Assert.assertEquals(wf.toString(), expected, keys);
    }
  }

  /**
   * FragDIA's two-pass library refinement does not follow the Predicted Library step, whose note
   * DIA-NN's MBR does follow: it starts checked, also when the note says the step is off, as it
   * does when the GUI starts, and keeps what a load or the user gave it whatever the note says
   * later.
   */
  @Test
  public void fragDiasTwoPassDoesNotFollowThePredictedLibraryStep() throws Exception {
    final NoteConfigDiann previous = Bus.getStickyEvent(NoteConfigDiann.class);
    final NoteConfigTransferLearning previousPrediction =
        Bus.getStickyEvent(NoteConfigTransferLearning.class);
    try {
      SwingUtilities.invokeAndWait(() -> Bus.postSticky(new NoteConfigTransferLearning(false, 0)));
      final JTabbedPane tabs = build();
      Assert.assertTrue("fragdia.two-pass", box(tabs, "fragdia.two-pass").isSelected());

      final NoteConfigTransferLearning[] notes = {
          new NoteConfigTransferLearning(true, PredSpecLibPanel.PEPTIDES_FROM_FASTA),
          new NoteConfigTransferLearning(true, PredSpecLibPanel.PEPTIDES_FROM_SEARCH),
          new NoteConfigTransferLearning(false, PredSpecLibPanel.PEPTIDES_FROM_FASTA)};
      for (String value : new String[] {"true", "false"}) {
        load(tabs, "fragdia.two-pass", value);
        for (NoteConfigTransferLearning note : notes) {
          SwingUtilities.invokeAndWait(() -> Bus.postSticky(note));
          drain();
          final String c = "loaded " + value + ", then prediction " + note.isRunPrediction()
              + " with peptide source " + note.peptidesToPredict;
          // The note reached the panels: DIA-NN's MBR follows it.
          Assert.assertEquals(c + ": diann.mbr",
              note.isRunPrediction()
                  && note.peptidesToPredict == PredSpecLibPanel.PEPTIDES_FROM_FASTA,
              box(tabs, "diann.mbr").isSelected());
          Assert.assertEquals(c + ": fragdia.two-pass", Boolean.parseBoolean(value),
              box(tabs, "fragdia.two-pass").isSelected());
        }
      }
    } finally {
      restore(previous, previousPrediction);
    }
  }

  /** A fresh tab, in a tab pane as FragPipe holds it, with its queued initial syncs drained. */
  private static JTabbedPane build() throws Exception {
    final JTabbedPane[] holder = new JTabbedPane[1];
    SwingUtilities.invokeAndWait(() -> {
      holder[0] = new JTabbedPane();
      holder[0].addTab(TabQuant.TAB_NAME, new TabQuant());
    });
    drain();
    return holder[0];
  }

  /** Sets the values in the given order, then drains the passes enablement is applied on. */
  private static void load(JTabbedPane tabs, String... keyValues) throws Exception {
    final Map<String, String> values = new LinkedHashMap<>();
    for (int i = 0; i < keyValues.length; i += 2) {
      values.put(keyValues[i], keyValues[i + 1]);
    }
    SwingUtilities.invokeAndWait(() -> FragpipeCacheUtils.tabPaneFromMap(tabs, values));
    drain();
  }

  /** Posts what the Workflow tab posts when the input files change, as it does, on the EDT. */
  private static void diaInput(boolean hasDiaOrDiaQuant) throws Exception {
    SwingUtilities.invokeAndWait(() -> Bus.post(new NoteConfigDiaQuant(hasDiaOrDiaQuant)));
    drain();
  }

  /** Posts what the tab posts for a usable or unusable DIA-NN executable. */
  private static void diannBinary(boolean usable) throws Exception {
    final NoteConfigDiann note = usable
        ? new NoteConfigDiann("DiaNN.exe", "2.2.0", null, true)
        : new NoteConfigDiann("DiaNN.exe", "N/A", null, false);
    SwingUtilities.invokeAndWait(() -> Bus.post(note));
    drain();
  }

  /** Posts a usable DIA-NN of the given version sticky, as the tab does. */
  private static void stickyDiann(String version) throws Exception {
    stickyDiann(new NoteConfigDiann("DiaNN.exe", version, null, true));
  }

  /** Posts {@code note} sticky, as the tab does, then drains the balloon it queues. */
  private static void stickyDiann(NoteConfigDiann note) throws Exception {
    SwingUtilities.invokeAndWait(() -> Bus.postSticky(note));
    drain();
  }

  /**
   * The last balloon posted on {@code field}, of which there must be one. Every DIA-NN panel built
   * in this JVM posts its own, on its own field.
   */
  private MessageBalloon balloonOn(Component field) {
    final List<MessageBalloon> on = balloons.stream().filter(b -> b.parent == field)
        .collect(Collectors.toList());
    Assert.assertFalse("no balloon on the DIA-NN executable: " + balloons, on.isEmpty());
    return on.get(on.size() - 1);
  }

  /** The DIA-NN executable's balloon was closed since {@link #balloons} was cleared, and not opened. */
  private void assertBalloonClosed(String what) {
    final List<MessageBalloon> diann = balloons.stream()
        .filter(b -> DiannPanel.TIP_DIANN_BIN.equals(b.topic)).collect(Collectors.toList());
    Assert.assertFalse(what + ": the balloon was not closed", diann.isEmpty());
    for (MessageBalloon b : diann) {
      // a balloon message with nothing to show is how Notifications.tryClose asks for a close
      Assert.assertNull(what + ": " + b, b.parent);
      Assert.assertNull(what + ": " + b, b.html);
    }
  }

  /**
   * Gives {@code field} the focus, types {@code text} in it unless it is null, and takes the focus
   * away, as the field's edit check sees it: the listeners are called directly, since the test's
   * window may not hold the focus to give.
   */
  private static void editAndLeave(JTextField field, String text) throws Exception {
    final List<FocusListener> checks = Arrays.stream(field.getFocusListeners())
        .filter(l -> l instanceof ContentChangedFocusAdapter).collect(Collectors.toList());
    Assert.assertFalse("the field does not check its edits", checks.isEmpty());
    SwingUtilities.invokeAndWait(() -> {
      checks.forEach(l -> l.focusGained(new FocusEvent(field, FocusEvent.FOCUS_GAINED)));
      if (text != null) {
        field.setText(text);
      }
      checks.forEach(l -> l.focusLost(new FocusEvent(field, FocusEvent.FOCUS_LOST)));
    });
    drain();
  }

  /** Puts back the notes a test changed, removing those that were not on the bus. */
  private static void restore(NoteConfigDiann previous, NoteConfigTransferLearning previousPrediction)
      throws Exception {
    SwingUtilities.invokeAndWait(() -> {
      if (previous == null) {
        Bus.removeStickyEvent(NoteConfigDiann.class);
      } else {
        Bus.postSticky(previous);
      }
      if (previousPrediction == null) {
        Bus.removeStickyEvent(NoteConfigTransferLearning.class);
      } else {
        Bus.postSticky(previousPrediction);
      }
    });
    drain();
  }

  private static DiannPanel diannPanel(JTabbedPane tabs) {
    final DiannPanel d = (DiannPanel) SwingUtilities.getAncestorOfClass(DiannPanel.class,
        component(tabs, "diann.run-diann"));
    Assert.assertNotNull(d);
    return d;
  }

  /** The text of the DIA-NN panel's version line. */
  private static String versionLine(JTabbedPane tabs) throws Exception {
    final String[] text = new String[1];
    SwingUtilities.invokeAndWait(() -> text[0] = findVersionLine(diannPanel(tabs)));
    Assert.assertNotNull("no DIA-NN version line", text[0]);
    return text[0];
  }

  /** The shown text, not the HTML, of the first pane under {@code c} that holds "DIA-NN version:". */
  private static String findVersionLine(Container c) {
    for (Component child : c.getComponents()) {
      if (child instanceof HtmlStyledJEditorPane) {
        final Document doc = ((HtmlStyledJEditorPane) child).getDocument();
        try {
          final String text = doc.getText(0, doc.getLength());
          if (text.contains("DIA-NN version:")) {
            return text;
          }
        } catch (BadLocationException e) {
          throw new IllegalStateException(e);
        }
      }
      if (child instanceof Container) {
        final String found = findVersionLine((Container) child);
        if (found != null) {
          return found;
        }
      }
    }
    return null;
  }

  /** Whether the settings that differ by DIA-NN version are laid out as for DIA-NN 2.x or as for 1.8. */
  private static void assertLaidOutForDiann2(JTabbedPane tabs, boolean diann2) {
    Assert.assertEquals(diann2, component(tabs, "diann.quantification-strategy-2").isVisible());
    Assert.assertEquals(!diann2, component(tabs, "diann.quantification-strategy").isVisible());
    Assert.assertEquals(diann2, component(tabs, "diann.channel-normalization-strategy").isVisible());
    Assert.assertEquals(!diann2, component(tabs, MSSTATS).isVisible());
  }

  /** The DIA panel, found from a control inside it: its run checkbox sits above it, on the Quant tab's page. */
  private static DiaQuantification diaQuant(JTabbedPane tabs) {
    final DiaQuantification d = (DiaQuantification) SwingUtilities.getAncestorOfClass(
        DiaQuantification.class, component(tabs, "fragdia.run-fragdia"));
    Assert.assertNotNull(d);
    return d;
  }

  private static boolean enabledOnEdt(Component c) throws Exception {
    final boolean[] enabled = new boolean[1];
    SwingUtilities.invokeAndWait(() -> enabled[0] = c.isEnabled());
    return enabled[0];
  }

  /** Whether each named component under the panel is enabled, read on the EDT. */
  private static Map<String, Boolean> enablement(DiaQuantification diaQuant) throws Exception {
    final Map<String, Boolean> m = new TreeMap<>();
    SwingUtilities.invokeAndWait(() -> SwingUtils.mapComponentsByName(diaQuant, true)
        .forEach((name, c) -> m.put(name, c.isEnabled())));
    Assert.assertFalse(m.isEmpty());
    return m;
  }

  private static void drain() throws Exception {
    for (int i = 0; i < 4; i++) {
      SwingUtilities.invokeAndWait(() -> {});
    }
  }

  private static void assertBox(JTabbedPane tabs, String state, boolean selected, boolean enabled) {
    final AbstractButton box = box(tabs);
    Assert.assertEquals(state + ": shown", selected, box.isSelected());
    Assert.assertEquals(state + ": enabled", enabled, box.isEnabled());
  }

  private static AbstractButton box(JTabbedPane tabs) {
    return box(tabs, BOX);
  }

  private static AbstractButton box(JTabbedPane tabs, String name) {
    return (AbstractButton) component(tabs, name);
  }

  private static Component component(JTabbedPane tabs, String name) {
    final Component c = SwingUtils.mapComponentsByName(tabs, true).get(name);
    Assert.assertNotNull("no component named " + name, c);
    return c;
  }
}
