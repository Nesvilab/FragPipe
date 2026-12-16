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
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import javax.swing.border.Border;
import javax.swing.border.TitledBorder;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.messages.MessageIsUmpireRun;
import org.nesvilab.fragpipe.messages.MessageLcmsClearFiles;
import org.nesvilab.fragpipe.messages.MessageLoadUi;
import org.nesvilab.fragpipe.messages.MessageUiRevalidate;
import org.nesvilab.fragpipe.messages.NoteConfigDiaQuant;
import org.nesvilab.fragpipe.messages.NoteConfigDiann;
import org.nesvilab.fragpipe.messages.NoteConfigFragDia;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.messages.NoteConfigPredictedLibraryDecoys;
import org.nesvilab.fragpipe.messages.NoteConfigTmtI;
import org.nesvilab.fragpipe.messages.NoteConfigTransferLearning;
import org.nesvilab.fragpipe.messages.NoteConfigUmpire;
import org.nesvilab.fragpipe.tools.ionquant.QuantPanelLabelfree;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.fragpipe.tools.umpire.UmpirePanel;
import org.nesvilab.fragpipe.util.BatchRun;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.nesvilab.utils.swing.TextConsole;

/**
 * The Quant tab holds DDA MS1, DDA isobaric and DIA quantification, one sub-tab each, titled with the method over
 * the tool that runs it; the DIA sub-tab names the engine picked on its page. Each page starts with its step's run
 * checkbox, the panel's own run control moved out of the panel, which keeps its saved key; the panel greys out while
 * the box is unchecked. At most one step runs: checking one box unchecks the others, and with none checked nothing
 * runs. Picking a sub-tab only shows its page, and checking a box never changes the shown sub-tab; a load shows the
 * sub-tab of the step it turns on. A step that cannot run here keeps its sub-tab, its page greys out, and its box can
 * be unchecked but not checked. A workflow that turns on more than one step is not loaded; the settings saved from the
 * last session keep the most specific step.
 */
public class TabQuantTest {

  private static final int MS1 = 0;
  private static final int ISOBARIC = 1;
  private static final int DIA = 2;
  private static final int STEPS = 3;
  private static final String[] METHODS = {"DDA MS1", "DDA Isobaric", "DIA"};
  private static final String[] TOOLS = {"IonQuant", "TMT-Integrator", "FragDIA"};
  private static final String[] BOXES = {"Run IonQuant", "Run TMT-Integrator",
      "Run DIA Analysis"};
  private static final String[] KEYS = {"quantitation.run-label-free-quant", "tmtintegrator.run-tmtintegrator",
      "dia.run-dia-quant"};
  private static final String[] DESCRIPTIONS = {
      "Label-free or MS1-labeling quantification of DDA data from precursor intensities.",
      "TMT or iTRAQ quantification of DDA data from reporter ion intensities.",
      "Quantify DIA data with FragDIA or DIA-NN."};
  private static final String ONE_STEP_ONLY = "Only one quantification step runs: checking this one unchecks the"
      + " others.";
  private static final String[] REASONS = {"Unavailable while DIA-Umpire runs in the DIA Pseudo MS2 tab.",
      "Unavailable: the input files include DIA, DIA-Lib, GPF-DIA or DDA+ data, and isobaric quantification reads"
          + " DDA data only.",
      "Unavailable: no input file has data type DIA or DIA-Quant. Set one in the Workflow tab."};

  @Rule
  public final TemporaryFolder folder = new TemporaryFolder();

  /**
   * What the Config tab found about each tool the panels run, which greys out the parts of a panel that need a tool it
   * found not valid: another test that builds the Config tab leaves its findings on the bus. Each is taken off before
   * the test, so the panels start as in a fresh FragPipe, and put back after it.
   */
  private static final List<Class<?>> STICKIES = List.of(NoteConfigIonQuant.class, NoteConfigTmtI.class,
      NoteConfigDiaQuant.class, NoteConfigDiann.class, NoteConfigFragDia.class, NoteConfigTransferLearning.class,
      NoteConfigPredictedLibraryDecoys.class);

  private final List<Object> posted = new CopyOnWriteArrayList<>();
  private final Map<Class<?>, Object> previous = new HashMap<>();
  /** The tabs the test built: each registers on the bus, and is taken off it after the test. */
  private static final List<TabQuant> BUILT = new CopyOnWriteArrayList<>();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Before
  public void listen() {
    for (Class<?> c : STICKIES) {
      previous.put(c, Bus.removeStickyEvent(c));
    }
    Bus.register(this);
  }

  @After
  public void stopListening() throws Exception {
    Bus.unregister(this);
    SwingUtilities.invokeAndWait(() -> {
      for (TabQuant tab : BUILT) {
        if (Bus.isRegistered(tab)) {
          Bus.unregister(tab);
        }
      }
    });
    BUILT.clear();
    for (Class<?> c : STICKIES) {
      Bus.removeStickyEvent(c);
      if (previous.get(c) != null) {
        Bus.postSticky(previous.get(c));
      }
    }
  }

  @Subscribe
  public void on(MessageLoadUi m) {
    posted.add(m);
  }

  @Subscribe
  public void on(MessageLcmsClearFiles m) {
    posted.add(m);
  }

  /**
   * Checking a step's box runs exactly that step and unchecks the others; unchecking it runs nothing. The shown
   * sub-tab stays where it was throughout.
   */
  @Test
  public void checkingAStepRunsItAndUnchecksTheOthers() throws Exception {
    final TabQuant tab = buildTab();
    for (int checked : new int[] {MS1, ISOBARIC, DIA, DIA, MS1}) {
      check(tab, checked, true);
      assertOnlyChecked(tab, checked);
      assertEquals(METHODS[checked] + " checked: the shown sub-tab stays", MS1, shownStep(tab));
    }
    check(tab, MS1, false);
    assertOnlyChecked(tab, -1);
    assertEquals(MS1, shownStep(tab));
  }

  /**
   * The tab is on the bus, where every load ends by posting {@code MessageUiRevalidate}: that is how a load reaches
   * {@link TabQuant#on(MessageUiRevalidate)}, which the other tests call directly.
   */
  @Test
  public void theTabListensForTheEndOfEveryLoad() throws Exception {
    final TabQuant tab = buildTab();
    assertTrue(Bus.isRegistered(tab));
  }

  /** Picking a sub-tab shows its page and nothing else: no box changes, and the checked step still runs. */
  @Test
  public void pickingASubTabOnlyShowsItsPage() throws Exception {
    final TabQuant tab = buildTab();
    check(tab, ISOBARIC, true);
    for (int picked : new int[] {DIA, MS1, ISOBARIC, DIA}) {
      settle(() -> tab.getTabsSteps().setSelectedIndex(picked));
      assertEquals(picked, shownStep(tab));
      assertOnlyChecked(tab, ISOBARIC);
    }
  }

  /**
   * The sub-tabs, DDA MS1, DDA Isobaric and DIA, are the tab's strip, outside any scroll pane, so they stay in view.
   * Each step's page scrolls on its own and holds its run checkbox above its panel, outside the panel, so the box
   * stays live when the whole panel greys out.
   */
  @Test
  public void eachPageScrollsAndHoldsItsCheckboxAboveItsPanel() throws Exception {
    final TabQuant tab = buildTab();
    final JTabbedPane tabs = tab.getTabsSteps();
    final JPanel[] panels = panels(tab);
    final AbstractButton[] boxes = tab.getCheckboxes();
    assertSame("the sub-tabs are in the tab itself", tab, tabs.getParent());
    assertEquals(STEPS, tabs.getTabCount());
    for (int step = 0; step < STEPS; step++) {
      final Component page = tabs.getComponentAt(step);
      assertTrue(METHODS[step] + " page scrolls", page instanceof JScrollPane);
      assertTrue(METHODS[step] + " page holds its panel", SwingUtilities.isDescendingFrom(panels[step], page));
      assertTrue(METHODS[step] + " page holds its checkbox", SwingUtilities.isDescendingFrom(boxes[step], page));
      for (int p = 0; p < STEPS; p++) {
        assertFalse(BOXES[step] + " is not inside the " + METHODS[p] + " panel",
            SwingUtilities.isDescendingFrom(boxes[step], panels[p]));
      }
      final List<Component> onPage = PanelTestSupport.descendants((Container) page);
      assertTrue(BOXES[step] + " comes before its panel", onPage.indexOf(boxes[step]) < onPage.indexOf(panels[step]));
      assertTrue(BOXES[step] + " is shown", boxes[step].isVisible() && boxes[step].getParent().isVisible());
    }
  }

  /**
   * Each sub-tab names its method over the tool that runs it, as the Special Reports tab's sub-tabs do, with its
   * step's description as the tooltip. The checkboxes read "Run ... Quantification", keep the saved keys, and their
   * tooltips add that only one step runs.
   */
  @Test
  public void theSubTabsNameTheMethodOverTheTool() throws Exception {
    final TabQuant tab = buildTab();
    final JTabbedPane tabs = tab.getTabsSteps();
    final AbstractButton[] boxes = tab.getCheckboxes();
    for (int step = 0; step < STEPS; step++) {
      assertEquals(SubTabStrip.title(tabs, METHODS[step], TOOLS[step]), tabs.getTitleAt(step));
      assertTrue(tabs.getTitleAt(step),
          tabs.getTitleAt(step).startsWith("<html><center><b>" + METHODS[step] + "</b><br>"));
      assertEquals(METHODS[step] + " tooltip", DESCRIPTIONS[step], tabs.getToolTipTextAt(step));
      assertEquals(BOXES[step], boxes[step].getText());
      assertEquals(KEYS[step], boxes[step].getName());
      assertEquals(DESCRIPTIONS[step] + " " + ONE_STEP_ONLY, boxes[step].getToolTipText());
    }
  }

  /** The DIA sub-tab names the engine picked on its page, FragDIA or DIA-NN, whether picked by hand or by a load. */
  @Test
  public void theDiaSubTabNamesTheEnginePickedOnItsPage() throws Exception {
    final JTabbedPane pane = buildPane();
    final TabQuant tab = (TabQuant) pane.getComponentAt(0);
    final JTabbedPane tabs = tab.getTabsSteps();
    final AbstractButton diann = tab.getPanelDia().getPanelDiann().getCheckRun();
    final AbstractButton fragDia = tab.getPanelDia().getPanelFragDia().getCheckRun();
    assertEquals("FragDIA is the default", SubTabStrip.title(tabs, "DIA", "FragDIA"), tabs.getTitleAt(DIA));

    settle(() -> diann.setSelected(true));
    assertEquals(SubTabStrip.title(tabs, "DIA", "DIA-NN"), tabs.getTitleAt(DIA));
    settle(() -> fragDia.setSelected(true));
    assertEquals(SubTabStrip.title(tabs, "DIA", "FragDIA"), tabs.getTitleAt(DIA));

    load(pane, "fragdia.run-fragdia", "false", "diann.run-diann", "true");
    assertEquals(SubTabStrip.title(tabs, "DIA", "DIA-NN"), tabs.getTitleAt(DIA));
    load(pane, "diann.run-diann", "false", "fragdia.run-fragdia", "true");
    assertEquals(SubTabStrip.title(tabs, "DIA", "FragDIA"), tabs.getTitleAt(DIA));
  }

  /** A fresh tab runs no quantification and shows DDA MS1; every box can be checked. */
  @Test
  public void aFreshTabRunsNoQuantification() throws Exception {
    final TabQuant tab = buildTab();
    assertOnlyChecked(tab, -1);
    assertEquals(MS1, shownStep(tab));
    for (AbstractButton box : tab.getCheckboxes()) {
      assertTrue(box.getText() + " can be checked", box.isEnabled());
    }
  }

  /**
   * While a step's box is unchecked, every control on its panel greys out, the DIA engine radios included, but the
   * box stays live; checking it brings the panel back.
   */
  @Test
  public void anUncheckedStepGreysOutItsPanelButNotItsCheckbox() throws Exception {
    final TabQuant tab = buildTab();
    final JPanel[] panels = panels(tab);
    final AbstractButton[] boxes = tab.getCheckboxes();
    for (int step = 0; step < STEPS; step++) {
      final List<String> live = liveButtons(panels[step]);
      assertEquals(METHODS[step] + " unchecked: no control on its panel is live", List.of(), live);
      assertTrue(BOXES[step] + " stays live", boxes[step].isEnabled());
    }
    assertFalse(tab.getPanelMs1().isIonQuantEnabled());

    for (int step = 0; step < STEPS; step++) {
      check(tab, step, true);
      assertFalse(METHODS[step] + " checked: its panel is live again", liveButtons(panels[step]).isEmpty());
    }
    check(tab, MS1, true);
    assertTrue(tab.getPanelMs1().isIonQuantEnabled());
    check(tab, DIA, true);
    assertTrue(tab.getPanelDia().getPanelFragDia().getCheckRun().isEnabled());
    assertTrue(tab.getPanelDia().getPanelDiann().getCheckRun().isEnabled());
  }

  /** No panel carries a title of its own: its sub-tab names it. */
  @Test
  public void noPanelRepeatsItsSubTabsTitle() throws Exception {
    final TabQuant tab = buildTab();
    for (int step = 0; step < STEPS; step++) {
      final Border border = panels(tab)[step].getBorder();
      assertFalse(METHODS[step] + " panel has no title", border instanceof TitledBorder);
    }
  }

  /**
   * A load shows the sub-tab of the step it turns on, and saving writes the three keys with their values. A load
   * that turns every step off, or that turns off the checked one, checks nothing and leaves the shown sub-tab, as does
   * checking a box by hand.
   */
  @Test
  public void aLoadShowsTheSubTabOfTheStepItTurnsOn() throws Exception {
    final JTabbedPane pane = buildPane();
    final TabQuant tab = (TabQuant) pane.getComponentAt(0);
    available(tab);
    settle(() -> tab.getTabsSteps().setSelectedIndex(DIA));

    loadWorkflow(pane, tab, KEYS[MS1], "false", KEYS[ISOBARIC], "true", KEYS[DIA], "false");
    assertOnlyChecked(tab, ISOBARIC);
    assertEquals(ISOBARIC, shownStep(tab));
    final Map<String, String> saved = FragpipeCacheUtils.tabPaneToMap(pane, false);
    assertEquals("false", saved.get(KEYS[MS1]));
    assertEquals("true", saved.get(KEYS[ISOBARIC]));
    assertEquals("false", saved.get(KEYS[DIA]));
    assertTrue("nothing is saved for None", saved.keySet().stream().noneMatch(k -> k.startsWith("quant.none")));

    loadWorkflow(pane, tab, KEYS[MS1], "false", KEYS[ISOBARIC], "false", KEYS[DIA], "false");
    assertOnlyChecked(tab, -1);
    assertEquals("with nothing checked, the shown sub-tab stays", ISOBARIC, shownStep(tab));

    settle(() -> tab.getTabsSteps().setSelectedIndex(MS1));
    loadWorkflow(pane, tab, KEYS[MS1], "false", KEYS[ISOBARIC], "false", KEYS[DIA], "true");
    assertOnlyChecked(tab, DIA);
    assertEquals(DIA, shownStep(tab));

    check(tab, MS1, true);
    assertOnlyChecked(tab, MS1);
    assertEquals("checking a box by hand leaves the shown sub-tab", DIA, shownStep(tab));

    loadWorkflow(pane, tab, KEYS[DIA], "false");
    assertOnlyChecked(tab, MS1);
    assertEquals(MS1, shownStep(tab));
    settle(() -> tab.getTabsSteps().setSelectedIndex(ISOBARIC));
    loadWorkflow(pane, tab, KEYS[MS1], "false");
    assertOnlyChecked(tab, -1);
    assertEquals(ISOBARIC, shownStep(tab));
  }

  /** A load turning on one step over another that is checked leaves only the new one checked, and shows its sub-tab. */
  @Test
  public void aLoadOverACheckedStepLeavesOnlyTheStepItTurnsOn() throws Exception {
    final JTabbedPane pane = buildPane();
    final TabQuant tab = (TabQuant) pane.getComponentAt(0);
    available(tab);
    for (int before = 0; before < STEPS; before++) {
      for (int after = 0; after < STEPS; after++) {
        check(tab, before, true);
        final String[] keyValues = new String[2 * STEPS];
        int i = 0;
        keyValues[i++] = KEYS[after];
        keyValues[i++] = "true";
        for (int step = 0; step < STEPS; step++) {
          if (step != after) {
            keyValues[i++] = KEYS[step];
            keyValues[i++] = "false";
          }
        }
        loadWorkflow(pane, tab, keyValues);
        assertOnlyChecked(tab, after);
        assertEquals(METHODS[before] + " then " + METHODS[after], after, shownStep(tab));
      }
    }
  }

  /**
   * A step that cannot run here (DIA-Umpire for DDA MS1, input other than DDA for DDA isobaric, no DIA input for DIA)
   * keeps its sub-tab, which shows its description as before. While unchecked, its box cannot be checked and says
   * why after its tooltip; once the step can run again, the box comes back with its own tooltip.
   */
  @Test
  public void anUncheckedStepThatCannotRunCannotBeChecked() throws Exception {
    for (int step = 0; step < STEPS; step++) {
      final TabQuant tab = buildTab();
      final JTabbedPane tabs = tab.getTabsSteps();
      final AbstractButton box = tab.getCheckboxes()[step];
      unavailable(tab, step, true);
      assertFalse(METHODS[step] + " cannot be checked", box.isEnabled());
      assertTrue(METHODS[step] + " sub-tab can still be picked", tabs.isEnabledAt(step));
      final String tooltip = DESCRIPTIONS[step] + " " + ONE_STEP_ONLY;
      assertEquals(METHODS[step] + " says why", "<html>" + tooltip + "<br/>" + REASONS[step], box.getToolTipText());
      assertEquals(METHODS[step] + " sub-tab keeps its description", DESCRIPTIONS[step], tabs.getToolTipTextAt(step));
      final int shown = step;
      settle(() -> tabs.setSelectedIndex(shown));
      assertEquals(METHODS[step] + " page can be shown", step, shownStep(tab));

      unavailable(tab, step, false);
      assertTrue(METHODS[step] + " can be checked again", box.isEnabled());
      assertEquals(tooltip, box.getToolTipText());
    }
  }

  /**
   * A checked step that turns out unable to run stays live, so it can be unchecked: its box stays enabled and checked,
   * its panel greys out, and the step does not run. Once unchecked, the box cannot be checked again, and the sub-tab
   * can still be picked.
   */
  @Test
  public void aCheckedStepThatCannotRunStaysLiveToBeUnchecked() throws Exception {
    for (int step = 0; step < STEPS; step++) {
      final TabQuant tab = buildTab();
      final JTabbedPane tabs = tab.getTabsSteps();
      final AbstractButton box = tab.getCheckboxes()[step];
      final JPanel panel = panels(tab)[step];
      check(tab, step, true);
      unavailable(tab, step, true);
      assertTrue(METHODS[step] + " can be unchecked", box.isEnabled());
      assertTrue(METHODS[step] + " sub-tab stays enabled", tabs.isEnabledAt(step));
      assertFalse(METHODS[step] + " panel greys out", panel.isEnabled());
      assertFalse(METHODS[step] + " does not run", isRun(tab, step));
      assertTrue("the box stays checked", box.isSelected());

      check(tab, step, false);
      assertFalse(METHODS[step] + " cannot be checked again", box.isEnabled());
      assertTrue(METHODS[step] + " sub-tab stays enabled once unchecked", tabs.isEnabledAt(step));
    }
  }

  /**
   * With no DIA input, a notice beside "Run DIA Analysis" says why the page is greyed out, checked or not; it
   * sits in the bar with the box, outside the greyed-out panel, so it stays live. It is hidden at startup, before the
   * Workflow tab has looked at any file, and once DIA input is loaded.
   */
  @Test
  public void noDiaInputShowsANoticeBesideTheDiaBox() throws Exception {
    for (boolean checked : new boolean[] {false, true}) {
      final TabQuant tab = buildTab();
      final JLabel notice = tab.getPanelDia().getNoDiaNotice();
      final AbstractButton box = tab.getCheckboxes()[DIA];
      assertFalse("hidden at startup", notice.isVisible());
      assertSame("beside the box", box.getParent(), notice.getParent());
      assertFalse("outside the panel", SwingUtilities.isDescendingFrom(notice, tab.getPanelDia()));

      check(tab, DIA, checked);
      unavailable(tab, DIA, true);
      assertTrue("checked=" + checked + ": shown", notice.isVisible());
      assertTrue("checked=" + checked + ": live", notice.isEnabled());
      assertEquals("No DIA data loaded: set an input file's data type to DIA or DIA-Quant in the Workflow tab.",
          notice.getText());
      for (int other : new int[] {MS1, ISOBARIC}) {
        assertFalse(METHODS[other] + " bar has no notice",
            SwingUtilities.isDescendingFrom(notice, tab.getCheckboxes()[other].getParent()));
      }

      unavailable(tab, DIA, false);
      assertFalse("checked=" + checked + ": hidden once DIA input is loaded", notice.isVisible());
    }
  }

  /**
   * A checked DDA MS1 step that cannot run is skipped, not refused: the run's check that the IonQuant it uses is usable
   * leaves it out, although that IonQuant greys out with the rest of the panel.
   */
  @Test
  public void aCheckedMs1StepThatCannotRunIsNotCheckedForIonQuant() throws Exception {
    final TabQuant tab = buildTab();
    final QuantPanelLabelfree ms1 = tab.getPanelMs1();
    check(tab, MS1, true);
    assertTrue("checked: IonQuant runs", ms1.isIonQuantChecked());
    assertTrue(ms1.isIonQuantEnabled());
    assertTrue(ms1.isRunIonQuant());

    unavailable(tab, MS1, true);
    assertFalse("IonQuant greys out with the panel", ms1.isIonQuantEnabled());
    // FragpipeRun refuses the run on this condition: IonQuant checked but greyed out.
    assertFalse("the run's IonQuant check leaves the step out",
        ms1.isIonQuantChecked() && !ms1.isIonQuantEnabled());
    assertFalse(ms1.isRunIonQuant());
  }

  /**
   * DDA MS1 is ruled out while DIA-Umpire runs, not while its box is ticked: the box greys out, still ticked, when no
   * input file is DIA, DIA-Lib or GPF-DIA, and DIA-Umpire then does not run.
   */
  @Test
  public void ms1IsRuledOutWhileDiaUmpireRunsNotWhileItsBoxIsTicked() throws Exception {
    Bus.removeStickyEvent(MessageIsUmpireRun.class);
    final AtomicReference<UmpirePanel> umpire = new AtomicReference<>();
    final TabQuant tab = build(() -> {
      new ReportPanel();
      umpire.set(new UmpirePanel());
      new JPanel().add(umpire.get()); // a panel greys out with its parent, so it needs one
      return new TabQuant();
    });
    BUILT.add(tab);
    available(tab);
    try {
      final AbstractButton box = button(umpire.get(), "DIA spectrum deconvolution for non-timsTOF data");
      settle(() -> umpire.get().on(new NoteConfigUmpire(true)));
      settle(() -> {});
      assertTrue("the box is live", box.isEnabled());
      settle(() -> box.setSelected(true));
      settle(() -> {});
      assertTrue(umpire.get().isRun());
      assertFalse("ruled out while DIA-Umpire runs", tab.getCheckboxes()[MS1].isEnabled());

      settle(() -> umpire.get().on(new NoteConfigUmpire(false)));
      settle(() -> {});
      assertTrue("the box stays ticked", box.isSelected());
      assertFalse("DIA-Umpire does not run", umpire.get().isRun());
      assertTrue("DDA MS1 can be checked again", tab.getCheckboxes()[MS1].isEnabled());
    } finally {
      SwingUtilities.invokeAndWait(() -> {
        if (Bus.isRegistered(umpire.get())) {
          Bus.unregister(umpire.get());
        }
        Bus.removeStickyEvent((Object) umpire.get());
      });
      Bus.removeStickyEvent(MessageIsUmpireRun.class);
    }
  }

  /** Which quantification steps a workflow turns on, the least specific first, read as a checkbox reads its value. */
  @Test
  public void readsTheStepsAWorkflowTurnsOn() {
    assertEquals(List.of(), TabQuant.keysTurnedOn(Map.of()));
    assertEquals(List.of(), TabQuant.keysTurnedOn(Map.of(KEYS[MS1], "false", KEYS[DIA], "no")));
    assertEquals(List.of(KEYS[MS1], KEYS[DIA]),
        TabQuant.keysTurnedOn(Map.of(KEYS[DIA], "TRUE", KEYS[MS1], "true", KEYS[ISOBARIC], "false")));
  }

  /** The GUI's and a headless run's messages for a workflow that turns on two or three steps, and none for one. */
  @Test
  public void aWorkflowWithMoreThanOneStepIsRefusedWithAMessageNamingThem() {
    final Path file = Paths.get("/data/two & more.workflow");
    assertNull(TabQuant.workflowRefusal(Map.of(KEYS[DIA], "true", KEYS[MS1], "false"), file));
    assertNull(TabQuant.headlessWorkflowRefusal(Map.of(KEYS[ISOBARIC], "true"), file));
    assertFalse("one step loads without a window", TabQuant.refuseWorkflow(null, Map.of(KEYS[ISOBARIC], "true"), file));

    final Map<String, String> two = Map.of(KEYS[MS1], "true", KEYS[ISOBARIC], "true", KEYS[DIA], "false");
    assertEquals("The workflow turns on two quantification steps, <b>DDA MS1 (IonQuant)</b> and"
            + " <b>DDA Isobaric (TMT-Integrator)</b>, but the Quant tab runs only one, so the workflow was not loaded.\n"
            + "In " + file.toString().replace("&", "&amp;") + ", set only one of quantitation.run-label-free-quant,"
            + " tmtintegrator.run-tmtintegrator and dia.run-dia-quant to true.",
        TabQuant.workflowRefusal(two, file));
    assertEquals("The workflow turns on both DDA MS1 (IonQuant) and DDA Isobaric (TMT-Integrator), but only one"
            + " quantification step can run. Set only one of quantitation.run-label-free-quant,"
            + " tmtintegrator.run-tmtintegrator and dia.run-dia-quant to true in the workflow file " + file + ".",
        TabQuant.headlessWorkflowRefusal(two, file));

    final Map<String, String> three = Map.of(KEYS[MS1], "true", KEYS[ISOBARIC], "true", KEYS[DIA], "true");
    assertTrue(TabQuant.workflowRefusal(three, file).startsWith("The workflow turns on three quantification steps,"
        + " <b>DDA MS1 (IonQuant)</b>, <b>DDA Isobaric (TMT-Integrator)</b> and <b>DIA</b>, "));
    assertTrue(TabQuant.headlessWorkflowRefusal(three, file).startsWith("The workflow turns on DDA MS1 (IonQuant),"
        + " DDA Isobaric (TMT-Integrator) and DIA, but"));
  }

  /** The settings saved from the last session keep the most specific step: DIA, then DDA isobaric, then DDA MS1. */
  @Test
  public void theSavedSessionKeepsTheMostSpecificStep() {
    final Properties one = props(KEYS[MS1], "true", KEYS[ISOBARIC], "false");
    assertNull(TabQuant.keepMostSpecific(one));
    assertEquals("true", one.getProperty(KEYS[MS1]));

    final Properties ms1AndIsobaric = props(KEYS[MS1], "true", KEYS[ISOBARIC], "true", KEYS[DIA], "false");
    assertEquals("WARNING: The settings saved from the last session turn on both DDA MS1 (IonQuant) and DDA Isobaric"
            + " (TMT-Integrator), but only one quantification step can run. The Quant tab keeps DDA Isobaric"
            + " (TMT-Integrator).",
        TabQuant.keepMostSpecific(ms1AndIsobaric));
    assertEquals(List.of(KEYS[ISOBARIC]), TabQuant.keysTurnedOn(ms1AndIsobaric));

    final Properties all = props(KEYS[MS1], "true", KEYS[ISOBARIC], "true", KEYS[DIA], "true");
    assertTrue(TabQuant.keepMostSpecific(all).endsWith("The Quant tab keeps DIA."));
    assertEquals(List.of(KEYS[DIA]), TabQuant.keysTurnedOn(all));
    assertEquals("false", all.getProperty(KEYS[MS1]));
    assertEquals("false", all.getProperty(KEYS[ISOBARIC]));
  }

  /**
   * Loading a workflow file from the Workflow tab that turns on two steps loads nothing: no
   * description is shown and no load is posted. Run as headless so the error is logged rather than
   * shown in a window the test would wait on. (A workflow that loads is not tried here: loading one
   * records its folder in the user's saved settings.)
   */
  @Test
  public void theWorkflowTabLoadsNothingFromAWorkflowWithTwoSteps() throws Exception {
    final Path wf = workflow(KEYS[MS1] + "=true", KEYS[DIA] + "=true");
    final AtomicReference<String> description = new AtomicReference<>();
    posted.clear();
    asHeadless(() -> TabWorkflow.loadCustomWorkflow(null, description::set, wf, "Custom"));
    assertNull("no description is shown", description.get());
    assertTrue("nothing is loaded: " + posted, posted.isEmpty());
  }

  /**
   * Loading a job whose workflow turns on two steps loads nothing of the job: no workflow, no files,
   * and the output folder stays as it was.
   */
  @Test
  public void loadingAJobWithTwoStepsLoadsNothingOfIt() throws Exception {
    final Path wf = workflow(KEYS[ISOBARIC] + "=true", KEYS[DIA] + "=true");
    final Path manifest = Files.writeString(folder.newFile("job.fp-manifest").toPath(), "", StandardCharsets.UTF_8);
    final JTabbedPane pane = build(() -> {
      new ReportPanel();
      final JTabbedPane p = new JTabbedPane();
      final TabDownstream downstream = new TabDownstream();
      p.addTab("Run", new TabRun(new TextConsole(), downstream));
      p.addTab("Downstream", downstream);
      return p;
    });
    final TabRun run = (TabRun) pane.getComponentAt(0);
    settle(() -> run.uiTextWorkdir.setText("/before"));
    final BatchRun job = new BatchRun("job", wf.toString(), manifest.toString(), "/after", "", "", 8, 4);

    posted.clear();
    asHeadless(() -> run.loadJobSettings(job));
    assertTrue("nothing is loaded: " + posted, posted.isEmpty());
    assertEquals("the output folder stays", "/before", run.uiTextWorkdir.getText());
  }

  /**
   * A fresh tab whose steps can all run. The Report panel, which the Validation tab holds, is put on
   * the bus first: the DDA MS1 checkbox sets its summary boxes when it changes.
   */
  private static TabQuant buildTab() throws Exception {
    final TabQuant tab = build(() -> {
      new ReportPanel();
      return new TabQuant();
    });
    BUILT.add(tab);
    available(tab);
    return tab;
  }

  /** A fresh tab in a tabbed pane, as the main window holds it, for loads; see {@link #buildTab()}. */
  private static JTabbedPane buildPane() throws Exception {
    final JTabbedPane pane = build(() -> {
      new ReportPanel();
      final JTabbedPane p = new JTabbedPane();
      p.addTab(TabQuant.TAB_NAME, new TabQuant());
      return p;
    });
    BUILT.add((TabQuant) pane.getComponentAt(0));
    return pane;
  }

  /**
   * Every step can run: notes other tests posted may have left a panel greyed out. As in
   * {@code TabLibraryBuilderTest}, the notes are handed to the panels directly rather than posted, so
   * no panel another test built changes.
   */
  private static void available(TabQuant tab) throws Exception {
    for (int step = 0; step < STEPS; step++) {
      unavailable(tab, step, false);
    }
  }

  private static void unavailable(TabQuant tab, int step, boolean unavailable) throws Exception {
    settle(() -> {
      switch (step) {
        case MS1:
          tab.getPanelMs1().on(new MessageIsUmpireRun(unavailable));
          break;
        case ISOBARIC:
          tab.getPanelIsobaric().on(new NoteConfigTmtI(!unavailable));
          break;
        case DIA:
          tab.getPanelDia().on(new NoteConfigDiaQuant(!unavailable));
          break;
        default:
          throw new IllegalArgumentException("step " + step);
      }
    });
    settle(() -> {});
  }

  private static boolean isRun(TabQuant tab, int step) {
    switch (step) {
      case MS1:
        return tab.getPanelMs1().isRun();
      case ISOBARIC:
        return tab.getPanelIsobaric().isRun();
      case DIA:
        return tab.getPanelDia().isRun();
      default:
        throw new IllegalArgumentException("step " + step);
    }
  }

  /** Exactly the box of {@code checked} is checked and exactly its step runs; with -1, none is checked and none runs. */
  private static void assertOnlyChecked(TabQuant tab, int checked) {
    final AbstractButton[] boxes = tab.getCheckboxes();
    for (int step = 0; step < STEPS; step++) {
      final String what = (checked < 0 ? "nothing" : METHODS[checked]) + " checked: " + METHODS[step];
      assertEquals(what + " checked", step == checked, boxes[step].isSelected());
      assertEquals(what + " runs", step == checked, isRun(tab, step));
    }
  }

  /** The step whose sub-tab is the selected one, whose page is shown. */
  private static int shownStep(TabQuant tab) {
    return tab.getTabsSteps().getSelectedIndex();
  }

  /** The labels of the enabled buttons on {@code panel}. */
  private static List<String> liveButtons(Container panel) {
    return PanelTestSupport.descendants(panel).stream()
        .filter(c -> c instanceof AbstractButton && c.isEnabled())
        .map(c -> ((AbstractButton) c).getText())
        .collect(Collectors.toList());
  }

  /** The button in {@code root} whose label starts with {@code label}. */
  private static AbstractButton button(Container root, String label) {
    return PanelTestSupport.descendants(root).stream()
        .filter(c -> c instanceof AbstractButton && ((AbstractButton) c).getText().startsWith(label))
        .map(c -> (AbstractButton) c).findFirst()
        .orElseThrow(() -> new AssertionError("no button " + label));
  }

  /** The panels, in the order of the sub-tabs. */
  private static JPanel[] panels(TabQuant tab) {
    return new JPanel[] {tab.getPanelMs1(), tab.getPanelIsobaric(), tab.getPanelDia()};
  }

  /** Checks or unchecks the box of {@code step}, as a click does. */
  private static void check(TabQuant tab, int step, boolean checked) throws Exception {
    final AbstractButton box = tab.getCheckboxes()[step];
    settle(() -> box.setSelected(checked));
  }

  /** Sets {@code keyValues} into the tabs of {@code pane}, as a load does before it ends. */
  private static void load(JTabbedPane pane, String... keyValues) throws Exception {
    final Map<String, String> values = new LinkedHashMap<>();
    for (int i = 0; i < keyValues.length; i += 2) {
      values.put(keyValues[i], keyValues[i + 1]);
    }
    settle(() -> FragpipeCacheUtils.tabsLoad(values, pane));
  }

  /** A whole load: {@link #load} and then the message every load ends with, handed to {@code tab} directly. */
  private static void loadWorkflow(JTabbedPane pane, TabQuant tab, String... keyValues) throws Exception {
    load(pane, keyValues);
    settle(() -> tab.on(new MessageUiRevalidate(false, false)));
  }

  private static Properties props(String... keyValues) {
    final Properties p = new Properties();
    for (int i = 0; i < keyValues.length; i += 2) {
      p.setProperty(keyValues[i], keyValues[i + 1]);
    }
    return p;
  }

  private Path workflow(String... lines) throws Exception {
    final StringBuilder sb = new StringBuilder("workflow.description=two steps\n");
    for (String line : lines) {
      sb.append(line).append('\n');
    }
    return Files.writeString(folder.newFile("two-steps.workflow").toPath(), sb.toString(), StandardCharsets.UTF_8);
  }

  /** Runs {@code action} on the event dispatch thread as in a headless run, where an error dialog is logged instead. */
  private static void asHeadless(Runnable action) throws Exception {
    final boolean was = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      settle(action);
    } finally {
      Fragpipe.headless = was;
    }
  }
}
