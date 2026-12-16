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
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.descendants;
import static org.nesvilab.utils.swing.PanelTestSupport.find;
import static org.nesvilab.utils.swing.PanelTestSupport.isEnabled;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Component;
import java.awt.Container;
import java.awt.Graphics2D;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.awt.event.MouseEvent;
import java.awt.image.BufferedImage;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import javax.swing.JCheckBox;
import javax.swing.JComponent;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import javax.swing.border.Border;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.messages.NoteConfigFragCast;
import org.nesvilab.fragpipe.messages.NoteConfigPredictionBackend;
import org.nesvilab.fragpipe.messages.NoteConfigStatics;
import org.nesvilab.fragpipe.theme.Spacing;
import org.nesvilab.fragpipe.tools.EngineGate;
import org.nesvilab.fragpipe.tools.transferlearning.PredSpecLibPanel;
import org.nesvilab.fragpipe.tools.transferlearning.TransferLearningPanel;
import org.nesvilab.utils.swing.BoldTitledBorder;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.HtmlStyledJEditorPane;

/**
 * The Library Builder tab holds the Empirical Library, Transfer Learning and
 * Predicted Library steps. A row of three checkboxes at the top, the panels' own run
 * checkboxes moved out of the panels, picks the steps: a checked step's panel is shown, an unchecked
 * step's panel is hidden and takes no room, so the shown panels stack from the top in the order
 * Empirical Library, Transfer Learning, Predicted Library. The Predicted Library panel shows its copy of
 * the custom modifications only while a prediction server is selected, and while the Transfer Learning and
 * Predicted Library panels are both shown, the field appears in the Transfer Learning panel
 * only. The checkboxes keep their saved keys, and FragCast's engine gate
 * still works on the two boxes that need it. The page under the bar is laid out as a sub-tab page is:
 * the page insets, and the panels 16 px apart, each one card with a plain title.
 */
public class TabLibraryBuilderTest {

  private static final int EMP_LIB = 0;
  private static final int TRANSFER_LEARNING = 1;
  private static final int PRED_SPEC_LIB = 2;
  private static final String[] LABELS = {"Empirical Library", "Transfer Learning",
      "Predicted Library"};
  private static final String[] KEYS = {"speclibgen.run-speclibgen", "transfer-learning.run-transfer-learning",
      "pred-spec-lib.run-pred-spec-lib"};
  /** Every combination of the three checkboxes, as bits {@code 1 << step}. */
  private static final int COMBINATIONS = 1 << LABELS.length;

  /** The size the tab is laid out at, tall enough for all three panels. */
  private static final int WIDTH = 1000;
  private static final int HEIGHT = 4000;
  /**
   * The most room allowed between the top of the page and the first panel: the page's top inset
   * ({@link Spacing#PAGE_TOP}) scaled for a display of up to 300%, but far less than any hidden panel's height.
   */
  private static final int GAP = 3 * Spacing.PAGE_TOP;
  /**
   * The most room allowed between two shown panels: {@link TabLibraryBuilder#PANEL_GAP} scaled for a
   * display of up to 300%, but far less than any hidden panel's height.
   */
  private static final int MAX_PANEL_GAP = 3 * TabLibraryBuilder.PANEL_GAP;

  private static final String PATH = "/tools/engine";
  private static final String NA = "N/A";

  @Rule
  public final NoteConfigStatics statics = new NoteConfigStatics();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /**
   * For every combination of the three checkboxes, exactly the checked steps' panels are shown and
   * exactly the checked steps run; the checkbox row is always there, also with nothing checked.
   */
  @Test
  public void aCheckedStepShowsItsPanelAndRunsAndAnUncheckedOneDoesNeither() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    final JPanel[] panels = panels(tab);
    for (int combination = 0; combination < COMBINATIONS; combination++) {
      checkOnly(tab, combination);
      final boolean[] runs = {tab.getPanelEmpLib().isRun(), tab.getPanelTransferLearning().isRun(),
          tab.getPanelPredSpecLib().isRun()};
      for (int step = 0; step < LABELS.length; step++) {
        final boolean checked = isChecked(combination, step);
        assertEquals(describe(combination) + ": " + LABELS[step] + " panel shown", checked, panels[step].isVisible());
        assertEquals(describe(combination) + ": " + LABELS[step] + " runs", checked, runs[step]);
      }
      assertTrue(describe(combination) + ": the checkbox row stays", row(tab).isVisible());
    }
  }

  /**
   * For every combination, the bar sits at the top, the page the panels scroll in right under it, and
   * the shown panels stack from the top of that page in the order Empirical Library, Transfer
   * Learning, Predicted Library, each {@link TabLibraryBuilder#PANEL_GAP} or a little more under the
   * one above: a hidden panel leaves no room.
   */
  @Test
  public void theShownPanelsStackFromTheTopInOrder() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    final Component scroll = SwingUtilities.getAncestorOfClass(JScrollPane.class, tab.getPagePanels());
    for (int combination = 0; combination < COMBINATIONS; combination++) {
      checkOnly(tab, combination);
      final Rectangle[] bounds = layOut(tab);
      final String when = describe(combination);
      final Rectangle bar = bounds[0];
      assertEquals(when + ": the bar is at the top", 0, bar.y);
      assertTrue(when + ": the bar has a height", bar.height > 0);
      assertEquals(when + ": the panels' page is right under the bar", bar.y + bar.height, scroll.getY());

      String above = "the top of the page";
      int bottomAbove = 0;
      for (int step = 0; step < LABELS.length; step++) {
        if (!isChecked(combination, step)) {
          continue;
        }
        final Rectangle panel = bounds[step + 1];
        final boolean first = bottomAbove == 0;
        final int min = first ? 0 : TabLibraryBuilder.PANEL_GAP;
        final int max = first ? GAP : MAX_PANEL_GAP;
        assertTrue(when + ": " + LABELS[step] + " panel, at y " + panel.y + ", sits " + min + " to " + max
                + " under " + above + ", which ends at y " + bottomAbove,
            panel.y >= bottomAbove + min && panel.y <= bottomAbove + max);
        assertTrue(when + ": " + LABELS[step] + " panel has a height", panel.height > 0);
        above = LABELS[step] + " panel";
        bottomAbove = panel.y + panel.height;
      }
    }
  }

  /**
   * With only Predicted Library checked, its panel floats up to the top of the page right
   * under the bar, well above where it sits under the other two panels.
   */
  @Test
  public void predictedLibraryAloneSitsRightUnderTheBar() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    checkOnly(tab, steps(EMP_LIB, TRANSFER_LEARNING, PRED_SPEC_LIB));
    final int yUnderTheOthers = layOut(tab)[PRED_SPEC_LIB + 1].y;

    checkOnly(tab, steps(PRED_SPEC_LIB));
    final int y = layOut(tab)[PRED_SPEC_LIB + 1].y;
    assertTrue("Predicted Library panel at y " + y + " on the page beneath the bar", y >= 0 && y <= GAP);
    assertTrue("alone at y " + y + ", under the other two at y " + yUnderTheOthers, y < yUnderTheOthers);
  }

  /**
   * The three run checkboxes sit in the bar, first in the tab and outside the page that scrolls, one to
   * a cell, and in none of the panels. They read "Empirical Library", "Transfer Learning",
   * "Predicted Library" from left to right and keep the names that are their
   * saved keys. Each cell is about as wide as its checkbox, and they line up from the left edge, leaving the rest of
   * the width empty.
   */
  @Test
  public void theRunCheckboxesSitInTheBarInOrder() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    final JCheckBox[] boxes = boxes(tab);
    final JPanel[] panels = panels(tab);
    final StepBar bar = tab.getBarSteps();
    assertSame("the bar is in the tab itself", tab, bar.getParent());
    assertSame("the bar is first in the tab", bar, tab.getComponent(0));
    assertNull("the bar does not scroll", SwingUtilities.getAncestorOfClass(JScrollPane.class, bar));
    assertEquals("one cell for each checkbox", LABELS.length, bar.cells().size());

    for (int step = 0; step < LABELS.length; step++) {
      assertSame(LABELS[step] + " is in its cell", bar.cells().get(step), boxes[step].getParent());
      assertEquals(LABELS[step], boxes[step].getText());
      assertEquals(KEYS[step], boxes[step].getName());
      for (int other = 0; other < LABELS.length; other++) {
        assertFalse(LABELS[step] + " checkbox is not inside the " + LABELS[other] + " panel",
            SwingUtilities.isDescendingFrom(boxes[step], panels[other]));
      }
    }

    layOut(tab);
    final List<JPanel> cells = bar.cells();
    assertEquals("the first cell starts at the left edge", 0, cells.get(0).getX());
    for (int step = 0; step < LABELS.length; step++) {
      final JPanel cell = cells.get(step);
      if (step > 0) {
        final JPanel left = cells.get(step - 1);
        assertEquals(LABELS[step] + " starts where " + LABELS[step - 1] + " ends", left.getX() + left.getWidth(), cell.getX());
      }
      final int checkboxWidth = boxes[step].getPreferredSize().width;
      assertTrue(LABELS[step] + " cell, " + cell.getWidth() + " wide, fits its checkbox, " + checkboxWidth + " wide",
          cell.getWidth() > checkboxWidth && cell.getWidth() <= checkboxWidth + UIScale.scale(2 * (SubTabStrip.MARGIN_X + SubTabStrip.PADDING_X)));
    }
    final JPanel lastCell = cells.get(LABELS.length - 1);
    assertTrue("the cells leave the rest of the width empty", lastCell.getX() + lastCell.getWidth() < WIDTH);
  }

  /**
   * A checked cell is drawn like a selected sub-tab: a box on the page's background, with the accent bar along its top.
   * An unchecked one is a box on the darker fill, with no accent bar.
   */
  @Test
  public void aCheckedCellIsDrawnLikeASelectedSubTab() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    checkOnly(tab, steps(TRANSFER_LEARNING));
    layOut(tab);
    final List<JPanel> cells = tab.getBarSteps().cells();
    final int[] checked = new int[2];
    final int[] unchecked = new int[2];
    // Inside the box, in its padding left of the checkbox: half way down, and just under the box's top edge.
    final int x = UIScale.scale(SubTabStrip.MARGIN_X) + UIScale.scale(SubTabStrip.PADDING_X) / 2;
    final int top = UIScale.scale(SubTabStrip.MARGIN_Y) + Math.max(1, UIScale.scale(1)) + 1;
    settle(() -> {
      final JPanel on = cells.get(TRANSFER_LEARNING);
      final JPanel off = cells.get(EMP_LIB);
      checked[0] = pixel(on, x, on.getHeight() / 2);
      checked[1] = pixel(on, x, top);
      unchecked[0] = pixel(off, x, off.getHeight() / 2);
      unchecked[1] = pixel(off, x, top);
    });
    assertEquals("a checked cell is on the page's background", SubTabStrip.pageBackground().getRGB(), checked[0]);
    assertEquals("a checked cell has the accent bar", SubTabStrip.selectionColor().getRGB(), checked[1]);
    assertEquals("an unchecked cell is on the darker fill", SubTabStrip.stripBackground().getRGB(), unchecked[0]);
    assertEquals("an unchecked cell has no accent bar", SubTabStrip.stripBackground().getRGB(), unchecked[1]);
  }

  /** As under the sub-tabs, the line under the bar is a gap below its cells, and the page starts right under it. */
  @Test
  public void theLineUnderTheBarIsAGapBelowItsCells() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    final Rectangle bar = layOut(tab)[0];
    final StepBar stepBar = tab.getBarSteps();
    final int line = Math.max(1, UIScale.scale(1));
    final int gap = UIScale.scale(SubTabStrip.GAP_BELOW);
    final int[] pixels = new int[3];
    for (int step = 0; step < LABELS.length; step++) {
      final JPanel cell = stepBar.cells().get(step);
      assertEquals("the gap and the line under the " + LABELS[step] + " cell", bar.height - gap - line,
          cell.getY() + cell.getHeight());
    }
    // Under the middle of the first cell's box.
    final JPanel first = stepBar.cells().get(EMP_LIB);
    final int x = first.getX() + first.getWidth() / 2;
    settle(() -> {
      pixels[0] = pixel(stepBar, x, bar.height - line);
      pixels[1] = pixel(stepBar, x, bar.height - line - 1);
      pixels[2] = pixel(stepBar, x, bar.height - line - gap);
    });
    // The bar is not opaque, and pixel() paints it on an image that starts black: the gap paints nothing.
    final int unpainted = 0xFF000000;
    assertEquals("the line is at the bottom of the bar", SubTabStrip.lineColor().getRGB(), pixels[0]);
    assertEquals("the gap's bottom row, above the line, is empty", unpainted, pixels[1]);
    assertEquals("the gap's top row, under the cells, is empty", unpainted, pixels[2]);
  }

  /** Clicking anywhere in a cell clicks its checkbox, and the cell shows the checkbox's tooltip. */
  @Test
  public void clickingACellClicksItsCheckbox() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    checkOnly(tab, 0);
    layOut(tab);
    final JCheckBox[] boxes = boxes(tab);
    final List<JPanel> cells = tab.getBarSteps().cells();
    for (int step = 0; step < LABELS.length; step++) {
      final JPanel cell = cells.get(step);
      assertEquals(LABELS[step] + " cell's tooltip", boxes[step].getToolTipText(), cell.getToolTipText());
      clickCorner(cell);
      assertTrue(LABELS[step] + " checked by a click in its cell", boxes[step].isSelected());
      clickCorner(cell);
      assertFalse(LABELS[step] + " unchecked by another click", boxes[step].isSelected());
      clickCorner(cell, MouseEvent.BUTTON3);
      assertFalse(LABELS[step] + " not checked by a right-click, as the checkbox itself is not", boxes[step].isSelected());
    }
  }

  /** A click in the cell of a checkbox that cannot be checked does nothing. */
  @Test
  public void aClickInTheCellOfADisabledCheckboxDoesNothing() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    checkOnly(tab, 0);
    blockFragCast(tab);
    layOut(tab);
    final JCheckBox box = boxes(tab)[PRED_SPEC_LIB];
    assertFalse(box.isEnabled());
    clickCorner(tab.getBarSteps().cells().get(PRED_SPEC_LIB));
    assertFalse("stays unchecked", box.isSelected());
  }

  /** The checkboxes carry their steps' tooltips. */
  @Test
  public void theRunCheckboxesKeepTheirTooltips() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    final JCheckBox[] boxes = boxes(tab);
    final String empLib = boxes[EMP_LIB].getToolTipText();
    assertNotNull(empLib);
    assertTrue(empLib, empLib.contains("Generate a spectral library from experimental data."));
    assertTrue(empLib, empLib.contains("FragSpecLib"));
    assertEquals("Train prediction models using the empirical library.", boxes[TRANSFER_LEARNING].getToolTipText());
    assertEquals("Generate a predicted spectral library using default or transfer-learned models.",
        boxes[PRED_SPEC_LIB].getToolTipText());
  }

  /**
   * Each panel is one card ({@link Card}, a {@link BoldTitledBorder}, so the outermost box on the page) with a plain
   * title, as the check box that turns the step on sits in the bar, and the panel itself draws no box around it.
   */
  @Test
  public void eachPanelIsOneCardWithAPlainTitle() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    assertEquals("Empirical spectral library generation", card(tab.getPanelEmpLib()).titled().getTitle());
    assertEquals("Transfer learning", card(tab.getPanelTransferLearning()).titled().getTitle());
    assertEquals("Spectral library prediction", card(tab.getPanelPredSpecLib()).titled().getTitle());
    for (JPanel panel : panels(tab)) {
      final String name = panel.getClass().getSimpleName();
      final Card card = card(panel);
      assertNull(name + "'s card has a plain title", card.titleButton());
      assertTrue(name + "'s card has the border of an outermost box", card.getBorder() instanceof BoldTitledBorder);
      final Border own = panel.getBorder();
      assertFalse(name + " draws no box of its own around its card", own instanceof BoldTitledBorder);
    }
  }

  /**
   * With a prediction server selected, while the Transfer Learning and Predicted Library panels are both shown, the
   * custom modifications field shows in the Transfer Learning panel only. With the Predicted Library
   * panel shown on its own, its copy shows again, and it hides again once Transfer Learning
   * is checked again. As in {@code blockFragCast}, the backend is handed to the panels directly rather than posted.
   */
  @Test
  public void predictedLibraryHidesItsCopiesWhileTransferLearningShowsThem() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    final TransferLearningPanel tl = tab.getPanelTransferLearning();
    final PredSpecLibPanel psl = tab.getPanelPredSpecLib();
    final Component tlMods = find(tl, "custom-mods");
    final Component pslMods = find(psl, "custom-mods.do-not-cache");
    useBackend(tab, false);

    checkOnly(tab, steps(TRANSFER_LEARNING, PRED_SPEC_LIB));
    assertTrue("the Transfer Learning panel shows the custom modifications", shownWithin(tlMods, tl));
    assertFalse("Predicted Library hides its copy of the custom modifications", shownWithin(pslMods, psl));

    checkOnly(tab, steps(PRED_SPEC_LIB));
    assertTrue("alone, Predicted Library shows the custom modifications", shownWithin(pslMods, psl));

    checkOnly(tab, steps(TRANSFER_LEARNING, PRED_SPEC_LIB));
    assertFalse("with Transfer Learning back, the copy hides again", shownWithin(pslMods, psl));
  }

  /**
   * With FragCast on this computer, the Predicted Library panel never shows its copy of the custom modifications,
   * even on its own: library prediction hands FragCast none, as FragCast reads them from a model it fine-tuned. The
   * Transfer Learning panel's field shows on either backend, as training hands it to both, and the copy shows again
   * once a prediction server is selected.
   */
  @Test
  public void predictedLibraryShowsItsCopyOnlyWithAPredictionServer() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    final TransferLearningPanel tl = tab.getPanelTransferLearning();
    final PredSpecLibPanel psl = tab.getPanelPredSpecLib();
    final Component tlMods = find(tl, "custom-mods");
    final Component pslMods = find(psl, "custom-mods.do-not-cache");
    useBackend(tab, true);

    checkOnly(tab, steps(PRED_SPEC_LIB));
    assertFalse("alone, with FragCast, Predicted Library hides the custom modifications", shownWithin(pslMods, psl));
    checkOnly(tab, steps(TRANSFER_LEARNING, PRED_SPEC_LIB));
    assertTrue("training hands them to FragCast", shownWithin(tlMods, tl));
    assertFalse(shownWithin(pslMods, psl));

    useBackend(tab, false);
    assertFalse("with Transfer Learning shown, its field stays the only one", shownWithin(pslMods, psl));
    assertTrue(shownWithin(tlMods, tl));
    checkOnly(tab, steps(PRED_SPEC_LIB));
    assertTrue("alone, with the server, Predicted Library shows them", shownWithin(pslMods, psl));

    useBackend(tab, true);
    assertFalse("back on FragCast, the copy hides again", shownWithin(pslMods, psl));
  }

  /** No panel carries a note sending the user to the transfer learning tutorial. */
  @Test
  public void noPanelCarriesTheDocumentationNote() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    final List<Component> notes = descendants(tab).stream()
        .filter(TabLibraryBuilderTest::isDocumentationNote)
        .collect(Collectors.toList());
    assertEquals("documentation notes in the tab", List.of(), notes);
  }

  /**
   * A workflow that turns on Predicted Library alone shows only its panel, with its own copy of the
   * custom modifications while a prediction server is selected, and saving writes all three run keys with their
   * values.
   */
  @Test
  public void aWorkflowLoadShowsOnlyThePanelsOfTheStepsItTurnsOn() throws Exception {
    final JTabbedPane pane = build(() -> {
      final JTabbedPane p = new JTabbedPane();
      p.addTab(TabLibraryBuilder.TAB_NAME, new TabLibraryBuilder());
      return p;
    });
    final TabLibraryBuilder tab = (TabLibraryBuilder) pane.getComponentAt(0);
    useBackend(tab, false);
    // Start from the other two, so the load has to change every box.
    checkOnly(tab, steps(EMP_LIB, TRANSFER_LEARNING));

    settle(() -> FragpipeCacheUtils.tabsLoad(
        Map.of(KEYS[EMP_LIB], "false", KEYS[TRANSFER_LEARNING], "false", KEYS[PRED_SPEC_LIB], "true"), pane));
    final JPanel[] panels = panels(tab);
    assertFalse(panels[EMP_LIB].isVisible());
    assertFalse(panels[TRANSFER_LEARNING].isVisible());
    assertTrue(panels[PRED_SPEC_LIB].isVisible());
    final PredSpecLibPanel psl = tab.getPanelPredSpecLib();
    assertTrue("without Transfer Learning, Predicted Library shows the custom modifications",
        shownWithin(find(psl, "custom-mods.do-not-cache"), psl));
    useBackend(tab, true);
    assertFalse("but not with FragCast on this computer", shownWithin(find(psl, "custom-mods.do-not-cache"), psl));

    final Map<String, String> saved = FragpipeCacheUtils.tabPaneToMap(pane, false);
    assertEquals("false", saved.get(KEYS[EMP_LIB]));
    assertEquals("false", saved.get(KEYS[TRANSFER_LEARNING]));
    assertEquals("true", saved.get(KEYS[PRED_SPEC_LIB]));
  }

  /**
   * After any load, from any combination of checked steps to any other, exactly the panels of the steps the load
   * checks are shown, and exactly those steps run: the tab has no sub-tabs to choose, as its panels stack under the
   * bar, so a load shows what it turns on by itself.
   */
  @Test
  public void anyLoadShowsExactlyThePanelsOfTheStepsItChecks() throws Exception {
    final JTabbedPane pane = build(() -> {
      final JTabbedPane p = new JTabbedPane();
      p.addTab(TabLibraryBuilder.TAB_NAME, new TabLibraryBuilder());
      return p;
    });
    final TabLibraryBuilder tab = (TabLibraryBuilder) pane.getComponentAt(0);
    final JPanel[] panels = panels(tab);
    for (int before = 0; before < COMBINATIONS; before++) {
      for (int after = 0; after < COMBINATIONS; after++) {
        checkOnly(tab, before);
        final int loaded = after;
        settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(
            KEYS[EMP_LIB], String.valueOf(isChecked(loaded, EMP_LIB)),
            KEYS[TRANSFER_LEARNING], String.valueOf(isChecked(loaded, TRANSFER_LEARNING)),
            KEYS[PRED_SPEC_LIB], String.valueOf(isChecked(loaded, PRED_SPEC_LIB))), pane));
        final boolean[] runs = {tab.getPanelEmpLib().isRun(), tab.getPanelTransferLearning().isRun(),
            tab.getPanelPredSpecLib().isRun()};
        for (int step = 0; step < LABELS.length; step++) {
          final String what = "loaded " + describe(after) + " over " + describe(before) + ": " + LABELS[step];
          assertEquals(what + " shown", isChecked(after, step), panels[step].isVisible());
          assertEquals(what + " runs", isChecked(after, step), runs[step]);
        }
      }
    }
  }

  /**
   * When FragCast cannot be used and would run the step (no prediction server), an unchecked
   * Transfer Learning or Predicted Library box cannot be checked, its panel
   * stays hidden, and the box's tooltip says why. Empirical Library does not need FragCast
   * and is left alone.
   */
  @Test
  public void anUncheckedPredictionStepCannotBeCheckedWhileFragCastCannotBeUsed() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    final JCheckBox[] boxes = boxes(tab);
    final JPanel[] panels = panels(tab);
    final String problem = blockFragCast(tab).problem();
    assertNotNull("the note says FragCast cannot be used", problem);

    for (int step : new int[] {TRANSFER_LEARNING, PRED_SPEC_LIB}) {
      assertFalse(LABELS[step] + " cannot be checked", boxes[step].isEnabled());
      assertFalse(LABELS[step] + " panel stays hidden", panels[step].isVisible());
      assertEquals(LABELS[step] + " says why", EngineGate.unavailableTooltip(problem), boxes[step].getToolTipText());
    }
    assertTrue("Empirical Library does not need FragCast", boxes[EMP_LIB].isEnabled());
  }

  /**
   * A Transfer Learning or Predicted Library box that is checked when FragCast
   * turns out unusable stays live, so it can be unchecked, and its panel stays shown with the
   * settings greyed out. Unchecking it hides the panel, and the box then cannot be checked again.
   */
  @Test
  public void aCheckedPredictionStepStaysLiveToBeUncheckedWhileFragCastCannotBeUsed() throws Exception {
    final TabLibraryBuilder tab = build(TabLibraryBuilder::new);
    final JCheckBox[] boxes = boxes(tab);
    final JPanel[] panels = panels(tab);
    checkOnly(tab, steps(TRANSFER_LEARNING, PRED_SPEC_LIB));
    final String problem = blockFragCast(tab).problem();
    assertNotNull("the note says FragCast cannot be used", problem);

    for (int step : new int[] {TRANSFER_LEARNING, PRED_SPEC_LIB}) {
      assertTrue(LABELS[step] + " can be unchecked", boxes[step].isEnabled());
      assertTrue(LABELS[step] + " panel stays shown", panels[step].isVisible());
      assertEquals(LABELS[step] + " says why", EngineGate.unavailableTooltip(problem), boxes[step].getToolTipText());
    }
    assertFalse("the Transfer Learning panel's settings grey out",
        isEnabled(tab.getPanelTransferLearning(), "spectral-library-path"));
    assertFalse("the Predicted Library panel's settings grey out",
        isEnabled(tab.getPanelPredSpecLib(), "min-charge"));

    checkOnly(tab, 0);
    for (int step : new int[] {TRANSFER_LEARNING, PRED_SPEC_LIB}) {
      assertFalse(LABELS[step] + " panel hides once unchecked", panels[step].isVisible());
      assertFalse(LABELS[step] + " cannot be checked again", boxes[step].isEnabled());
    }
  }

  /**
   * FragCast cannot be used here, and runs both prediction steps: no prediction server is named. As
   * in {@code EngineGateTest}, the notes are handed to the panels directly rather than posted, so no
   * panel another test built is greyed out; the {@link NoteConfigStatics} rule puts back the static
   * fields the note sets.
   */
  private static NoteConfigFragCast blockFragCast(TabLibraryBuilder tab) throws Exception {
    final NoteConfigFragCast unusable = new NoteConfigFragCast(PATH, NA, NA, NA, NA, NA, false, null, null);
    settle(() -> {
      tab.getPanelTransferLearning().on(new NoteConfigPredictionBackend(true));
      tab.getPanelTransferLearning().on(unusable);
      tab.getPanelPredSpecLib().on(new NoteConfigPredictionBackend(true));
      tab.getPanelPredSpecLib().on(unusable);
    });
    return unusable;
  }

  /**
   * Selects FragCast on this computer ({@code isLocal}) or a prediction server for both prediction panels, handing
   * them the note directly, as {@link #blockFragCast} does, so no panel another test built changes.
   */
  private static void useBackend(TabLibraryBuilder tab, boolean isLocal) throws Exception {
    final NoteConfigPredictionBackend backend = new NoteConfigPredictionBackend(isLocal);
    settle(() -> {
      tab.getPanelTransferLearning().on(backend);
      tab.getPanelPredSpecLib().on(backend);
    });
  }

  /** The run checkboxes, in the order of {@link #LABELS}. */
  private static JCheckBox[] boxes(TabLibraryBuilder tab) {
    return new JCheckBox[] {tab.getPanelEmpLib().getCheckRun(), tab.getPanelTransferLearning().getCheckRun(),
        tab.getPanelPredSpecLib().getCheckRun()};
  }

  /** The panels, in the order of {@link #LABELS}. */
  private static JPanel[] panels(TabLibraryBuilder tab) {
    return new JPanel[] {tab.getPanelEmpLib(), tab.getPanelTransferLearning(), tab.getPanelPredSpecLib()};
  }

  /** The bar of step checkboxes at the top of the tab. */
  private static Container row(TabLibraryBuilder tab) {
    return tab.getBarSteps();
  }

  /** The color {@code c} paints at {@code (x, y)}. */
  private static int pixel(JComponent c, int x, int y) {
    final BufferedImage img = new BufferedImage(c.getWidth(), c.getHeight(), BufferedImage.TYPE_INT_RGB);
    final Graphics2D g = img.createGraphics();
    c.paint(g);
    g.dispose();
    return img.getRGB(x, y);
  }

  /** Left-clicks {@code cell} near its lower-left corner, away from its checkbox. */
  private static void clickCorner(JComponent cell) throws Exception {
    clickCorner(cell, MouseEvent.BUTTON1);
  }

  /** Clicks {@code cell} with {@code button} near its lower-left corner, away from its checkbox. */
  private static void clickCorner(JComponent cell, int button) throws Exception {
    settle(() -> cell.dispatchEvent(new MouseEvent(cell, MouseEvent.MOUSE_CLICKED, System.currentTimeMillis(), 0,
        3, cell.getHeight() - 4, 1, false, button)));
  }

  /** Checks the steps whose bits are set in {@code combination} and unchecks the others. */
  private static void checkOnly(TabLibraryBuilder tab, int combination) throws Exception {
    final JCheckBox[] boxes = boxes(tab);
    settle(() -> {
      for (int step = 0; step < boxes.length; step++) {
        boxes[step].setSelected(isChecked(combination, step));
      }
    });
  }

  private static int steps(int... steps) {
    int combination = 0;
    for (int step : steps) {
      combination |= 1 << step;
    }
    return combination;
  }

  private static boolean isChecked(int combination, int step) {
    return (combination & (1 << step)) != 0;
  }

  private static String describe(int combination) {
    final String checked = IntStream.range(0, LABELS.length)
        .filter(step -> isChecked(combination, step))
        .mapToObj(step -> LABELS[step])
        .collect(Collectors.joining(", "));
    return checked.isEmpty() ? "with nothing checked" : "with " + checked + " checked";
  }

  /**
   * Lays the tab out at {@link #WIDTH} x {@link #HEIGHT}, its bar, and the page the panels stack in at
   * the same size, and returns the bounds of the bar, in the tab, and of the three panels, on the page,
   * in the order of {@link #LABELS}. The layouts are run directly: the tab is in no window, and
   * {@code validate()} lays out nothing that has no peer. A hidden panel keeps whatever bounds it had
   * last, so only the shown panels' bounds mean anything.
   */
  private static Rectangle[] layOut(TabLibraryBuilder tab) throws Exception {
    final Rectangle[] bounds = new Rectangle[LABELS.length + 1];
    settle(() -> {
      tab.setSize(WIDTH, HEIGHT);
      tab.invalidate();
      tab.doLayout();
      final StepBar bar = tab.getBarSteps();
      bar.invalidate();
      bar.doLayout();
      for (JPanel cell : bar.cells()) {
        cell.doLayout();
      }
      final JPanel page = tab.getPagePanels();
      page.setSize(WIDTH, HEIGHT);
      page.invalidate();
      page.doLayout();
      bounds[0] = bar.getBounds();
      final JPanel[] panels = panels(tab);
      for (int step = 0; step < panels.length; step++) {
        bounds[step + 1] = panels[step].getBounds();
      }
    });
    return bounds;
  }

  /**
   * Whether {@code c} and every container between it and {@code root} are visible, whatever
   * {@code root} itself is.
   */
  private static boolean shownWithin(Component c, Container root) {
    for (Component x = c; x != root; x = x.getParent()) {
      if (x == null) {
        throw new AssertionError(c.getName() + " is not inside " + root.getClass().getSimpleName());
      }
      if (!x.isVisible()) {
        return false;
      }
    }
    return true;
  }

  /** A note pointing to the transfer learning tutorial, such as the panels once showed at their top. */
  private static boolean isDocumentationNote(Component c) {
    if (!(c instanceof HtmlStyledJEditorPane)) {
      return false;
    }
    final HtmlStyledJEditorPane pane = (HtmlStyledJEditorPane) c;
    return pane.getText().contains("tutorial_transfer_learning")
        || pane.getTextLessHtml().contains("read the documentation");
  }

  /** The one card under {@code panel}. */
  private static Card card(JPanel panel) {
    final List<Card> cards = descendants(panel).stream()
        .filter(c -> c instanceof Card)
        .map(c -> (Card) c)
        .collect(Collectors.toList());
    assertEquals(panel.getClass().getSimpleName() + " holds one card", 1, cards.size());
    return cards.get(0);
  }
}
