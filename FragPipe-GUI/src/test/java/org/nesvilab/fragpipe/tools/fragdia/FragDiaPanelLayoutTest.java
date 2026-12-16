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

package org.nesvilab.fragpipe.tools.fragdia;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;

import com.formdev.flatlaf.FlatClientProperties;
import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.util.List;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.ButtonGroup;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JSeparator;
import javax.swing.JSpinner;
import javax.swing.JTextField;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.tools.modtag.ModTagButton;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.nesvilab.utils.swing.UiSpinnerDouble;

/**
 * Where the FragDIA panel puts its settings. The card's title row holds the engine radio and, beside it, "Reuse
 * existing precursor.parquet", on the radio's baseline and in line with the search settings' fields. At the left, the
 * Search group: "Use library decoys" in the label column with two-pass library refinement beside it, in line with
 * automatic tolerance, and "Mods affecting cleavage" last; the "Multiplexed DIA" group under it, at the bottom of the
 * column, level with the Reports group. At the right, one
 * under the other, the Quantification group, with cross-run normalization under the intensity mode, FDR filters, its
 * grid's row labels and spinners in the label and control columns of the groups around it and a hint under it, PTM
 * site reporting and Reports. Under both columns, below a rule, "Additional command-line options", its field reaching
 * the right edge of the right column.
 */
public class FragDiaPanelLayoutTest {

  private FragDiaPanel panel;
  private JFrame frame;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Before
  public void layOut() throws Exception {
    panel = PanelTestSupport.build(() -> new FragDiaPanel(new ButtonGroup()));
    frame = PanelTestSupport.build(JFrame::new);
    PanelTestSupport.settle(() -> {
      frame.add(panel);
      frame.pack();
    });
  }

  @After
  public void dispose() throws Exception {
    SwingUtilities.invokeAndWait(() -> {
      frame.dispose();
      if (Bus.isRegistered(panel)) {
        Bus.unregister(panel);
      }
      Bus.removeStickyEvent((Object) panel);
    });
  }

  @Test
  public void theReuseBoxSitsOnTheTitleRowInLineWithTheSearchFields() {
    final Component radio = PanelTestSupport.find(panel, "run-fragdia");
    final AbstractButton reuse = (AbstractButton) PanelTestSupport.find(panel, "skip-quant");
    final Component library = PanelTestSupport.find(panel, "library");

    assertEquals("Reuse existing precursor.parquet (skip search and quantification)", reuse.getText());
    assertNull("the box is in no group", SwingUtilities.getAncestorOfClass(FormGroup.class, reuse));
    final Card card = (Card) SwingUtilities.getAncestorOfClass(Card.class, reuse);
    assertNotNull(card);
    assertSame("the box is beside the card's title", reuse.getParent(), card.titleTrailing());
    assertSame(radio, card.titleButton());
    assertEquals("the box is on the radio's baseline", baseline(radio), baseline(reuse));
    assertEquals("the box starts where the search settings' fields do", left(library), left(reuse));
    assertTrue("the box is after the radio", left(reuse) > right(radio));
  }

  @Test
  public void theSearchCheckBoxesShareTheirRows() {
    final Component libDecoys = PanelTestSupport.find(panel, "lib-decoys");
    final Component twoPass = PanelTestSupport.find(panel, "two-pass");
    final Component autoTol = PanelTestSupport.find(panel, "auto-tol");
    final Component cleavageBlock = PanelTestSupport.find(panel, "cleavage-block");
    final FormGroup search = group(twoPass);

    assertEquals("Search", title(search));
    assertSame(search, group(libDecoys));
    assertEquals("Use library decoys is in the label column",
        left(PanelTestSupport.labelFor(panel, "library")), left(libDecoys));
    assertEquals("two-pass refinement is on Use library decoys' row", middle(libDecoys), middle(twoPass));
    assertEquals("two-pass refinement is in line with automatic tolerance", left(autoTol), left(twoPass));

    assertSame("Mods affecting cleavage is in the Search group", search, group(cleavageBlock));
    assertTrue("Mods affecting cleavage is below two-pass refinement", bottom(twoPass) <= top(cleavageBlock));
    assertEquals("Mods affecting cleavage", PanelTestSupport.labelFor(panel, "cleavage-block").getText());
    assertEquals("Mods affecting cleavage's label lines up with the search settings' labels",
        left(PanelTestSupport.labelFor(panel, "library")), left(PanelTestSupport.labelFor(panel, "cleavage-block")));

    assertEquals("Channel q-value", PanelTestSupport.labelFor(panel, "channel-q").getText());
    assertEquals("the fields of \"Multiplexed DIA\" start where the search settings' do",
        left(PanelTestSupport.find(panel, "library")), left(PanelTestSupport.find(panel, "light")));
  }

  @Test
  public void theMultiplexedDiaGroupEndsLevelWithReports() {
    final FormGroup search = group(PanelTestSupport.find(panel, "library"));
    final FormGroup plex = group(PanelTestSupport.find(panel, "run-plex"));
    final FormGroup reports = group(PanelTestSupport.find(panel, "report-decoys"));

    assertEquals("\"Multiplexed DIA\" ends level with Reports", bottom(reports), bottom(plex));
    assertTrue("the room left goes above \"Multiplexed DIA\": " + (top(plex) - bottom(search)),
        top(plex) - bottom(search) > 16);
  }

  @Test
  public void theRightColumnHoldsFourGroupsWithOneLabelColumn() {
    final Component intensityMode = PanelTestSupport.find(panel, "intensity-mode");
    final Component maxLfq = PanelTestSupport.find(panel, "maxlfq");
    final Component normalization = PanelTestSupport.find(panel, "normalization");
    final Component runPrecursorQ = PanelTestSupport.find(panel, "run-precursor-q");
    final Component modTag = PanelTestSupport.find(panel, "mod-tag");
    final Component minSiteProb = PanelTestSupport.find(panel, "min-site-prob");
    final AbstractButton reportDecoys = (AbstractButton) PanelTestSupport.find(panel, "report-decoys");
    final Component msstats = PanelTestSupport.find(panel, "generate-msstats");
    final FormGroup quant = group(intensityMode);
    final FormGroup fdr = group(runPrecursorQ);
    final FormGroup ptm = group(modTag);
    final FormGroup reports = group(reportDecoys);

    assertEquals("Quantification", title(quant));
    assertEquals("FDR filters", title(fdr));
    assertEquals("PTM site reporting", title(ptm));
    assertEquals("Reports", title(reports));
    assertTrue("FDR filters is under Quantification", top(fdr) >= bottom(quant));
    assertTrue("PTM site reporting is under FDR filters", top(ptm) >= bottom(fdr));
    assertTrue("Reports is under PTM site reporting", top(reports) >= bottom(ptm));
    assertTrue("the right column is right of the Search group",
        left(quant) > right(group(PanelTestSupport.find(panel, "library"))));

    assertEquals("MaxLFQ is on the intensity mode's row", middle(intensityMode), middle(maxLfq));
    assertSame("cross-run normalization is in the Quantification group", quant, group(normalization));
    assertTrue("cross-run normalization is under the intensity mode", top(normalization) >= bottom(intensityMode));
    assertEquals("cross-run normalization is in the label column",
        left(PanelTestSupport.labelFor(panel, "intensity-mode")), left(normalization));

    assertEquals("Target modifications", PanelTestSupport.labelFor(panel, "mod-tag").getText());
    assertEquals("Min localization probability", PanelTestSupport.labelFor(panel, "min-site-prob").getText());
    assertEquals("Include decoys in reports", reportDecoys.getText());
    assertSame(ptm, group(minSiteProb));
    assertSame(reports, group(msstats));
    assertEquals("MSstats is on the decoys' row", middle(reportDecoys), middle(msstats));

    final int labels = left(PanelTestSupport.labelFor(panel, "intensity-mode"));
    final int fields = left(intensityMode);
    assertEquals(labels, left(PanelTestSupport.labelFor(panel, "mod-tag")));
    assertEquals(labels, left(reportDecoys));
    assertEquals("the grid's corner header is in the label column", labels, left(label(fdr, "Q-value thresholds")));
    assertEquals("the grid's row labels are in the label column", labels, left(label(fdr, "Run-specific")));
    assertEquals("the grid's spinners start where the other groups' fields do", fields, left(runPrecursorQ));
    assertEquals(fields, left(modTag));
    assertEquals(fields, left(minSiteProb));

    final JLabel hint = label(fdr, FragDiaPanel.FDR_HINT);
    assertTrue("the hint is under the grid", top(hint) >= bottom(PanelTestSupport.find(panel, "global-precursor-q")));
    assertEquals("the hint is in FlatLaf's smaller font", "medium",
        hint.getClientProperty(FlatClientProperties.STYLE_CLASS));
  }

  @Test
  public void theTargetModificationsFieldStopsGrowingInAWideWindow() throws Exception {
    final JTextField modTag = (JTextField) PanelTestSupport.find(panel, "mod-tag");
    final AbstractButton choose = (AbstractButton) PanelTestSupport.descendants(panel).stream()
        .filter(c -> c instanceof AbstractButton && ModTagButton.TEXT.equals(((AbstractButton) c).getText()))
        .findFirst().orElseThrow(() -> new AssertionError("no " + ModTagButton.TEXT + " button"));
    final int packed = modTag.getWidth();
    final int[] max = new int[1];
    PanelTestSupport.settle(() -> max[0] = FieldWidth.px(modTag, FragDiaPanel.MOD_TAG_MAX_CHARS));
    // The panel, not the frame: Windows holds a frame to the width of the screen.
    PanelTestSupport.settle(() -> {
      panel.setSize(panel.getWidth() + 1000, panel.getHeight());
      panel.validate();
    });

    assertTrue("packed, it is narrower than its cap: " + packed + " < " + max[0], packed < max[0]);
    assertEquals("in a wide window it stops at its cap", max[0], modTag.getWidth());
    assertTrue("Choose mods... stays right after it", left(choose) - right(modTag) <= 8);
  }

  @Test
  public void theOptionsRowIsUnderBothColumnsBelowARule() {
    final Component cmdOpts = PanelTestSupport.find(panel, "cmd-opts");
    final FormGroup plex = group(PanelTestSupport.find(panel, "run-plex"));
    final FormGroup reports = group(PanelTestSupport.find(panel, "report-decoys"));
    final List<Component> rules = PanelTestSupport.descendants(panel).stream()
        .filter(c -> c instanceof JSeparator).collect(Collectors.toList());

    assertEquals("Additional command-line options", PanelTestSupport.labelFor(panel, "cmd-opts").getText());
    assertEquals("one rule", 1, rules.size());
    final Component rule = rules.get(0);
    assertTrue("the rule is below the \"Multiplexed DIA\" group", top(rule) >= bottom(plex));
    assertTrue("the rule is below the Reports group", top(rule) >= bottom(reports));
    assertTrue("the options are below the rule", top(cmdOpts) >= bottom(rule));
    assertTrue("the rule spans both columns", left(rule) <= left(plex) && right(rule) >= right(reports));
    assertEquals("the options' label lines up with the search settings' labels",
        left(PanelTestSupport.labelFor(panel, "library")), left(PanelTestSupport.labelFor(panel, "cmd-opts")));
    assertTrue("the options' label column is its own: its field starts after its label",
        left(cmdOpts) > right(PanelTestSupport.labelFor(panel, "cmd-opts")));
    assertEquals("the options' field reaches the right edge of the right column", right(reports), right(cmdOpts));
  }

  /** The q-values show two decimals at least, and three at most; a workflow saves them as before, 1 as 1. */
  @Test
  public void theQValuesShowTwoDecimalsAtLeast() throws Exception {
    final UiSpinnerDouble runProteinQ = (UiSpinnerDouble) PanelTestSupport.find(panel, "run-protein-q");
    assertEquals("0.05", shown(runProteinQ));
    PanelTestSupport.settle(() -> runProteinQ.setValue(1.0));
    assertEquals("1.00", shown(runProteinQ));
    assertEquals("saved as before", "1", runProteinQ.asString());
    PanelTestSupport.settle(() -> runProteinQ.setValue(0.005));
    assertEquals("0.005", shown(runProteinQ));
    assertEquals("0.005", runProteinQ.asString());
    assertEquals("the channel q-value too", "0.01", shown((UiSpinnerDouble) PanelTestSupport.find(panel, "channel-q")));
  }

  private static String shown(UiSpinnerDouble spinner) {
    return ((JSpinner.DefaultEditor) spinner.getEditor()).getTextField().getText();
  }

  private static FormGroup group(Component c) {
    final FormGroup g = (FormGroup) SwingUtilities.getAncestorOfClass(FormGroup.class, c);
    assertNotNull("no group around " + c.getName(), g);
    return g;
  }

  private static String title(FormGroup g) {
    return ((JLabel) g.header().title()).getText();
  }

  private static JLabel label(FormGroup g, String text) {
    return PanelTestSupport.descendants(g).stream()
        .filter(c -> c instanceof JLabel && text.equals(((JLabel) c).getText()))
        .map(c -> (JLabel) c)
        .findFirst()
        .orElseThrow(() -> new AssertionError("no label " + text));
  }

  private int baseline(Component c) {
    return top(c) + c.getBaseline(c.getWidth(), c.getHeight());
  }

  private int left(Component c) {
    return SwingUtilities.convertPoint(c, 0, 0, panel).x;
  }

  private int right(Component c) {
    return SwingUtilities.convertPoint(c, c.getWidth(), 0, panel).x;
  }

  private int top(Component c) {
    return SwingUtilities.convertPoint(c, 0, 0, panel).y;
  }

  private int bottom(Component c) {
    return SwingUtilities.convertPoint(c, 0, c.getHeight(), panel).y;
  }

  private int middle(Component c) {
    return SwingUtilities.convertPoint(c, 0, c.getHeight() / 2, panel).y;
  }
}
