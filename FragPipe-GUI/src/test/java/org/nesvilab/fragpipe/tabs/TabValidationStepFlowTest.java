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
import static org.nesvilab.utils.swing.PanelTestSupport.descendants;
import static org.nesvilab.utils.swing.PanelTestSupport.find;
import static org.nesvilab.utils.swing.PanelTestSupport.setSelected;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.util.Arrays;
import java.util.List;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.SwingUtilities;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.nesvilab.fragpipe.messages.NoteConfigStatics;
import org.nesvilab.fragpipe.tabs.StepFlow.Node;
import org.nesvilab.fragpipe.theme.Spacing;
import org.nesvilab.utils.swing.Card;

/**
 * The diagram of steps in the Validation tab's top bar: five nodes after Run validation tools, numbered 1 to 5 as the
 * cards are, each lit exactly while its step will run, so all grey while Run validation tools is off. Step 2 names the
 * validator the radio buttons pick and keeps its width when the pick changes. The diagram only shows: it names no
 * component, so a workflow saves nothing of it, it sits outside the cards Run validation tools enables, and it does not
 * make the page wider.
 */
public class TabValidationStepFlowTest {

  private static final String MASTER = "run-validation-tab";
  /** The Run check box of each step, in run order; step 2's is PSM validation's. */
  private static final String[] RUN_KEYS = {"run-msbooster", "run-psm-validation", "run-ptmprophet-rs",
      "run-protein-prophet", "run-report"};
  private static final String[] TITLES = {"Rescoring (MSBooster)", "PSM validation", "PTM site localization",
      "Protein inference (ProteinProphet)", "FDR filter and report"};

  @Rule
  public final NoteConfigStatics statics = new NoteConfigStatics();

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** Five nodes, numbered 1 to 5 in run order, each naming its tool. */
  @Test
  public void theNodesNameTheStepsInRunOrder() throws Exception {
    final TabValidation tab = build(TabValidation::new);
    pickValidator(tab, TabValidation.PERCOLATOR);
    final List<Node> nodes = flow(tab).nodes();
    assertEquals(Arrays.asList(1, 2, 3, 4, 5),
        nodes.stream().map(n -> n.step().number).collect(Collectors.toList()));
    assertEquals(Arrays.asList("MSBooster", "Percolator", "PTMProphet-rs", "ProteinProphet", "FDR filter and report"),
        nodes.stream().map(Node::getText).collect(Collectors.toList()));
  }

  /**
   * For every combination of the five Run check boxes, with Run validation tools on, a node is lit exactly while its
   * step's box is ticked.
   */
  @Test
  public void eachNodeIsLitExactlyWhileItsStepRuns() throws Exception {
    final TabValidation tab = build(TabValidation::new);
    settle(() -> setSelected(tab, MASTER, true));
    final List<Node> nodes = flow(tab).nodes();
    for (int combination = 0; combination < 1 << RUN_KEYS.length; combination++) {
      final int c = combination;
      settle(() -> {
        for (int step = 0; step < RUN_KEYS.length; step++) {
          setSelected(tab, RUN_KEYS[step], (c & 1 << step) != 0);
        }
      });
      for (int step = 0; step < RUN_KEYS.length; step++) {
        final boolean ticked = (c & 1 << step) != 0;
        assertEquals("combination " + Integer.toBinaryString(c) + ": step " + (step + 1) + " lit", ticked,
            nodes.get(step).isOn());
        assertEquals("combination " + Integer.toBinaryString(c) + ": step " + (step + 1) + " tooltip",
            title(tab, step) + (ticked ? ": runs" : ": does not run"), nodes.get(step).getToolTipText());
      }
    }
  }

  /**
   * With Run validation tools off, no step runs and every node is grey, though every box stays ticked; on again, the
   * nodes light up again. The diagram itself is not greyed out with the cards.
   */
  @Test
  public void withRunValidationToolsOffEveryNodeIsGrey() throws Exception {
    final TabValidation tab = build(TabValidation::new);
    settle(() -> {
      setSelected(tab, MASTER, true);
      for (String key : RUN_KEYS) {
        setSelected(tab, key, true);
      }
    });
    final StepFlow flow = flow(tab);
    assertTrue("all lit with every step on", flow.nodes().stream().allMatch(Node::isOn));

    settle(() -> setSelected(tab, MASTER, false));
    for (Node node : flow.nodes()) {
      assertFalse("step " + node.step().number + " grey with Run validation tools off", node.isOn());
      assertTrue("step " + node.step().number + " still drawn", node.isVisible());
    }
    assertTrue("the diagram is not greyed out with the cards", flow.isEnabled());

    settle(() -> setSelected(tab, MASTER, true));
    assertTrue("all lit again", flow.nodes().stream().allMatch(Node::isOn));
  }

  /**
   * Step 2 names the validator the radio buttons pick, in its label and its tooltip, and is as wide under either, so
   * the diagram does not move when the pick changes.
   */
  @Test
  public void stepTwoNamesThePickedValidatorAndKeepsItsWidth() throws Exception {
    final TabValidation tab = build(TabValidation::new);
    final Node node = flow(tab).nodes().get(1);

    pickValidator(tab, TabValidation.PERCOLATOR);
    assertEquals(TabValidation.PERCOLATOR, node.getText());
    assertEquals("PSM validation (Percolator): runs", node.getToolTipText());
    assertTrue(node.isOn());
    final int width = node.getPreferredSize().width;

    pickValidator(tab, TabValidation.PEPTIDE_PROPHET);
    assertEquals(TabValidation.PEPTIDE_PROPHET, node.getText());
    assertEquals("PSM validation (PeptideProphet): runs", node.getToolTipText());
    assertTrue(node.isOn());
    assertEquals("as wide under PeptideProphet as under Percolator", width, node.getPreferredSize().width);
  }

  /** A workflow load can tick the boxes off the event dispatch thread; the diagram follows all the same. */
  @Test
  public void aChangeOffTheEventDispatchThreadIsShown() throws Exception {
    final TabValidation tab = build(TabValidation::new);
    settle(() -> {
      setSelected(tab, MASTER, true);
      setSelected(tab, "run-protein-prophet", false);
    });
    final Node node = flow(tab).nodes().get(3);
    assertFalse(node.isOn());

    assertFalse(SwingUtilities.isEventDispatchThread());
    setSelected(tab, "run-protein-prophet", true);
    settle(() -> {});
    assertTrue(node.isOn());
  }

  /**
   * The diagram sits in the top bar right after Run validation tools, outside every card, names no component, and
   * makes the bar no wider than the cards under it, so the page needs no more width than before.
   */
  @Test
  public void theDiagramSitsInTheBarAfterRunValidationToolsAndWidensNothing() throws Exception {
    final TabValidation tab = build(TabValidation::new);
    final StepFlow flow = flow(tab);
    final Component master = find(tab, MASTER);
    final Container bar = master.getParent();
    assertSame("in the bar with Run validation tools", bar, flow.getParent());
    final List<Component> inBar = Arrays.asList(bar.getComponents());
    assertEquals("right after Run validation tools", inBar.indexOf(master) + 1, inBar.indexOf(flow));
    assertNull("outside every card", SwingUtilities.getAncestorOfClass(Card.class, flow));

    // laid out as wide as the window at 1280 px gives the page, the diagram stays beside the check box rather than
    // taking a share of the width left over
    settle(() -> {
      tab.setSize(1234, 900);
      layOutDeep(tab);
    });
    // the gap between groups: 16 px with FragPipe's spacing installed, MigLayout's own paragraph gap without it
    final int gap = flow.getX() - (master.getX() + master.getWidth());
    final int most = 2 * UIScale.scale(Spacing.PARA);
    assertTrue("the diagram starts " + gap + " px after Run validation tools, a gap between groups (at most " + most
        + " px), not a share of the width left over", gap >= 0 && gap <= most);

    assertNull("the diagram has no name", flow.getName());
    for (Component c : descendants(flow)) {
      assertNull("nothing in the diagram has a name: " + c, c.getName());
    }

    final Component cards = tab.getComponent(1);
    assertSame("the cards are under the bar", bar, tab.getComponent(0));
    assertTrue("the bar, " + bar.getMinimumSize().width + " px, is no wider than the cards, "
            + cards.getMinimumSize().width + " px",
        bar.getMinimumSize().width <= cards.getMinimumSize().width);
  }

  /** Lays out {@code c} at its size, then each container under it at the size it got. */
  private static void layOutDeep(Container c) {
    c.invalidate();
    c.doLayout();
    for (Component child : c.getComponents()) {
      if (child instanceof Container) {
        layOutDeep((Container) child);
      }
    }
  }

  private static StepFlow flow(Container tab) {
    final List<Component> flows = descendants(tab).stream().filter(c -> c instanceof StepFlow)
        .collect(Collectors.toList());
    assertEquals("one diagram of steps", 1, flows.size());
    return (StepFlow) flows.get(0);
  }

  /** The card title the tooltip of step {@code step}, from 0, names. */
  private static String title(Container tab, int step) {
    if (step != 1) {
      return TITLES[step];
    }
    final boolean percolator = ((AbstractButton) find(tab, "run-percolator")).isSelected();
    return TITLES[1] + " (" + (percolator ? TabValidation.PERCOLATOR : TabValidation.PEPTIDE_PROPHET) + ")";
  }

  /**
   * Picks {@code validator} with Run validation tools and PSM validation on. Percolator is picked while PSM validation
   * is off: picked while it runs, Percolator's radio button sets MSFragger's output type, and this test has no
   * MSFragger tab.
   */
  private static void pickValidator(Container tab, String validator) throws Exception {
    settle(() -> {
      setSelected(tab, MASTER, true);
      setSelected(tab, "run-psm-validation", false);
    });
    settle(() -> setSelected(tab, TabValidation.PERCOLATOR.equals(validator) ? "run-percolator"
        : "run-peptide-prophet", true));
    settle(() -> setSelected(tab, "run-psm-validation", true));
  }
}
