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

package org.nesvilab.fragpipe.tools.ionquant;

import static org.junit.Assert.assertEquals;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import javax.swing.LookAndFeel;
import javax.swing.UIManager;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.tools.philosopher.ReportPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The IonQuant card on Quant › DDA MS1 is compact, and so are its two groups, under FlatLaf with FragPipe's theme as
 * FragPipe runs: its content 8 px above the outline below, Basic and Advanced options 10 px apart, rows 4 px apart, and
 * 10 px above each section of the advanced options ({@link Card#compact}, {@link FormGroup#compact}).
 */
public class QuantPanelLabelfreeCompactTest {

  /** What the panel reads from the bus, or posts there, as in {@link QuantPanelLabelfreeMbrWithinGroupTest}. */
  private static final List<Class<?>> STICKIES = Arrays.asList(NoteConfigIonQuant.class, ReportPanel.class,
      QuantPanelLabelfree.class);

  private static LookAndFeel previous;
  private final Map<Class<?>, Object> previousStickies = new HashMap<>();
  private final List<Object> built = new ArrayList<>();

  @BeforeClass
  public static void useTheTheme() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previous = UIManager.getLookAndFeel();
    PanelTestSupport.settle(SwingUtils::setLaf);
  }

  @AfterClass
  public static void restoreLookAndFeel() throws Exception {
    if (previous != null) {
      PanelTestSupport.settle(() -> {
        try {
          UIManager.setLookAndFeel(previous);
        } catch (Exception e) {
          throw new IllegalStateException(e);
        }
      });
    }
  }

  @Before
  public void takeOffStickies() throws Exception {
    for (Class<?> c : STICKIES) {
      previousStickies.put(c, Bus.removeStickyEvent(c));
    }
    built.add(PanelTestSupport.build(ReportPanel::new));
  }

  @After
  public void putBackStickies() {
    for (Object panel : built) {
      if (Bus.isRegistered(panel)) {
        Bus.unregister(panel);
      }
    }
    for (Class<?> c : STICKIES) {
      Bus.removeStickyEvent(c);
      if (previousStickies.get(c) != null) {
        Bus.postSticky(previousStickies.get(c));
      }
    }
  }

  @Test
  public void theIonQuantCardAndItsGroupsAreCompact() throws Exception {
    final QuantPanelLabelfree panel = PanelTestSupport.build(QuantPanelLabelfree::new);
    built.add(panel);
    final int[] got = new int[5];
    PanelTestSupport.settle(() -> {
      layOut(panel, 1200);
      final Card card = (Card) PanelTestSupport.descendants(panel).stream().filter(Card.class::isInstance)
          .findFirst().orElseThrow();
      final List<FormGroup> groups = PanelTestSupport.descendants(card).stream().filter(FormGroup.class::isInstance)
          .map(FormGroup.class::cast).collect(Collectors.toList());
      final FormGroup basic = groups.get(0);
      final FormGroup advanced = groups.get(1);
      // the advanced options' section headers, in the order added: feature detection, MBR, intensity, other
      final List<Component> sections = Arrays.stream(advanced.getComponents())
          .filter(c -> c instanceof GroupHeader && c != advanced.header()).collect(Collectors.toList());
      final Component minScans = PanelTestSupport.find(panel, "ionquant.minscans");
      final Component mzTol = PanelTestSupport.find(panel, "ionquant.mztol");
      final Component formula = PanelTestSupport.find(panel, "ionquant.formula");
      got[0] = card.getInsets().bottom;
      got[1] = advanced.getY() - (basic.getY() + basic.getHeight());
      got[2] = sections.get(0).getY() - (advanced.header().getY() + advanced.header().getHeight());
      got[3] = mzTol.getY() - (minScans.getY() + minScans.getHeight());
      got[4] = sections.get(1).getY() - (formula.getY() + formula.getHeight());
    });
    final int line = Math.max(1, UIScale.scale(1));
    assertEquals("8 px above the card's outline below", line + UIScale.scale(8), got[0]);
    assertEquals("Basic and Advanced options 10 px apart", UIScale.scale(10), got[1]);
    assertEquals("4 px from the group's title to its first section", UIScale.scale(4), got[2]);
    assertEquals("rows 4 px apart", UIScale.scale(4), got[3]);
    assertEquals("10 px above a section", UIScale.scale(10), got[4]);
  }

  private static void layOut(Container root, int width) {
    for (int pass = 0; pass < 3; pass++) {
      root.setSize(width, root.getPreferredSize().height);
      layOutTree(root);
    }
  }

  private static void layOutTree(Container c) {
    c.doLayout();
    for (Component child : c.getComponents()) {
      if (child instanceof Container) {
        layOutTree((Container) child);
      }
    }
  }
}
