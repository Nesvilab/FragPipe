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

package org.nesvilab.fragpipe.dialogs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;

import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.util.ArrayList;
import java.util.List;
import javax.swing.JButton;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.JViewport;
import javax.swing.LookAndFeel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabel;
import org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabelAnnotation;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtAnnotationTable.ExpNameToAnnotationFile;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.WorkArea;

/**
 * The annotation dialog of a TMT-Integrator experiment, under FlatLaf with FragPipe's theme: on a 1280x720 screen it
 * fits with its buttons in view however many reagents there are, its table takes the room the window gains, it cannot
 * be made smaller than it packs to, and it opens centred where its owner is. The window is packed offscreen, never
 * shown.
 */
public class QuantLabelAnnotationDialogLayoutTest {

  /** A 1280x720 screen less a 48 px taskbar */
  private static final Rectangle SMALL = new Rectangle(0, 0, 1280, 672);
  private static LookAndFeel previous;

  @BeforeClass
  public static void useTheTheme() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previous = UIManager.getLookAndFeel();
    SwingUtilities.invokeAndWait(SwingUtils::setLaf);
  }

  @AfterClass
  public static void restoreLookAndFeel() throws Exception {
    if (previous != null) {
      SwingUtilities.invokeAndWait(() -> {
        try {
          UIManager.setLookAndFeel(previous);
        } catch (Exception e) {
          throw new IllegalStateException(e);
        }
      });
    }
  }

  @After
  public void useTheScreensAgain() {
    WorkArea.simulate(null);
  }

  @Test
  public void itFitsASmallScreenWithManyReagentsAndItsTableTakesTheRoom() throws Exception {
    WorkArea.simulate(SMALL);
    // TMT-35 with light, medium and heavy: 105 rows
    final QuantLabel tmt35 = QuantLabel.LABELS.stream().filter(l -> l.getName().equals("TMT-35")).findFirst()
        .orElseThrow();
    final List<QuantLabelAnnotation> rows = new ArrayList<>();
    for (String prefix : List.of("light", "medium", "heavy")) {
      tmt35.getReagentNames().forEach(r -> rows.add(new QuantLabelAnnotation(prefix + "_" + r, prefix + "_plex1_" + r)));
    }
    final Object[] got = new Object[7];
    final QuantLabelAnnotationDialog[] dialog = new QuantLabelAnnotationDialog[1];
    SwingUtilities.invokeAndWait(() -> dialog[0] = new QuantLabelAnnotationDialog(null,
        new ExpNameToAnnotationFile("plex1", List.of(), ""), "TMT-35", rows));
    // the minimum size is set on a later event, once the window is packed
    SwingUtilities.invokeAndWait(() -> {
      final QuantLabelAnnotationDialog d = dialog[0];
      try {
        got[0] = d.getSize();
        got[6] = d.getMinimumSize();
        got[1] = d.isResizable();
        got[2] = buttonsInView(d.getContentPane());
        final JViewport viewport = tableViewport(d.getContentPane());
        got[3] = viewport.getHeight();
        d.setSize(d.getWidth(), d.getHeight() + 100);
        d.validate();
        got[4] = viewport.getHeight();
        got[5] = buttonsInView(d.getContentPane());
      } finally {
        d.dispose();
      }
    });
    final Dimension size = (Dimension) got[0];
    assertTrue("fits a 1280x720 screen: " + size, size.width <= SMALL.width - WorkArea.MARGIN
        && size.height <= SMALL.height - WorkArea.MARGIN);
    assertTrue("resizable: the table takes the room", (Boolean) got[1]);
    assertTrue("Save and Cancel in view", (Boolean) got[2]);
    assertEquals("the table takes the 100 px the window gains", (Integer) got[3] + 100, (int) (Integer) got[4]);
    assertTrue("Save and Cancel in view in the taller window", (Boolean) got[5]);
    assertEquals("no smaller than it packs to, so that the table keeps its rows", size, got[6]);
  }

  @Test
  public void itShowsEighteenRowsWhereTheScreenHasTheRoom() throws Exception {
    WorkArea.simulate(new Rectangle(0, 0, 1920, 1032)); // 1920x1080 less a 48 px taskbar
    final int[] got = new int[2];
    SwingUtilities.invokeAndWait(() -> {
      final QuantLabelAnnotationDialog d = new QuantLabelAnnotationDialog(null,
          new ExpNameToAnnotationFile("plex1", List.of(), ""), "TMT-18", null);
      try {
        final JViewport viewport = tableViewport(d.getContentPane());
        got[0] = viewport.getHeight();
        got[1] = ((JTable) viewport.getView()).getRowHeight();
      } finally {
        d.dispose();
      }
    });
    assertEquals(QuantLabelAnnotationDialog.VISIBLE_ROWS * got[1], got[0]);
  }

  /** Placed once packed, at its size: centred, not its top left corner at the centre. */
  @Test
  public void itOpensCentredWhereItsOwnerIs() throws Exception {
    final Rectangle[] got = new Rectangle[2];
    SwingUtilities.invokeAndWait(() -> {
      final QuantLabelAnnotationDialog d = new QuantLabelAnnotationDialog(null,
          new ExpNameToAnnotationFile("plex1", List.of(), ""), "TMT-6", null);
      try {
        got[0] = d.getBounds();
        got[1] = d.getGraphicsConfiguration().getBounds();
      } finally {
        d.dispose();
      }
    });
    final Rectangle w = got[0];
    final Rectangle screen = got[1];
    // centred on the screen, as there is no owner; Window.setLocationRelativeTo centres on the work area's height
    assertTrue("centred across: " + w + " on " + screen,
        Math.abs(w.x + w.width / 2 - (screen.x + screen.width / 2)) <= 1);
    assertTrue("centred down, within the taskbar's height: " + w + " on " + screen,
        Math.abs(w.y + w.height / 2 - (screen.y + screen.height / 2)) <= 80);
  }

  private static JViewport tableViewport(Container root) {
    for (Component c : root.getComponents()) {
      if (c instanceof JScrollPane && ((JScrollPane) c).getViewport().getView() instanceof JTable) {
        return ((JScrollPane) c).getViewport();
      }
      if (c instanceof Container) {
        final JViewport v = tableViewport((Container) c);
        if (v != null) {
          return v;
        }
      }
    }
    return null;
  }

  /** Whether every button with a text lies whole in the window's content. */
  private static boolean buttonsInView(Container content) {
    final List<JButton> buttons = buttons(content);
    assertNotNull(buttons);
    for (JButton b : buttons) {
      final Rectangle at = SwingUtilities.convertRectangle(b.getParent(), b.getBounds(), content);
      if (at.y + at.height > content.getHeight() || at.x + at.width > content.getWidth()) {
        return false;
      }
    }
    return !buttons.isEmpty();
  }

  /** The buttons with a text under {@code root}, at any depth, but those in a scroll pane's view. */
  private static List<JButton> buttons(Container root) {
    final List<JButton> all = new ArrayList<>();
    for (Component c : root.getComponents()) {
      if (c instanceof JViewport) {
        continue;
      }
      if (c instanceof JButton && !((JButton) c).getText().isEmpty()) {
        all.add((JButton) c);
      } else if (c instanceof Container) {
        all.addAll(buttons((Container) c));
      }
    }
    return all;
  }
}
