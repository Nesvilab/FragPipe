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
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import com.formdev.flatlaf.util.UIScale;
import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import javax.swing.JButton;
import javax.swing.JDialog;
import javax.swing.JTextField;
import javax.swing.JViewport;
import javax.swing.LookAndFeel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.dialogs.MassOffsetsAssignDialog.Operation;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.Context;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.WorkArea;

/**
 * The mass offset dialogs' windows, under FlatLaf with FragPipe's theme, on a 1280x720 screen: the editor and the
 * paste dialog fit it however many offsets there are and can be resized, but not made smaller than they pack to; the
 * form to set sites and ions packs, 16 px from its last field to its buttons, and keeps its buttons in view when a
 * problem with a field appears. Every window is packed offscreen, never shown.
 */
public class MassOffsetsDialogsLayoutTest {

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

  private static void assertFits(String what, Dimension size) {
    assertTrue(what + " fits a 1280x720 screen: " + size, size.width <= SMALL.width - WorkArea.MARGIN
        && size.height <= SMALL.height - WorkArea.MARGIN);
  }

  @Test
  public void theEditorFitsASmallScreenWithManyOffsetsAndCanBeResized() throws Exception {
    WorkArea.simulate(SMALL);
    final List<MassOffset> offsets = new ArrayList<>();
    offsets.add(new MassOffset(0));
    for (int i = 1; i < 900; i++) {
      offsets.add(new MassOffset(i + 0.5, "ST", new double[]{204.08667, 366.13949}, new double[]{0, 203.07937},
          new double[0]));
    }
    final Object[] got = new Object[4];
    final JDialog[] d = new JDialog[1];
    SwingUtilities.invokeAndWait(() -> d[0] = new MassOffsetsEditorDialog(null, offsets, false, Context.none()));
    // the minimum size is set on a later event, once the window is packed
    SwingUtilities.invokeAndWait(() -> {
      try {
        got[0] = d[0].getSize();
        got[1] = d[0].isResizable();
        got[2] = buttonsInView(d[0]);
        got[3] = d[0].getMinimumSize();
      } finally {
        d[0].dispose();
      }
    });
    assertFits("the editor", (Dimension) got[0]);
    assertTrue("resizable: the table takes the room", (Boolean) got[1]);
    assertTrue("OK and Cancel in view", (Boolean) got[2]);
    assertEquals("no smaller than it packs to, so that the table keeps its rows", got[0], got[3]);
  }

  @Test
  public void thePasteDialogFitsASmallScreenAndCanBeResized() throws Exception {
    WorkArea.simulate(SMALL);
    final Object[] got = new Object[4];
    final JDialog[] d = new JDialog[1];
    SwingUtilities.invokeAndWait(() -> d[0] = MassOffsetsAssignDialog.createPaste(null, new LinkedHashSet<>(),
        "79.96633\n15.9949\n"));
    SwingUtilities.invokeAndWait(() -> {
      try {
        got[0] = d[0].getSize();
        got[1] = d[0].isResizable();
        got[2] = buttonsInView(d[0]);
        got[3] = d[0].getMinimumSize();
      } finally {
        d[0].dispose();
      }
    });
    assertFits("the paste dialog", (Dimension) got[0]);
    assertTrue("resizable: the text to paste takes the room", (Boolean) got[1]);
    assertTrue("Add offsets and Cancel in view", (Boolean) got[2]);
    assertEquals("no smaller than it packs to", got[0], got[3]);
  }

  @Test
  public void theFormToSetSitesAndIonsPacksAndKeepsItsButtonsInViewWhenAProblemAppears() throws Exception {
    final Object[] got = new Object[6];
    SwingUtilities.invokeAndWait(() -> {
      final MassOffsetsAssignDialog d = MassOffsetsAssignDialog.createAssign(null, 3, 7);
      try {
        got[0] = d.isResizable();
        got[5] = gapAboveButtons(d);
        final int before = d.getHeight();
        d.setField(1, Operation.REPLACE, "204.08667, abc, 366.13949, xyz");
        d.validate();
        got[1] = d.getHeight() > before;
        got[2] = buttonsInView(d);
        d.setField(1, Operation.REPLACE, "204.08667");
        d.validate();
        got[3] = buttonsInView(d);
        got[4] = d.getHeight() == before;
      } finally {
        d.dispose();
      }
    });
    assertFalse("a small form: not resizable", (Boolean) got[0]);
    assertTrue("the window grows by the lines of the problem", (Boolean) got[1]);
    assertTrue("Apply and Cancel in view with the problem", (Boolean) got[2]);
    assertTrue("and once it is fixed", (Boolean) got[3]);
    assertTrue("and packs back to its height without it", (Boolean) got[4]);
    assertEquals("16 px from the last field to the buttons: no hidden row's gap", UIScale.scale(16), got[5]);
  }

  /** The gap from the bottom of the last text field to the top of the buttons under it. */
  private static int gapAboveButtons(JDialog d) {
    final Container content = d.getContentPane();
    int fieldsBottom = 0;
    for (JTextField f : descendants(content, JTextField.class)) {
      final Rectangle at = SwingUtilities.convertRectangle(f.getParent(), f.getBounds(), content);
      fieldsBottom = Math.max(fieldsBottom, at.y + at.height);
    }
    int buttonsTop = Integer.MAX_VALUE;
    for (JButton b : buttons(content)) {
      final Rectangle at = SwingUtilities.convertRectangle(b.getParent(), b.getBounds(), content);
      if (at.y >= fieldsBottom) {
        buttonsTop = Math.min(buttonsTop, at.y);
      }
    }
    return buttonsTop - fieldsBottom;
  }

  /** The components of {@code type} under {@code root}, at any depth. */
  private static <T extends Component> List<T> descendants(Container root, Class<T> type) {
    final List<T> all = new ArrayList<>();
    for (Component c : root.getComponents()) {
      if (type.isInstance(c)) {
        all.add(type.cast(c));
      }
      if (c instanceof Container) {
        all.addAll(descendants((Container) c, type));
      }
    }
    return all;
  }

  /** Whether every button with a text lies whole in the window's content. */
  private static boolean buttonsInView(JDialog d) {
    final Container content = d.getContentPane();
    for (JButton b : buttons(content)) {
      final Rectangle at = SwingUtilities.convertRectangle(b.getParent(), b.getBounds(), content);
      if (at.y + at.height > content.getHeight() || at.x + at.width > content.getWidth()) {
        return false;
      }
    }
    return true;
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
