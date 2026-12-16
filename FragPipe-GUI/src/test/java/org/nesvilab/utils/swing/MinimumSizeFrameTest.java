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

package org.nesvilab.utils.swing;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotNull;

import java.awt.Dimension;
import java.awt.Frame;
import java.awt.GraphicsEnvironment;
import java.awt.Rectangle;
import java.awt.geom.AffineTransform;
import java.util.List;
import org.junit.Assume;
import org.junit.Test;
import org.nesvilab.utils.swing.MinimumSizeFrame.Screen;

/**
 * {@link MinimumSizeFrame} gives the Windows peer its minimum size in pixels, rounded as the JDK rounds, at the scaling
 * of the least scaled screen it lies on, raised only once it stays put; Java everywhere else sees the minimum size as
 * set. Left under its minimum, it is put back to it, and grown by a jump to another screen, back to the size it had.
 * The frames here take scalings of their own in place of the screens', so that the tests tell one scaling from another
 * on any screen.
 */
public class MinimumSizeFrameTest {

  /** A screen at 175%, 3840 pixels wide, and one at 100% to its right. */
  private static final List<Screen> SCREENS = List.of(
      new Screen(new Rectangle(0, 0, 3840, 2160), AffineTransform.getScaleInstance(1.75, 1.75)),
      new Screen(new Rectangle(3840, 0, 1920, 1080), new AffineTransform()));

  @Test
  public void pixelsAreRoundedAsTheJdkRounds() {
    // 301 x 1.25 = 376.25 and 201 x 1.25 = 251.25: the JDK rounds both down; rounding up would make the frame one
    // unit wider than its minimum.
    assertEquals(new Dimension(376, 251),
        MinimumSizeFrame.toPixels(new Dimension(301, 201), AffineTransform.getScaleInstance(1.25, 1.25)));
    // 1380 x 1.75 = 2415 exactly; 3 x 1.5 = 4.5 rounds down, as the JDK's ClipRound does
    assertEquals(new Dimension(2415, 4),
        MinimumSizeFrame.toPixels(new Dimension(1380, 3), AffineTransform.getScaleInstance(1.75, 1.5)));
    // and back: 2416 / 1.75 = 1380.57 rounds up, 7 / 2 = 3.5 down
    assertEquals(new Dimension(1381, 3),
        MinimumSizeFrame.toUnits(new Dimension(2416, 7), AffineTransform.getScaleInstance(1.75, 2)));
  }

  @Test
  public void aFrameIsPlacedInPixelsFromItsScreensOrigin() {
    final AffineTransform at175 = AffineTransform.getScaleInstance(1.75, 1.75);
    assertEquals(new Rectangle(2625, 175, 2415, 1225),
        MinimumSizeFrame.toPixels(new Rectangle(1500, 100, 1380, 700), new Rectangle(0, 0, 2194, 1234), at175));
    // a screen left of the main one: Java puts it at its origin in pixels, and measures from there in its units
    assertEquals(new Rectangle(-2560 + 150, 30, 300, 150), MinimumSizeFrame.toPixels(new Rectangle(-2560 + 100, 20,
        200, 100), new Rectangle(-2560, 0, 1707, 960), AffineTransform.getScaleInstance(1.5, 1.5)));
  }

  @Test
  public void theMinimumIsAtTheScalingOfTheLeastScaledScreenTheFrameLiesOn() {
    final AffineTransform own = SCREENS.get(0).scale();
    assertEquals("on its own screen only", own,
        MinimumSizeFrame.leastScale(new Rectangle(100, 100, 2415, 1225), SCREENS, own));
    assertEquals("flush against the next screen", own,
        MinimumSizeFrame.leastScale(new Rectangle(3840 - 2415, 100, 2415, 1225), SCREENS, own));
    assertEquals("reaching into the next screen, scaled less", new AffineTransform(),
        MinimumSizeFrame.leastScale(new Rectangle(3840 - 2414, 100, 2415, 1225), SCREENS, own));
    assertEquals("dragged on to the screen scaled less, before Windows moves it there", new AffineTransform(),
        MinimumSizeFrame.leastScale(new Rectangle(3000, 100, 2415, 1225), SCREENS, own));
  }

  @Test
  public void javaSeesTheMinimumSizeAsSet() throws Exception {
    assumeDisplay();
    final Dimension[] min = new Dimension[2];
    PanelTestSupport.settle(() -> {
      // no peer: Windows would hold the frame to the minimum this one gives it at a scaling not its screen's
      final Recording frame = new Recording(2);
      try {
        frame.setMinimumSize(new Dimension(300, 200));
        min[0] = frame.getMinimumSize();
        frame.setSize(100, 100); // Java keeps the frame at its minimum
        min[1] = frame.getSize();
      } finally {
        frame.dispose();
      }
    });
    assertEquals(new Dimension(300, 200), min[0]);
    assertEquals(new Dimension(300, 200), min[1]);
  }

  @Test
  public void theWindowsPeerGetsTheMinimumAtTheScalingOfItsScreensRaisedOnceTheFrameStaysPut() throws Exception {
    assumeWindows();
    final Dimension[] got = new Dimension[4];
    final int[] asked = new int[2];
    PanelTestSupport.settle(() -> {
      final Recording frame = packed(1.25);
      try {
        frame.setMinimumSize(new Dimension(301, 201));
        got[0] = frame.fromPeer;
        frame.scale = 2; // its border dragged off a screen at 125%, so that it lies on one at 200% only
        frame.changed(frame.getBounds());
        got[1] = frame.fromPeer;
        frame.settled(frame.getBounds());
        got[2] = frame.fromPeer;
        frame.scale = 1; // dragged into a screen at 100%
        frame.changed(frame.getBounds());
        got[3] = frame.fromPeer;
        asked[0] = frame.askedByPeer;
        frame.changed(frame.getBounds()); // moved again, on the same screens
        asked[1] = frame.askedByPeer;
      } finally {
        frame.dispose();
      }
    });
    assertNotNull("the Windows peer asked for the minimum size", got[0]);
    assertEquals("in pixels at 125%, rounded as the JDK rounds", new Dimension(376, 251), got[0]);
    assertEquals("while it is dragged, Windows keeps the lower minimum it has", new Dimension(376, 251), got[1]);
    assertEquals("once it stays put, in pixels at 200%", new Dimension(602, 402), got[2]);
    assertEquals("dragged into a screen scaled less, at once in pixels at 100%", new Dimension(301, 201), got[3]);
    assertEquals("on the same screens, Windows keeps the minimum it has", asked[0], asked[1]);
  }

  @Test
  public void underItsMinimumTheFrameIsPutBackToItKeepingTheBorderNotDragged() throws Exception {
    assumeDisplay();
    final Rectangle[] got = new Rectangle[2];
    PanelTestSupport.settle(() -> {
      final Recording frame = new Recording(1);
      try {
        frame.setBounds(100, 100, 400, 300);
        frame.setMinimumSize(new Dimension(300, 200));
        frame.changed(new Rectangle(100, 100, 400, 300));
        // left so by a drag of its right border, as a frame across screens scaled differently can be, with no event
        frame.settled(new Rectangle(100, 100, 250, 300));
        got[0] = frame.getBounds();
        frame.changed(new Rectangle(100, 100, 400, 300));
        // by a drag of its top-left corner; Java's units put its right border at 499, a unit off
        frame.changed(new Rectangle(251, 250, 248, 150));
        frame.settled(new Rectangle(251, 250, 248, 150));
        got[1] = frame.getBounds();
      } finally {
        frame.dispose();
      }
    });
    assertEquals(new Rectangle(100, 100, 300, 300), got[0]);
    assertEquals("the right and bottom borders stay at 500 and 400", new Rectangle(200, 200, 300, 200), got[1]);
  }

  @Test
  public void grownByAJumpToAScreenScaledLessTheFrameGetsTheSizeItHadBack() throws Exception {
    assumeDisplay();
    final Dimension[] got = new Dimension[2];
    PanelTestSupport.settle(() -> {
      final Recording frame = new Recording(1);
      try {
        frame.setMinimumSize(new Dimension(300, 200));
        // as wide as Windows held the frame to at the higher scaling it left, in units of the lower one
        frame.setSize(1380, 250);
        frame.unGrow(new Dimension(1380, 480), new Dimension(836, 250));
        got[0] = frame.getSize();
        frame.setSize(1382, 250); // not what Windows held it to: the user made it so wide
        frame.unGrow(new Dimension(1380, 480), new Dimension(836, 250));
        got[1] = frame.getSize();
      } finally {
        frame.dispose();
      }
    });
    assertEquals(new Dimension(836, 250), got[0]);
    assertEquals(new Dimension(1382, 250), got[1]);
  }

  @Test
  public void aMaximizedFrameNarrowerThanItsMinimumStaysMaximized() throws Exception {
    assumeDisplay();
    final int[] handed = new int[2];
    PanelTestSupport.settle(() -> {
      final Recording frame = new Recording(1);
      try {
        frame.setBounds(0, 0, 1500, 700);
        frame.setMinimumSize(new Dimension(1380, 480));
        // maximized on a screen narrower than the minimum, which Java would make the frame as wide as
        frame.state = Frame.MAXIMIZED_BOTH;
        frame.width = 1280;
        final int before = frame.minimumSizeSet;
        frame.scale = 1.5; // on a screen scaled otherwise
        frame.changed(new Rectangle(0, 0, 1280, 700));
        handed[0] = frame.minimumSizeSet - before;
        frame.state = Frame.NORMAL;
        frame.width = -1;
        frame.changed(frame.getBounds());
        handed[1] = frame.minimumSizeSet - before;
      } finally {
        frame.dispose();
      }
    });
    assertEquals("maximized and narrower than its minimum, the frame keeps the minimum it has", 0, handed[0]);
    assertEquals("restored, it hands the minimum to Windows again", 1, handed[1]);
  }

  private static void assumeDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  private static void assumeWindows() {
    assumeDisplay();
    Assume.assumeTrue("the minimum goes to Windows through its own peer",
        System.getProperty("os.name", "").startsWith("Windows"));
  }

  /** A frame on screens at {@code scale}, packed so that it has its Windows peer and big enough that no minimum here holds it. */
  private static Recording packed(double scale) {
    final Recording frame = new Recording(scale);
    frame.setPreferredSize(new Dimension(800, 600));
    frame.pack();
    return frame;
  }

  /**
   * On screens at a scaling of its own, remembers the minimum size it last gave the Windows peer, and counts how often
   * the peer asked and the minimum size was set. Its extended state and width can be set too.
   */
  private static final class Recording extends MinimumSizeFrame {

    double scale;
    int state = NORMAL;
    int width = -1;
    Dimension fromPeer;
    int askedByPeer;
    int minimumSizeSet;

    Recording(double scale) {
      this.scale = scale;
    }

    @Override
    AffineTransform screensScale() {
      return AffineTransform.getScaleInstance(scale, scale);
    }

    @Override
    AffineTransform screenScale() {
      return screensScale();
    }

    @Override
    public int getExtendedState() {
      return state;
    }

    @Override
    boolean pointerOnBorder() {
      return false; // wherever the mouse is
    }

    @Override
    public int getWidth() {
      return width >= 0 ? width : super.getWidth();
    }

    @Override
    public void setMinimumSize(Dimension minimumSize) {
      minimumSizeSet++;
      super.setMinimumSize(minimumSize);
    }

    @Override
    public Dimension getMinimumSize() {
      final Dimension d = super.getMinimumSize();
      if (StackWalker.getInstance().walk(s -> s.limit(4).anyMatch(
          f -> f.getClassName().equals("sun.awt.windows.WWindowPeer") && f.getMethodName().equals("updateMinimumSize")))) {
        fromPeer = d;
        askedByPeer++;
      }
      return d;
    }
  }
}
