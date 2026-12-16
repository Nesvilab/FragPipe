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

import java.awt.Dimension;
import java.awt.GraphicsConfiguration;
import java.awt.GraphicsDevice;
import java.awt.GraphicsEnvironment;
import java.awt.HeadlessException;
import java.awt.Insets;
import java.awt.MouseInfo;
import java.awt.Point;
import java.awt.PointerInfo;
import java.awt.Rectangle;
import java.awt.event.ComponentAdapter;
import java.awt.event.ComponentEvent;
import java.awt.geom.AffineTransform;
import java.util.ArrayList;
import java.util.List;
import javax.swing.JFrame;
import javax.swing.Timer;

/**
 * A frame that cannot be dragged narrower or shorter than its minimum size ({@link #setMinimumSize}), also on a
 * scaled Windows screen.
 *
 * <p>Windows stops a window's border at the minimum tracking size the window gives it, in the screen's pixels. The
 * JDK gives Windows the frame's minimum size in Java's own units, unscaled (AwtWindow::WmGetMinMaxInfo in
 * awt_Window.cpp, in OpenJDK 17, 21 and its main line as of 2026). At 175% scaling, a frame with a minimum width of
 * 1380 could then be dragged down to 789. So when the Windows peer asks for the minimum size, this frame gives it in
 * pixels at the scaling of its screen, rounded as the JDK rounds, and Windows stops each border right at the minimum.
 *
 * <p>When the frame moves to a screen scaled less, or its screen's scaling is lowered, Windows fits the frame to the
 * new scaling before Java hears of it, holding it to the minimum it last got, in pixels at the old scaling: the frame
 * would grow. So while the frame lies across screens scaled differently, as it does all the way while it is dragged
 * from one to the other, it gives the minimum at the scaling of the least scaled of them; maximized or minimized, at
 * the least scaled screen's. The frame can also jump to another screen without lying across both, as with
 * Windows+Shift+arrow keys, or its screen's scaling can change; if Windows grew it then, it is put back to the size it
 * had.
 *
 * <p>Windows reads the minimum once as a drag of a border starts, and holds the frame to it by keeping the border
 * opposite the one dragged where the drag puts it: a minimum raised partway through would move the frame sideways. So
 * the frame gives a higher minimum only once it has stayed put for {@link #SETTLE_MS} with the mouse pointer off its
 * border, where the pointer is all through such a drag. Then, a frame that a drag left under its minimum, as one
 * across screens scaled differently can be, is put back to it.
 *
 * <p>Everywhere else, Java sees the minimum size as set. On other systems, this frame is a plain {@link JFrame}.
 */
public class MinimumSizeFrame extends JFrame {

  /** Milliseconds the frame stays put before it counts as no longer being moved or resized. */
  static final int SETTLE_MS = 300;
  /** Milliseconds after the frame was put on another screen, or its screen scaled anew, by when Windows fitted it. */
  static final int FIT_MS = 200;
  /** How far inside what a frame shows, in Java's units, the mouse pointer can grab its border. */
  private static final int GRIP = 8;
  /** How often the frame is put back to its minimum, from the same bounds, before it gives up. */
  private static final int PUT_BACKS = 3;

  /** The class and method of the Windows peer that hands the minimum size to Windows. */
  private static final String PEER = "sun.awt.windows.WWindowPeer";
  private static final String PEER_METHOD = "updateMinimumSize";
  private static final boolean WINDOWS = System.getProperty("os.name", "").startsWith("Windows");

  /** The scaling of the minimum size this frame last gave Windows, and that minimum in pixels; null before then. */
  private AffineTransform givenScale;
  private Dimension givenPixels;
  /** Whether the frame was moved or resized less than SETTLE_MS ago, or has not stayed put since. */
  private boolean moving;
  /** The frame's bounds as last moved or resized, and before that; null before then. */
  private Rectangle changedTo;
  private Rectangle changedFrom;
  /** The frame's bounds when it last stayed put, not under its minimum; null before then. */
  private Rectangle settledBounds;
  /** The bounds the frame was last put back to its minimum from, and how many times in a row from those. */
  private Rectangle putBackFrom;
  private int putBacks;
  /**
   * The size, in Java's units, that Windows may have grown the frame to, fitting it to a lower scaling, and the size
   * the frame had before; null when there is none to look at.
   */
  private Dimension grownTo;
  private Dimension grownFrom;
  private final Timer settle = new Timer(SETTLE_MS, e -> settled(getBounds()));
  private final Timer fit = new Timer(FIT_MS, e -> unGrow());

  public MinimumSizeFrame() {
    settle.setRepeats(false);
    fit.setRepeats(false);
    if (!WINDOWS) {
      return;
    }
    addComponentListener(new ComponentAdapter() {
      @Override
      public void componentMoved(ComponentEvent e) {
        changed(getBounds());
      }

      @Override
      public void componentResized(ComponentEvent e) {
        changed(getBounds());
      }
    });
    addPropertyChangeListener("graphicsConfiguration", e -> rescaled());
    addWindowStateListener(e -> {
      unGrow(); // a frame maximized or minimized before Windows grew it is put back once restored
      followScreens(); // a maximized frame can keep the minimum it has until it is restored (handToWindows)
    });
  }

  @Override
  public Dimension getMinimumSize() {
    final Dimension min = super.getMinimumSize();
    if (WINDOWS && isMinimumSizeSet() && askedByWindowsPeer()) {
      givenScale = scaleToGive();
      givenPixels = toPixels(min, givenScale);
      return givenPixels;
    }
    return min;
  }

  @Override
  public void dispose() {
    settle.stop();
    fit.stop();
    super.dispose();
  }

  /** The frame was moved or resized, to {@code now}. */
  void changed(Rectangle now) {
    if (!now.equals(changedTo)) {
      changedFrom = changedTo;
      changedTo = now;
    }
    moving = true;
    settle.restart();
    followScreens();
  }

  /** The frame has stayed put, at {@code now}, for {@link #SETTLE_MS}. */
  void settled(Rectangle now) {
    if (pointerOnBorder()) {
      settle.restart(); // a drag of the border may not be over
      return;
    }
    moving = false;
    if (isUnderMinimum(now)) {
      putBacks = now.equals(putBackFrom) ? putBacks + 1 : 1;
      putBackFrom = now;
      if (putBacks <= PUT_BACKS) {
        // the border kept is the one that did not move in the last change Java heard of, if not since
        putBack(now, now.equals(changedTo) ? changedFrom : changedTo);
        moving = true; // to settle again, though Windows may not report the frame put back
        settle.restart();
      }
      return;
    }
    putBackFrom = null;
    settledBounds = now;
    followScreens();
  }

  /**
   * Puts the frame back to the size it {@code had} where Windows grew it, fitting it to a lower scaling, to
   * {@code grownTo}: the minimum it held it to at the higher scaling, in Java's units at the lower one.
   */
  void unGrow(Dimension grownTo, Dimension had) {
    if (!isMinimumSizeSet()) {
      return;
    }
    final Dimension min = super.getMinimumSize();
    final Dimension size = getSize();
    final int width = ungrown(size.width, grownTo.width, Math.max(min.width, had.width));
    final int height = ungrown(size.height, grownTo.height, Math.max(min.height, had.height));
    if (width != size.width || height != size.height) {
      setSize(width, height);
    }
  }

  /** Whether the mouse pointer is on the frame's border, as it is all through a drag of the border. */
  boolean pointerOnBorder() {
    final GraphicsConfiguration own = getGraphicsConfiguration();
    if (!isShowing() || own == null) {
      return false;
    }
    final PointerInfo pointer;
    try {
      pointer = MouseInfo.getPointerInfo();
    } catch (HeadlessException | SecurityException e) {
      return false;
    }
    if (pointer == null) {
      return false;
    }
    // Java gives the pointer's place in units of the screen it is on (MouseInfo.cpp)
    final GraphicsConfiguration at = pointer.getDevice().getDefaultConfiguration();
    final Point p = pointer.getLocation();
    final Point where = toPixels(new Rectangle(p.x, p.y, 0, 0), at.getBounds(), at.getDefaultTransform()).getLocation();
    final AffineTransform scale = own.getDefaultTransform();
    final Rectangle inside = toPixels(shown(), own.getBounds(), scale);
    inside.grow(-clipRound(GRIP * scale.getScaleX()), -clipRound(GRIP * scale.getScaleY()));
    return toPixels(getBounds(), own.getBounds(), scale).contains(where) && !inside.contains(where);
  }

  /** The scaling of the screen the frame is on. */
  AffineTransform screenScale() {
    final GraphicsConfiguration gc = getGraphicsConfiguration();
    return gc != null ? gc.getDefaultTransform() : new AffineTransform();
  }

  /**
   * The scaling of the least scaled screen the frame lies on: its own, or another it reaches into; for a maximized or
   * minimized frame, which Windows can put on any screen, of the least scaled of all.
   */
  AffineTransform screensScale() {
    final GraphicsConfiguration own = getGraphicsConfiguration();
    if (own == null) {
      return new AffineTransform();
    }
    final List<Screen> screens = new ArrayList<>();
    final Rectangle desktop = new Rectangle();
    for (GraphicsDevice device : GraphicsEnvironment.getLocalGraphicsEnvironment().getScreenDevices()) {
      final GraphicsConfiguration gc = device.getDefaultConfiguration();
      final Screen screen = new Screen(toPixels(gc.getBounds(), gc.getBounds(), gc.getDefaultTransform()),
          gc.getDefaultTransform());
      screens.add(screen);
      desktop.add(screen.pixels());
    }
    if (getExtendedState() != NORMAL) {
      return leastScale(desktop, screens, own.getDefaultTransform());
    }
    // a frame put flush against a screen's edge reaches into the next screen only with the border it is resized by
    return leastScale(toPixels(shown(), own.getBounds(), own.getDefaultTransform()), screens,
        own.getDefaultTransform());
  }

  /**
   * What the frame shows, in Java's units: its bounds less the border Windows resizes it by, which lies outside. The
   * border at the top is as thick as the one at the bottom.
   */
  private Rectangle shown() {
    final Rectangle r = getBounds();
    final Insets in = getInsets();
    return new Rectangle(r.x + in.left, r.y + in.bottom, r.width - in.left - in.right, r.height - 2 * in.bottom);
  }

  /**
   * The least scaling among {@code own} and those of the {@code screens} that {@code frame} reaches into, all in the
   * desktop's pixels.
   */
  static AffineTransform leastScale(Rectangle frame, List<Screen> screens, AffineTransform own) {
    double x = own.getScaleX();
    double y = own.getScaleY();
    for (Screen screen : screens) {
      if (screen.pixels().intersects(frame)) {
        x = Math.min(x, screen.scale().getScaleX());
        y = Math.min(y, screen.scale().getScaleY());
      }
    }
    return AffineTransform.getScaleInstance(x, y);
  }

  /** A screen: its bounds in the desktop's pixels, and its scaling. */
  record Screen(Rectangle pixels, AffineTransform scale) {
  }

  /**
   * {@code r}, in Java's units on the screen with {@code screen} bounds and {@code scale}, in the desktop's pixels.
   * Java puts a screen at its origin in pixels and measures from there in its own units
   * (AwtWin32GraphicsDevice::ScaleUpAbsX, and Win32GraphicsConfig.getBounds).
   */
  static Rectangle toPixels(Rectangle r, Rectangle screen, AffineTransform scale) {
    final Dimension size = toPixels(r.getSize(), scale);
    return new Rectangle(screen.x + clipRound((r.x - screen.x) * scale.getScaleX()),
        screen.y + clipRound((r.y - screen.y) * scale.getScaleY()), size.width, size.height);
  }

  /**
   * {@code size} in pixels at {@code scale}, rounded as the JDK rounds Java's units to pixels on Windows
   * (AwtWin32GraphicsDevice::ClipRound), so that a frame as wide as its minimum stays exactly that wide.
   */
  static Dimension toPixels(Dimension size, AffineTransform scale) {
    return new Dimension(clipRound(size.width * scale.getScaleX()), clipRound(size.height * scale.getScaleY()));
  }

  /** {@code pixels} in Java's units at {@code scale}, rounded as the JDK rounds (AwtWin32GraphicsDevice::ScaleDownX). */
  static Dimension toUnits(Dimension pixels, AffineTransform scale) {
    return new Dimension(clipRound(pixels.width / scale.getScaleX()), clipRound(pixels.height / scale.getScaleY()));
  }

  private static int clipRound(double v) {
    return (int) Math.ceil(v - 0.5);
  }

  /**
   * The frame is on another screen, or its screen is scaled anew: hands Windows the minimum at the scaling now. Moved
   * to a lower scaling than the minimum Windows has is at, the frame may have grown; once Windows has fitted it, it is
   * put back to the size it had. Moved on again before then, it keeps its size in Java's units, as Windows fits it.
   */
  private void rescaled() {
    final Dimension heldTo = givenPixels;
    final AffineTransform heldAt = givenScale;
    final Rectangle had = settledBounds;
    changed(getBounds());
    final AffineTransform scale = screenScale();
    if (grownTo == null && heldTo != null && had != null && lower(scale, heldAt)) {
      grownTo = toUnits(heldTo, scale);
      grownFrom = had.getSize();
    }
    if (grownTo != null) {
      fit.restart();
    }
  }

  /** Puts the frame back to the size it had if Windows grew it ({@link #rescaled}); or, not NORMAL, once it is. */
  private void unGrow() {
    if (grownTo == null || getExtendedState() != NORMAL) {
      return;
    }
    unGrow(grownTo, grownFrom);
    grownTo = null;
    grownFrom = null;
  }

  /** {@code size}, or what the frame {@code had} where Windows grew it to {@code grownTo} from that. */
  private static int ungrown(int size, int grownTo, int had) {
    return Math.abs(size - grownTo) <= 1 && size > had ? had : size;
  }

  /** Whether {@code a} scales less than {@code b}, across or down. */
  private static boolean lower(AffineTransform a, AffineTransform b) {
    return a.getScaleX() < b.getScaleX() || a.getScaleY() < b.getScaleY();
  }

  /**
   * The scaling to give Windows the minimum at: that of the screens the frame lies on ({@link #screensScale}), but,
   * while the frame is moved or resized, no higher than the one Windows has.
   */
  private AffineTransform scaleToGive() {
    final AffineTransform scale = screensScale();
    if (!moving || givenScale == null) {
      return scale;
    }
    return AffineTransform.getScaleInstance(Math.min(scale.getScaleX(), givenScale.getScaleX()),
        Math.min(scale.getScaleY(), givenScale.getScaleY()));
  }

  /** Gives Windows the minimum at {@link #scaleToGive}, when that is not what it last got. */
  private void followScreens() {
    if (isMinimumSizeSet() && !scaleToGive().equals(givenScale)) {
      handToWindows();
    }
  }

  /**
   * Hands the minimum size to Windows again. Java also makes a frame narrower or shorter than its minimum as big as
   * that, which a maximized frame would not stay: one under its minimum, on a screen narrower than the minimum is,
   * keeps the minimum Windows has.
   */
  private void handToWindows() {
    final Dimension min = super.getMinimumSize();
    if ((getExtendedState() & MAXIMIZED_BOTH) != 0 && (getWidth() < min.width || getHeight() < min.height)) {
      return;
    }
    setMinimumSize(min);
  }

  /** Whether the frame, at {@code bounds}, is narrower or shorter than its minimum, and neither minimized nor maximized. */
  private boolean isUnderMinimum(Rectangle bounds) {
    if (!isMinimumSizeSet() || getExtendedState() != NORMAL) {
      return false;
    }
    final Dimension min = super.getMinimumSize();
    return bounds.width < min.width || bounds.height < min.height;
  }

  /**
   * Puts the frame, resized under its minimum to {@code b}, back to it. Resized by its left or top border, it keeps
   * its right or bottom border where it {@code was}; Java's units on a scaled screen can put that border a unit off.
   */
  private void putBack(Rectangle b, Rectangle was) {
    final Dimension min = super.getMinimumSize();
    final int width = Math.max(b.width, min.width);
    final int height = Math.max(b.height, min.height);
    final boolean byLeft = was != null && b.x != was.x && Math.abs(b.x + b.width - was.x - was.width) <= 1;
    final boolean byTop = was != null && b.y != was.y && Math.abs(b.y + b.height - was.y - was.height) <= 1;
    setBounds(byLeft ? was.x + was.width - width : b.x, byTop ? was.y + was.height - height : b.y, width, height);
  }

  /** Whether the Windows peer is asking, to hand the minimum size to Windows. */
  private static boolean askedByWindowsPeer() {
    return StackWalker.getInstance().walk(frames -> frames.limit(6)
        .anyMatch(f -> PEER.equals(f.getClassName()) && PEER_METHOD.equals(f.getMethodName())));
  }
}
