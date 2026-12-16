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

import java.awt.Component;
import java.awt.Container;
import java.awt.Dimension;
import java.awt.GraphicsConfiguration;
import java.awt.GraphicsEnvironment;
import java.awt.Insets;
import java.awt.Rectangle;
import java.awt.Toolkit;
import java.awt.Window;
import java.awt.event.HierarchyEvent;
import java.beans.PropertyChangeEvent;
import java.beans.PropertyChangeListener;
import javax.swing.JRootPane;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.RootPaneContainer;
import javax.swing.SwingUtilities;

/**
 * The work area of the screen a window opens on (the screen less its taskbar), and the caps that keep a dialog within
 * it with {@value #MARGIN} px to spare each way, so that its buttons always show. The screen is the one of the window's
 * owner, as a dialog opens over its owner, else the default screen. A dialog whose long content (help text, a stack
 * trace, a list of files) could make it too tall scrolls that content in its own scroll pane, capped with
 * {@link #capScroll}; a window sized by its code is capped with {@link #fit}.
 *
 * <pre>
 *   final JScrollPane scroll = WorkArea.capScroll(new JScrollPane(textArea));   // before the dialog is packed
 *   ...
 *   dialog.pack();
 *   WorkArea.fit(dialog);                                                        // a window as a whole
 * </pre>
 */
public final class WorkArea {

  /** Room left free around a window in the work area, each way: to move it, and to see what is behind it. */
  public static final int MARGIN = 40;
  /** Marks a scroll pane whose preferred size {@link #cap} set. */
  private static final String CAPPED = WorkArea.class.getName() + ".capped";
  /** The property change a component fires as it becomes displayable in a parent, or stops being. */
  private static final String ANCESTOR = "ancestor";
  /** The work area every cap uses instead of the screens', or null: see {@link #simulate}. */
  private static volatile Rectangle simulated;

  private WorkArea() {
  }

  /**
   * Makes every cap use {@code workArea} as the work area, whatever screen a window is on; null goes back to the
   * screens. For pictures of the dialogs as they open on a screen of another size than this computer's (the
   * screenshots task), not for FragPipe itself.
   */
  public static void simulate(Rectangle workArea) {
    simulated = workArea == null ? null : new Rectangle(workArea);
  }

  /**
   * The work area of the screen a window of {@code c} opens on: that of {@code c}'s window's owner (a window takes its
   * owner's screen when it is made), else of {@code c}'s window or of {@code c}, else of the default screen. Null with
   * no screen at all (headless).
   */
  public static Rectangle of(Component c) {
    final Rectangle sim = simulated;
    if (sim != null) {
      return new Rectangle(sim);
    }
    if (GraphicsEnvironment.isHeadless()) {
      return null;
    }
    final GraphicsConfiguration gc = screenOf(c);
    final Rectangle b = gc.getBounds();
    final Insets in = Toolkit.getDefaultToolkit().getScreenInsets(gc);
    return new Rectangle(b.x + in.left, b.y + in.top, b.width - in.left - in.right, b.height - in.top - in.bottom);
  }

  /**
   * The largest size a window of {@code c} takes: the work area ({@link #of}) less {@link #MARGIN} each way. Null with
   * no screen at all.
   */
  public static Dimension room(Component c) {
    final Rectangle area = of(c);
    return area == null ? null
        : new Dimension(Math.max(0, area.width - MARGIN), Math.max(0, area.height - MARGIN));
  }

  /**
   * Shrinks {@code w}, packed or sized already, to the room it has ({@link #room}) where it is larger, and returns
   * it. A window that fits is left as it is.
   */
  public static <W extends Window> W fit(W w) {
    final Dimension room = room(w);
    if (room == null) {
      return w;
    }
    final Dimension size = w.getSize();
    if (size.width > room.width || size.height > room.height) {
      w.setSize(Math.min(size.width, room.width), Math.min(size.height, room.height));
      w.validate();
    }
    return w;
  }

  /**
   * Caps {@code scroll}, the scroll pane of a dialog's long content, so that its window fits the room it has
   * ({@link #room}): when the scroll pane becomes displayable in its window, as the window is packed, it gives up the
   * height and the width by which the window would be larger than that room, down to its minimum size. Its view then
   * scrolls, and the rest of the window, its buttons among them, shows whole. Call it before the window is packed.
   * Returns {@code scroll}.
   */
  public static <S extends JScrollPane> S capScroll(S scroll) {
    scroll.addHierarchyListener(e -> {
      if ((e.getChangeFlags() & HierarchyEvent.DISPLAYABILITY_CHANGED) != 0 && scroll.isDisplayable()) {
        final Window w = SwingUtilities.getWindowAncestor(scroll);
        final Dimension room = w == null ? null : room(w);
        if (room != null) {
          cap(scroll, w, room);
          capAgainWithTheLookAndFeelsTitleBar(scroll, w, room);
        }
      }
    });
    return scroll;
  }

  /**
   * Caps {@code scroll} again once the look and feel has given its window the title bar it shows with, when that comes
   * later in the same pass of making the window displayable. FlatLaf puts its own title bar in the window's root pane
   * in place of the system's in the root pane's "ancestor" event, which {@code JComponent.addNotify} fires after the
   * root pane's children, the scroll pane among them, became displayable, and before {@code pack} measures the window.
   * The two title bars differ in height by a pixel at a display scale such as 175%, so a scroll pane capped with the
   * system's leaves its window a pixel taller than its room. The cap takes the {@code room} of the first: the window
   * and its screen are the same, and the screen's work area is not read again, which on X11 a Java that does not keep
   * it reads from the X server (over X forwarding, a round trip over the network).
   */
  private static void capAgainWithTheLookAndFeelsTitleBar(JScrollPane scroll, Window w, Dimension room) {
    if (!(w instanceof RootPaneContainer)) {
      return;
    }
    final JRootPane root = ((RootPaneContainer) w).getRootPane();
    if (root == null) {
      return;
    }
    final PropertyChangeListener again = new PropertyChangeListener() {
      @Override
      public void propertyChange(PropertyChangeEvent e) {
        root.removePropertyChangeListener(ANCESTOR, this);
        // added after the look and feel's listener, so it runs after it
        if (e.getNewValue() == w && scroll.isDisplayable() && SwingUtilities.getWindowAncestor(scroll) == w) {
          cap(scroll, w, room);
        }
      }
    };
    root.addPropertyChangeListener(ANCESTOR, again);
    // The event comes, if at all, in the same addNotify: when the scroll pane became displayable with its window, not
    // when it was added to a window already displayable. On the EDT that addNotify ends before the listener goes. A
    // window made displayable on another thread could still be in it when an idle EDT ran the removal, so there the
    // listener waits for the root pane's next "ancestor" event, at the latest as the window is disposed.
    if (SwingUtilities.isEventDispatchThread()) {
      SwingUtilities.invokeLater(() -> root.removePropertyChangeListener(ANCESTOR, again));
    }
  }

  /** Caps {@code scroll} now, in {@code w}, the window it is in, to {@code room}, w's {@link #room}: see {@link #capScroll}. */
  private static void cap(JScrollPane scroll, Window w, Dimension room) {
    if (Boolean.TRUE.equals(scroll.getClientProperty(CAPPED))) {
      // measured again at its own size, as on another screen
      scroll.setPreferredSize(null);
      scroll.putClientProperty(CAPPED, null);
      invalidateUp(scroll);
    }
    // a table puts its header in its scroll pane as it becomes displayable, after this: put it there now, to measure it
    final Component view = scroll.getViewport().getView();
    if (view instanceof JTable && scroll.getColumnHeader() == null && ((JTable) view).getTableHeader() != null) {
      scroll.setColumnHeaderView(((JTable) view).getTableHeader());
    }
    final Dimension window = w.getPreferredSize();
    // the window's layouts measured it before all of it is displayable: they measure it again as it is packed
    invalidateTree(w);
    final int overW = window.width - room.width;
    final int overH = window.height - room.height;
    if (overW <= 0 && overH <= 0) {
      return;
    }
    final Dimension pref = scroll.getPreferredSize();
    final Dimension min = scroll.getMinimumSize();
    scroll.setPreferredSize(new Dimension(overW > 0 ? Math.max(min.width, pref.width - overW) : pref.width,
        overH > 0 ? Math.max(min.height, pref.height - overH) : pref.height));
    scroll.putClientProperty(CAPPED, Boolean.TRUE);
    invalidateUp(scroll);
  }

  /** Marks every container in {@code c} for a new layout: their layout managers drop the sizes they hold. */
  private static void invalidateTree(Container c) {
    c.invalidate();
    for (Component child : c.getComponents()) {
      if (child instanceof Container) {
        invalidateTree((Container) child);
      }
    }
  }

  /**
   * Marks {@code c} and every container above it for a new layout, so that each measures it anew: a preferred size set
   * in code marks nothing by itself (see {@code FormLayouts.relayout}).
   */
  private static void invalidateUp(Component c) {
    for (Component p = c; p != null; p = p.getParent()) {
      p.invalidate();
    }
  }

  /** The screen a window of {@code c} opens on: see {@link #of}. */
  private static GraphicsConfiguration screenOf(Component c) {
    final Window w = c == null ? null : c instanceof Window ? (Window) c : SwingUtilities.getWindowAncestor(c);
    GraphicsConfiguration gc = null;
    if (w != null) {
      final Window owner = w.getOwner();
      gc = owner != null && owner.isShowing() ? owner.getGraphicsConfiguration() : w.getGraphicsConfiguration();
    }
    if (gc == null && c != null) {
      gc = c.getGraphicsConfiguration();
    }
    if (gc == null) {
      gc = GraphicsEnvironment.getLocalGraphicsEnvironment().getDefaultScreenDevice().getDefaultConfiguration();
    }
    return gc;
  }

  /** For tests: whether {@link #cap} set the preferred size of {@code c}. */
  static boolean isCapped(Container c) {
    return c instanceof JScrollPane && Boolean.TRUE.equals(((JScrollPane) c).getClientProperty(CAPPED));
  }
}
