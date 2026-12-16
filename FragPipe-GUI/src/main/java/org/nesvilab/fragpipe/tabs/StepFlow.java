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

import com.formdev.flatlaf.ui.FlatUIUtils;
import com.formdev.flatlaf.util.UIScale;
import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.FontMetrics;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.Insets;
import java.awt.geom.Path2D;
import java.awt.geom.RoundRectangle2D;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.function.BooleanSupplier;
import java.util.function.Supplier;
import javax.swing.AbstractButton;
import javax.swing.Icon;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import javax.swing.border.Border;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.theme.StepBadgeIcon;

/**
 * A diagram of the steps a tab runs, in the order they run: one node per step, joined by arrows. The Validation tab
 * shows it in its top bar, after Run validation tools. A node is the step's number in a badge, as its card's title
 * has it ({@link StepBadgeIcon}), then a short label, the tool's name, in a rounded outline. A step that will run is
 * drawn in the accent color, its outline and its filled badge; one that will not is grey, its label in the disabled
 * text color. Every step is always drawn, and each node is as wide as the widest label it can show, so the diagram
 * keeps its width whatever runs.
 *
 * <p>The diagram only shows: it has no name, so a workflow saves nothing of it, and a click on it does nothing. Each
 * node's tooltip names its step's card and says whether the step runs. It follows the buttons it {@link #watch}es: a
 * change of their selection or of their enabled state redraws it, on the event dispatch thread, from what each step's
 * {@link Step#runs} says then.
 */
final class StepFlow extends JPanel {

  /** Room between the end of an arrow and the node at each side of it, before scaling. */
  static final int ARROW_MARGIN = 4;
  /** The length of an arrow's shaft and head, before scaling. */
  static final int ARROW_LENGTH = 14;

  private final List<Node> nodes = new ArrayList<>();

  StepFlow(Step... steps) {
    super(new MigLayout(new LC().insets("0").gridGap("0", "0"), new AC(), new AC().align("center")));
    setOpaque(false);
    for (int i = 0; i < steps.length; i++) {
      if (i > 0) {
        add(new Arrow());
      }
      final Node node = new Node(steps[i]);
      nodes.add(node);
      add(node);
    }
    refresh();
  }

  /**
   * Redraws the diagram whenever one of {@code buttons} is selected or deselected, or enabled or disabled; null
   * entries are skipped. A workflow load can change them off the event dispatch thread, so the redraw goes there.
   */
  void watch(AbstractButton... buttons) {
    for (AbstractButton b : buttons) {
      if (b == null) {
        continue;
      }
      b.addItemListener(e -> refreshOnEdt());
      b.addPropertyChangeListener("enabled", e -> refreshOnEdt());
    }
  }

  /** The nodes, in run order. */
  List<Node> nodes() {
    return Collections.unmodifiableList(nodes);
  }

  /** Reads every step's label and whether it runs, and redraws the nodes that changed. */
  void refresh() {
    for (Node node : nodes) {
      node.update();
    }
  }

  private void refreshOnEdt() {
    if (SwingUtilities.isEventDispatchThread()) {
      refresh();
    } else {
      SwingUtilities.invokeLater(this::refresh);
    }
  }

  /**
   * One step: its number, the label it shows now and every label it can show, the title of its card, which its
   * tooltip names, and whether it runs.
   */
  static final class Step {
    final int number;
    final Supplier<String> label;
    final List<String> labels;
    final Supplier<String> title;
    final BooleanSupplier runs;

    private Step(int number, Supplier<String> label, List<String> labels, Supplier<String> title,
        BooleanSupplier runs) {
      this.number = number;
      this.label = label;
      this.labels = labels;
      this.title = title;
      this.runs = runs;
    }

    /** A step that always shows {@code label}. */
    static Step of(int number, String label, Supplier<String> title, BooleanSupplier runs) {
      return new Step(number, () -> label, Collections.singletonList(label), title, runs);
    }

    /** A step whose label changes, always to one of {@code labels}. */
    static Step of(int number, Supplier<String> label, List<String> labels, Supplier<String> title,
        BooleanSupplier runs) {
      return new Step(number, label, Collections.unmodifiableList(new ArrayList<>(labels)), title, runs);
    }
  }

  /**
   * A step's node: a label whose icon is the step's badge and whose border is the rounded outline. Its width is that
   * of its widest label, so the node keeps its width when its label changes.
   */
  static final class Node extends JLabel {

    /** Room above and below the badge, and at the left of it, before scaling: the badge sits centered in the end of the outline. */
    static final int PAD = 3;
    /** Room at the right of the label, before scaling. */
    static final int PAD_RIGHT = 10;
    /** Room between the badge and the label, before scaling. */
    static final int GAP = 6;

    private final Step step;
    private boolean on;

    Node(Step step) {
      this.step = step;
      setIcon(new Badge());
      setIconTextGap(UIScale.scale(GAP));
      setBorder(new Outline());
      update();
    }

    /** The step this node draws. */
    Step step() {
      return step;
    }

    /** Whether the node is drawn as a step that runs. */
    boolean isOn() {
      return on;
    }

    /** Reads the step's label and whether it runs, and redraws the node if either changed. */
    void update() {
      if (step == null) {
        return; // the constructor of JLabel calls updateUI, before step is set
      }
      final String label = step.label.get();
      final boolean runs = step.runs.getAsBoolean();
      final boolean changed = runs != on || !label.equals(getText());
      on = runs;
      if (!label.equals(getText())) {
        setText(label);
      }
      setForeground(on ? UIManager.getColor("Label.foreground")
          : FragPipeTheme.disabledForeground(Color.GRAY));
      setToolTipText(step.title.get() + (on ? ": runs" : ": does not run"));
      if (changed) {
        repaint();
      }
    }

    @Override
    public void updateUI() {
      super.updateUI();
      update(); // the look and feel's colors, not the ones of the one before
    }

    /** As wide as the widest label the step can show, and as tall as a label with the badge. */
    @Override
    public Dimension getPreferredSize() {
      final Dimension d = super.getPreferredSize();
      if (step == null) {
        return d;
      }
      final FontMetrics fm = getFontMetrics(getFont());
      int text = fm.stringWidth(getText());
      for (String s : step.labels) {
        text = Math.max(text, fm.stringWidth(s));
      }
      final Insets in = getInsets();
      d.width = in.left + getIcon().getIconWidth() + getIconTextGap() + text + in.right;
      return d;
    }

    @Override
    public Dimension getMinimumSize() {
      return getPreferredSize();
    }

    @Override
    public Dimension getMaximumSize() {
      return getPreferredSize();
    }

    /** The step's number, filled in the accent color while the step runs. */
    private final class Badge implements Icon {

      @Override
      public void paintIcon(Component c, Graphics g, int x, int y) {
        StepBadgeIcon.paintBadge(c, g, x, y, step.number, on);
      }

      @Override
      public int getIconWidth() {
        return StepBadgeIcon.diameter();
      }

      @Override
      public int getIconHeight() {
        return StepBadgeIcon.diameter();
      }
    }

    /** The rounded outline, as round at its ends as the node is tall: accent while the step runs, grey otherwise. */
    private final class Outline implements Border {

      @Override
      public Insets getBorderInsets(Component c) {
        final int pad = UIScale.scale(PAD);
        return new Insets(pad, pad, pad, UIScale.scale(PAD_RIGHT));
      }

      @Override
      public boolean isBorderOpaque() {
        return false;
      }

      @Override
      public void paintBorder(Component c, Graphics g, int x, int y, int width, int height) {
        final Graphics2D g2 = (Graphics2D) g.create();
        try {
          FlatUIUtils.setRenderingHints(g2);
          final float line = UIScale.scale(1f);
          g2.setColor(on ? StepBadgeIcon.onColor() : StepBadgeIcon.offColor());
          g2.setStroke(new BasicStroke(line));
          final float h = height - line;
          g2.draw(new RoundRectangle2D.Float(x + line / 2, y + line / 2, width - line, h, h, h));
        } finally {
          g2.dispose();
        }
      }
    }
  }

  /** A plain grey arrow from one node to the next. */
  static final class Arrow extends JComponent {

    @Override
    public Dimension getPreferredSize() {
      return new Dimension(UIScale.scale(2 * ARROW_MARGIN + ARROW_LENGTH), UIScale.scale(Node.PAD * 2)
          + StepBadgeIcon.diameter());
    }

    @Override
    public Dimension getMinimumSize() {
      return getPreferredSize();
    }

    @Override
    public Dimension getMaximumSize() {
      return getPreferredSize();
    }

    @Override
    protected void paintComponent(Graphics g) {
      final Graphics2D g2 = (Graphics2D) g.create();
      try {
        FlatUIUtils.setRenderingHints(g2);
        g2.setColor(StepBadgeIcon.offColor());
        g2.setStroke(new BasicStroke(UIScale.scale(1.2f), BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
        final float y = getHeight() / 2f;
        final float x0 = UIScale.scale(ARROW_MARGIN);
        final float x1 = getWidth() - UIScale.scale(ARROW_MARGIN);
        final float head = UIScale.scale(4f);
        final Path2D.Float p = new Path2D.Float();
        p.moveTo(x0, y);
        p.lineTo(x1, y);
        p.moveTo(x1 - head, y - head);
        p.lineTo(x1, y);
        p.lineTo(x1 - head, y + head);
        g2.draw(p);
      } finally {
        g2.dispose();
      }
    }
  }
}
