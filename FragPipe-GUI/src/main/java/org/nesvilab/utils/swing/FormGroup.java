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

import com.formdev.flatlaf.util.UIScale;
import java.awt.Color;
import java.awt.Component;
import java.awt.Dimension;
import java.awt.Graphics;
import java.awt.Rectangle;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JPanel;
import net.miginfocom.layout.BoundSize;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.ConstraintParser;
import net.miginfocom.layout.LC;
import net.miginfocom.layout.UnitValue;
import net.miginfocom.swing.MigLayout;
import net.miginfocom.swing.SwingContainerWrapper;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.theme.Spacing;
import org.nesvilab.utils.SwingUtils;

/**
 * A group of settings in a card ({@link Card}): an optional title row, the title and a 1 px rule ({@link GroupHeader}),
 * then rows of label/control pairs. A row has up to {@code pairs} pairs side by side, 16 px apart ({@code para}). The
 * labels of each pair make one left-aligned column, so the controls of a pair start at one edge, and the controls of
 * a pair flow in one cell, 6 px apart. Rows are 6 px apart and 6 px below the title; {@link #unrel} puts 12 px above
 * the next row, {@link #para} 16. A field takes its width by kind ({@link FieldWidth}): only a field marked
 * {@link FieldWidth#FILL} fills, as wide as what is left of the row. A hidden component takes no room, and a row whose
 * components are all hidden takes none either, its gap included. A {@link #compact} group puts its rows 4 px apart, and
 * 8 and 10 px above the rows {@link #unrel} and {@link #para} start.
 *
 * <p>The items of a {@link #row}:
 * <ul>
 *   <li>a {@code String} starts a pair with that label;</li>
 *   <li>a {@link FormEntry} starts a pair with its label ({@link FormEntry#label}, its colon dropped) and its
 *   component, or, if it shows no label, adds its component to the pair;</li>
 *   <li>{@link #label(Component)} starts a pair with a component of its own in the label column, such as a check box
 *   or a shortened label ({@link #label(FormEntry, String)});</li>
 *   <li>{@link #NEXT} moves on to the next pair and starts it without a label. It always moves on, also as the first
 *   item: {@code row(NEXT, c)} leaves the first pair empty and puts {@code c} under the second;</li>
 *   <li>any other component is a control of the pair.</li>
 * </ul>
 * A row of controls without labels starts at the label column, and if it has only one pair, spans the row. The
 * controls of a row's last pair span what is left of the row: a row with fewer pairs than the group widens none of the
 * columns to its right, and a field there that fills reaches the group's right edge.
 *
 * <p>The group adds the components given as they are, without names of its own: the labels it makes and the title
 * row carry none, so a saved workflow has the same keys, and each control stays under the panel it is added in.
 * {@link #alignLabels} lines up the label columns of groups stacked in one column, and {@link #alignColumns} their
 * control columns too.
 *
 * <pre>
 *   FormGroup peak = new FormGroup("Peak matching");
 *   peak.row(fePrecursorTolUnits, fePrecursorTolLo.comp, new JLabel("-"), fePrecursorTolHi.comp);
 *   peak.row("Isotope error", uiTextIsotopes);
 *   peak.row(uiCheckClipNTerm);                       // no label: spans the row
 *   peak.indent(uiCheckAdjustOffsets);                // 21 px in, under the check box above
 *   peak.unrel().row(feCmdOpts);                      // 12 px above
 *   peak.span(new Note("..."));                       // across all columns
 * </pre>
 */
public class FormGroup extends JPanel {

  /**
   * In {@link #row}: moves on to the next label/control pair and starts it without a label. As the first item it
   * leaves the first pair empty: {@code row(NEXT, c)} puts {@code c} under the second pair's label column.
   */
  public static final Object NEXT = new Object() {
    @Override
    public String toString() {
      return "NEXT";
    }
  };

  private final int pairs;
  private final MigLayout mig;
  private final GroupHeader header;
  private final List<List<Component>> labelsByPair = new ArrayList<>();
  private final Set<Component> indentedLabels = new HashSet<>();
  private final List<HeaderGrid> grids = new ArrayList<>();
  /**
   * For {@link #alignColumns}: the controls of each pair but the last that sit in the pair's control cell, by row. A
   * control that spans the columns to its right is left out.
   */
  private final List<Map<Integer, List<Component>>> controlsByPair = new ArrayList<>();
  /** The gaps {@link #gapBefore} put before controls, as MigLayout gaps. */
  private final Map<Component, String> gapsBefore = new HashMap<>();
  /** The vertical rules {@link #ruleBefore} draws. */
  private final List<Rule> rules = new ArrayList<>();
  private int row = -1;
  private String pendingGap;
  /** Whether the rows take the compact gaps ({@link #compact}). */
  private boolean compact;
  private boolean sameLabelWidth;
  /** The proportions in which the pairs split the group's width ({@link #pairWidths}), or null for their own widths. */
  private int[] pairWeights;
  /**
   * The preferred width {@link #pairWidths} gives the control column of each pair but the last at the group's width as
   * it was last laid out, or null.
   */
  private int[] shareWidths;
  /** Whether {@link #spanToBottom} added the group's last row. */
  private boolean lastRowAdded;
  /** The groups whose label columns line up with this group's, this one among them, or null. */
  private List<FormGroup> aligned;
  /** Whether the control columns line up with the aligned groups' too ({@link #alignColumns}). */
  private boolean alignControls;
  /** The width of each label column, as the column constraints have it, or null for the labels' own width. */
  private int[] labelWidths;
  /**
   * The width of the control column of each pair but the last, as the column constraints have it, or null for the
   * controls' own width.
   */
  private int[] controlWidths;

  /** A group without a title row, with {@code pairs} label/control pairs to a row. */
  public FormGroup(int pairs) {
    this((JComponent) null, pairs);
  }

  /** A group titled {@code title}, with one label/control pair to a row. */
  public FormGroup(String title) {
    this(title, 1);
  }

  /** A group titled {@code title} (null for no title row), with {@code pairs} label/control pairs to a row. */
  public FormGroup(String title, int pairs) {
    this(title == null ? null : GroupHeader.titleLabel(title), pairs);
  }

  /**
   * A group whose title is {@code title}, a label or a check box or radio button that turns the group on (null for no
   * title row), with {@code pairs} label/control pairs to a row.
   */
  public FormGroup(JComponent title, int pairs) {
    this.pairs = Math.max(1, pairs);
    for (int i = 0; i < this.pairs; i++) {
      labelsByPair.add(new ArrayList<>());
      controlsByPair.add(new LinkedHashMap<>());
    }
    mig = new MigLayout(layoutConstraints(false));
    setLayout(mig);
    setOpaque(false);
    updateColumns();
    if (title != null) {
      header = new GroupHeader(title);
      nextRow();
      add(header, new CC().cell(0, row).spanX().growX());
    } else {
      header = null;
    }
  }

  /** The title row, or null for a group without one. */
  public GroupHeader header() {
    return header;
  }

  /** A component of the caller's in the label column of a {@link #row}, such as a check box or a label. */
  public static Object label(Component c) {
    return new LabelItem(c);
  }

  /**
   * A shortened label for {@code fe}'s component, for the label column of a {@link #row}: {@code text}, with the
   * full label and {@code fe}'s tooltip in its tooltip.
   */
  public static Object label(FormEntry fe, String text) {
    final JLabel l = new JLabel(text);
    l.setLabelFor(fe.comp);
    final String full = fe.labelText == null || FormEntry.LABEL_NOT_SHOWN.equals(fe.labelText) ? ""
        : withoutColon(fe.labelText);
    final String tip = fe.tooltip == null ? "" : fe.tooltip.replaceFirst("(?i)^<html>", "");
    final String body = full.isEmpty() ? tip : tip.isEmpty() ? full : full + "<br/>" + tip;
    if (!body.isEmpty()) { // an empty tooltip would still pop up, empty
      l.setToolTipText(SwingUtils.makeHtml(body));
    }
    return new LabelItem(l);
  }

  /**
   * Makes the group compact, for a card with many settings ({@link Card#compact}): its rows 4 px apart and the first 4
   * px under the title, and {@link #unrel} and {@link #para} 8 and 10 px above their rows, in place of 6, 12 and 16
   * ({@link Spacing#COMPACT_REL}). Only the gaps between rows change: the gaps across a row, from a label to its control
   * and between pairs, stay, and so does a gap given to a row ({@link #gap}). It comes before the rows are added.
   */
  public FormGroup compact() {
    if (row >= (header != null ? 1 : 0)) {
      throw new IllegalStateException("A group is made compact before its rows are added");
    }
    compact = true;
    return this;
  }

  /** The next row starts something new in the group: 12 px above it ({@code unrel}) instead of 6. */
  public FormGroup unrel() {
    pendingGap = "unrel";
    return this;
  }

  /** The next row starts a new section of the group: 16 px above it ({@code para}), as between groups. */
  public FormGroup para() {
    pendingGap = "para";
    return this;
  }

  /**
   * The next row has {@code gap} above it, a MigLayout gap such as {@code "24"} (logical pixels, scaled as the
   * components are), in place of the 6 px between rows: a section that stands further apart than {@link #para()}.
   */
  public FormGroup gap(String gap) {
    pendingGap = gap;
    return this;
  }

  /** Adds a row of label/control pairs: see the class comment for the items. */
  public FormGroup row(Object... items) {
    return addRow(false, items);
  }

  /**
   * Adds a row 21 px in ({@code ind}), in line with the text of the check box above it, on which it depends. The
   * first component moves in: the label, so the controls stay in line with the other rows', or the first control.
   */
  public FormGroup indent(Object... items) {
    return addRow(true, items);
  }

  /** Adds a row across all columns that fills the group's width: a note, a table, a grid. */
  public FormGroup span(Component c) {
    return span(c, true);
  }

  /** Adds a row across all columns, filling the group's width or at its own width. */
  public FormGroup span(Component c, boolean fill) {
    final String gap = nextRow();
    if (c instanceof HeaderGrid && !((HeaderGrid) c).rowLabels().isEmpty()) {
      grids.add((HeaderGrid) c); // its column of row labels takes the width of this group's labels
    }
    final CC cc = gapTop(new CC().cell(0, row).spanX(), gap);
    if (fill) {
      cc.growX();
    }
    add(c, cc);
    return this;
  }

  /**
   * Adds a row across all columns, the group's last, that fills the group's width and, when the group is stretched
   * taller than it asks to be, as beside a taller group ({@link FormLayouts#columns(Component, Component, boolean)}),
   * the height left under the rows above it: a table that ends level with its neighbor. No row can be added after it.
   */
  public FormGroup spanToBottom(Component c) {
    span(c, true);
    lastRowAdded = true;
    mig.setLayoutConstraints(layoutConstraints(true));
    final StringBuilder rows = new StringBuilder();
    for (int i = 0; i < row; i++) {
      rows.append("[]0");
    }
    mig.setRowConstraints(rows.append("[grow, fill]").toString());
    final CC cc = (CC) mig.getComponentConstraints(c);
    mig.setComponentConstraints(c, cc.growY());
    return this;
  }

  /**
   * Puts {@code gap} (a MigLayout gap, such as {@code "para"}) before {@code c}, a control of a row added already, in
   * place of the 6 px between the controls of a pair: a check box that is not about the field before it.
   */
  public FormGroup gapBefore(Component c, String gap) {
    final Object cc = c.getParent() == this ? mig.getComponentConstraints(c) : null;
    if (!(cc instanceof CC)) {
      throw new IllegalArgumentException("Not a control of this group: " + c);
    }
    mig.setComponentConstraints(c, ((CC) cc).gapLeft(gap));
    gapsBefore.put(c, gap);
    return this;
  }

  /**
   * Draws a 1 px vertical rule down the middle of the 16 px between pair {@code pair} and the pair before it, from the
   * top of the row of {@code first} to the bottom of the row of {@code last}, both components of rows added already: it
   * sets apart what the pairs at its two sides hold, as on Quant › DDA MS1, where it stands between LFQ and Labeling.
   * The rule is in the theme's line color, as a group title's rule is ({@link GroupHeader}), takes no room and changes
   * no gap. It finds the pair's left edge from the components of its first column in those rows, so one of them must
   * show for it to be drawn.
   */
  public FormGroup ruleBefore(int pair, Component first, Component last) {
    if (pair < 1 || pair >= pairs) {
      throw new IllegalArgumentException("No gap before pair " + pair + " in a group of " + pairs + " pairs");
    }
    final int from = rowOf(first);
    final int to = rowOf(last);
    rules.add(new Rule(pair, Math.min(from, to), Math.max(from, to)));
    repaint();
    return this;
  }

  /** The row of {@code c}, a component of this group. */
  private int rowOf(Component c) {
    final Object cc = c.getParent() == this ? mig.getComponentConstraints(c) : null;
    if (!(cc instanceof CC)) {
      throw new IllegalArgumentException("Not a component of this group: " + c);
    }
    return ((CC) cc).getCellY();
  }

  /**
   * Where the {@code i}th rule of {@link #ruleBefore} is drawn as the group is laid out, or null while nothing in the
   * first column of its pair shows in its rows.
   */
  Rectangle ruleBounds(int i) {
    final Rule r = rules.get(i);
    int left = Integer.MAX_VALUE;
    int top = Integer.MAX_VALUE;
    int bottom = Integer.MIN_VALUE;
    for (Component c : getComponents()) {
      final Object o = mig.getComponentConstraints(c);
      if (!c.isVisible() || !(o instanceof CC)) {
        continue;
      }
      final CC cc = (CC) o;
      if (cc.getCellY() < r.firstRow || cc.getCellY() > r.lastRow) {
        continue;
      }
      top = Math.min(top, c.getY());
      bottom = Math.max(bottom, c.getY() + c.getHeight());
      // the pair's left edge: what sits in its first column with no gap of its own before it
      if (cc.getCellX() == 2 * r.pair && cc.getHorizontal().getGapBefore() == null) {
        left = Math.min(left, c.getX());
      }
    }
    if (left == Integer.MAX_VALUE || top >= bottom) {
      return null;
    }
    final int line = Math.max(1, UIScale.scale(1));
    return new Rectangle(left - (gapPx("para") + line) / 2, top, line, bottom - top);
  }

  @Override
  protected void paintComponent(Graphics g) {
    super.paintComponent(g);
    if (rules.isEmpty()) {
      return;
    }
    g.setColor(FragPipeTheme.borderColor(Color.LIGHT_GRAY));
    for (int i = 0; i < rules.size(); i++) {
      final Rectangle b = ruleBounds(i);
      if (b != null) {
        g.fillRect(b.x, b.y, b.width, b.height);
      }
    }
  }

  /** Gives the label columns of all pairs of this group one width, so the controls of every pair line up. */
  public FormGroup sameLabelWidth() {
    sameLabelWidth = true;
    revalidate();
    return this;
  }

  /**
   * Splits the group's width among its pairs in the proportions {@code weights}, one for each pair, the 16 px between
   * pairs aside: {@code pairWidths(3, 7)} gives the first pair 30% of the width and the second 70%. A pair is its label
   * column and its control column; the control column of each pair but the last takes what its label leaves of the
   * pair's share, and the last pair the rest. A pair is never narrower than its controls need, a row of controls
   * without a label across its two columns among them, so where the group is too narrow for a pair's share the pair
   * keeps the width its controls need, and the group's minimum width is what its controls need at any width. The
   * shares follow the group's width each time it is laid out. Lined up with other groups ({@link #alignColumns}), the
   * group lines up its label columns only.
   */
  public FormGroup pairWidths(int... weights) {
    if (weights.length != pairs) {
      throw new IllegalArgumentException(weights.length + " weights for a group of " + pairs + " pairs");
    }
    for (int w : weights) {
      if (w <= 0) {
        throw new IllegalArgumentException("A pair's weight is positive: " + Arrays.toString(weights));
      }
    }
    pairWeights = weights.clone();
    revalidate();
    return this;
  }

  /**
   * The preferred width of the control column of each pair but the last that {@link #pairWidths} gives at the group's
   * width, with label columns {@code labels} wide, or null before the group has a width: the pair's share less its
   * label, or what its controls need if that is more.
   */
  private int[] shares(int[] labels) {
    final int width = getWidth();
    if (pairWeights == null || width <= 0) {
      return null;
    }
    final int sum = Arrays.stream(pairWeights).sum();
    final int room = width - (pairs - 1) * gapPx("para");
    final int rel = gapPx("rel");
    final int[] controls = naturalControlWidths();
    final int[] spanning = spanningWidths();
    final int[] s = new int[pairs - 1];
    for (int i = 0; i < pairs - 1; i++) {
      final int need = Math.max(controls[i], spanning[i] - labels[i] - rel);
      s[i] = Math.max(need, room * pairWeights[i] / sum - labels[i] - rel);
    }
    return s;
  }

  /**
   * The width of each pair's widest row of controls without a label, which span the pair's label and control columns,
   * for every pair but the last: the controls side by side, at the width each is laid out at, with the gaps between
   * them. A control that spans further, to the end of its row, widens none.
   */
  private int[] spanningWidths() {
    final int[] w = new int[pairs - 1];
    final Map<Integer, Integer> byCell = new HashMap<>();
    for (Component c : getComponents()) {
      final Object o = mig.getComponentConstraints(c);
      if (!c.isVisible() || !(o instanceof CC)) {
        continue;
      }
      final CC cc = (CC) o;
      final int pair = cc.getCellX() / 2;
      if (cc.getCellX() % 2 != 0 || pair >= pairs - 1 || cc.getSpanX() != 2) {
        continue;
      }
      final int gap = gapPx(gapsBefore.getOrDefault(c, "rel"));
      final int cell = cc.getCellY() * pairs + pair;
      final int width = byCell.merge(cell, controlWidth(c), (before, mine) -> before + gap + mine);
      w[pair] = Math.max(w[pair], width);
    }
    return w;
  }

  /**
   * Lines up the label columns of {@code groups}, as when they are stacked in one column: the first label column of
   * each is as wide as the widest of them, and so on for each pair. The widths follow labels added, hidden or shown
   * later; a hidden label counts for nothing.
   */
  public static void alignLabels(FormGroup... groups) {
    align(false, groups);
  }

  /**
   * Lines up all columns but the last of {@code groups}, as when they are stacked in one column and a control of a
   * later pair is to sit in line with the one of another group: the label columns as {@link #alignLabels} does, and
   * the control column of each pair but the last as wide as the widest of its cells in any of the groups. A cell is as
   * wide as its controls laid out side by side, at the width each is laid out at ({@link FieldWidth#apply}), 6 px
   * apart or as {@link #gapBefore} says; a hidden control counts for nothing, and a control that spans the columns to
   * its right, as the last pair of a row with fewer pairs than the group, widens none.
   */
  public static void alignColumns(FormGroup... groups) {
    align(true, groups);
  }

  private static void align(boolean controls, FormGroup... groups) {
    final List<FormGroup> all = List.of(groups);
    for (FormGroup g : groups) {
      g.aligned = all;
      g.alignControls = controls;
      g.revalidate();
    }
  }

  private FormGroup addRow(boolean indent, Object... items) {
    final String gap = nextRow();
    // the items as label and control tokens, a FormEntry giving its label and its component
    final List<Object> tokens = new ArrayList<>();
    for (Object it : items) {
      if (it instanceof FormEntry) {
        final FormEntry fe = (FormEntry) it;
        if (!FormEntry.LABEL_NOT_SHOWN.equals(fe.labelText) && fe.labelText != null) {
          final JLabel l = fe.label();
          l.setText(withoutColon(l.getText()));
          tokens.add(new LabelItem(l));
        }
        tokens.add(fe.comp);
      } else if (it instanceof String) {
        tokens.add(new LabelItem(new JLabel((String) it)));
      } else if (it instanceof LabelItem || it == NEXT || it instanceof Component) {
        tokens.add(it);
      } else {
        throw new IllegalArgumentException("Not a row item: " + it);
      }
    }
    // which pair each token goes to, and whether that pair has a label
    final int[] pairOf = new int[tokens.size()];
    final List<Boolean> labelled = new ArrayList<>();
    int pair = 0;
    boolean opened = false;
    for (int i = 0; i < tokens.size(); i++) {
      final Object t = tokens.get(i);
      if (t instanceof LabelItem || t == NEXT) {
        if (opened || t == NEXT) {
          pair++;
        }
        if (pair >= pairs) {
          throw new IllegalArgumentException("The row has more pairs than the group's " + pairs + ": "
              + Arrays.toString(items));
        }
      }
      while (labelled.size() <= pair) {
        labelled.add(false);
      }
      if (t instanceof LabelItem) {
        labelled.set(pair, true);
      }
      opened = true;
      pairOf[i] = pair;
    }
    // a row of controls without a label in one pair spans the row, so it does not widen the first pair; and the
    // controls of a row's last pair span what is left of the row, so a field there fills the row or keeps its width
    // without widening the columns to its right
    final boolean wholeRow = labelled.size() == 1 && !labelled.get(0);
    final int lastPair = labelled.size() - 1;
    boolean first = true;
    for (int i = 0; i < tokens.size(); i++) {
      final Object t = tokens.get(i);
      final int p = pairOf[i];
      if (t == NEXT) {
        continue;
      }
      final boolean moveIn = indent && first && p == 0;
      first = false;
      if (t instanceof LabelItem) {
        final Component label = ((LabelItem) t).c;
        final CC cc = gapTop(new CC().cell(2 * p, row), gap);
        if (moveIn) {
          cc.gapLeft("ind");
          indentedLabels.add(label);
        }
        add(label, cc);
        labelsByPair.get(p).add(label);
        continue;
      }
      final Component c = (Component) t;
      final CC cc = labelled.get(p) ? new CC().cell(2 * p + 1, row)
          : wholeRow ? new CC().cell(0, row).spanX() : new CC().cell(2 * p, row).spanX(2);
      if (p == lastPair && p < pairs - 1) {
        cc.spanX();
      } else if (labelled.get(p) && p < pairs - 1) {
        controlsByPair.get(p).computeIfAbsent(row, r -> new ArrayList<>()).add(c);
      }
      FieldWidth.apply(gapTop(cc, gap), c);
      if (moveIn) {
        cc.gapLeft("ind");
      }
      add(c, cc);
    }
    return this;
  }

  /**
   * The group's layout constraints: no insets, and no gap between rows in the grid, as each component carries the gap
   * above its row, which goes with it when hidden. The group fills the width it is given, and with {@code fillY}
   * ({@link #spanToBottom}) the height too.
   */
  private static LC layoutConstraints(boolean fillY) {
    final LC lc = new LC().insets("0").hideMode(3).gridGapY("0");
    return fillY ? lc.fill() : lc.fillX();
  }

  /** Starts the next row: the gap above it, or null for the first row. */
  private String nextRow() {
    if (lastRowAdded) {
      throw new IllegalStateException("No row can follow the one spanToBottom added, which ends the group");
    }
    row++;
    final String gap = row == 0 ? null : pendingGap != null ? pendingGap : "rel";
    pendingGap = null;
    return compact ? compactGap(gap) : gap;
  }

  /** {@code gap}, the gap above a row, in a {@link #compact} group: the scale's keywords smaller, others as given. */
  private static String compactGap(String gap) {
    if ("rel".equals(gap)) {
      return String.valueOf(Spacing.COMPACT_REL);
    } else if ("unrel".equals(gap)) {
      return String.valueOf(Spacing.COMPACT_UNREL);
    } else if ("para".equals(gap)) {
      return String.valueOf(Spacing.COMPACT_PARA);
    }
    return gap;
  }

  private static CC gapTop(CC cc, String gap) {
    return gap == null ? cc : cc.gapTop(gap);
  }

  private void updateColumns() {
    final StringBuilder sb = new StringBuilder();
    for (int i = 0; i < pairs; i++) {
      if (i > 0) {
        sb.append("para");
      }
      sb.append("[left");
      if (labelWidths != null) {
        sb.append(", ").append(labelWidths[i]).append("px!");
      }
      sb.append("]rel[left");
      if (i == pairs - 1) {
        sb.append(", grow");
      } else if (pairWeights != null) {
        if (shareWidths != null) {
          // the share as the preferred width only: the minimum stays the controls', so the group can still narrow
          sb.append(", :").append(shareWidths[i]).append("px");
        }
      } else if (controlWidths != null) {
        sb.append(", ").append(controlWidths[i]).append("px!");
      }
      sb.append(']');
    }
    mig.setColumnConstraints(sb.toString());
  }

  /**
   * The preferred width of each label column's widest label: an indented label with its indent. A hidden label, or
   * a hidden grid's row labels, count for nothing, as MigLayout leaves hidden components out of a group's own columns.
   */
  private int[] naturalLabelWidths() {
    final int[] w = new int[pairs];
    final int indent = UIScale.scale(Spacing.INDENT);
    for (int i = 0; i < pairs; i++) {
      for (Component l : labelsByPair.get(i)) {
        if (l.isVisible()) {
          w[i] = Math.max(w[i], l.getPreferredSize().width + (indentedLabels.contains(l) ? indent : 0));
        }
      }
    }
    for (HeaderGrid g : grids) {
      if (g.isVisible()) {
        w[0] = Math.max(w[0], g.widestRowLabel());
      }
    }
    return w;
  }

  /**
   * The width of each pair's control column but the last's, for {@link #alignColumns}: the widest of its cells, each
   * as wide as its visible controls side by side with the gaps between them.
   */
  private int[] naturalControlWidths() {
    final int[] w = new int[pairs - 1];
    for (int i = 0; i < pairs - 1; i++) {
      for (List<Component> cell : controlsByPair.get(i).values()) {
        int width = 0;
        boolean first = true;
        for (Component c : cell) {
          if (!c.isVisible()) {
            continue;
          }
          if (!first) {
            width += gapPx(gapsBefore.getOrDefault(c, "rel"));
          }
          width += controlWidth(c);
          first = false;
        }
        w[i] = Math.max(w[i], width);
      }
    }
    return w;
  }

  /**
   * The width {@code c}, a control of this group, is laid out at: the width its constraint fixes, the least for a field
   * that fills its cell ({@link FieldWidth#apply}), else its preferred width. Read from the constraint rather than
   * measured again, as measuring a field sets its columns for a moment, which invalidates it and every container around
   * it: in a layout, that would leave them invalid with nothing to lay them out again.
   */
  private int controlWidth(Component c) {
    final Object cc = mig.getComponentConstraints(c);
    final BoundSize size = cc instanceof CC ? ((CC) cc).getHorizontal().getSize() : null;
    final UnitValue px = size == null ? null : size.getPreferred() != null ? size.getPreferred() : size.getMin();
    return px != null ? px.getPixels(0, new SwingContainerWrapper(this), null) : c.getPreferredSize().width;
  }

  /** {@code gap}, a horizontal MigLayout gap such as {@code "rel"} or {@code "16px"}, in pixels in this group. */
  private int gapPx(String gap) {
    final UnitValue uv = ConstraintParser.parseUnitValue(gap, true);
    return uv == null ? 0 : uv.getPixels(0, new SwingContainerWrapper(this), null);
  }

  /**
   * Sets the label columns' widths for {@link #alignLabels}, {@link #sameLabelWidth} and the grids' row labels, the
   * control columns' for {@link #alignColumns}, and their shares of the group's width for {@link #pairWidths}. A
   * hidden group lines up with the others but widens none of their columns. When the widths change, as when a label is
   * hidden or shown, the aligned groups are laid out again for them.
   */
  private void syncLabelWidths() {
    if (aligned == null && !sameLabelWidth && grids.isEmpty() && pairWeights == null) {
      return;
    }
    final int[] w = naturalLabelWidths();
    final int[] cw = alignControls ? naturalControlWidths() : null;
    if (aligned != null) {
      for (FormGroup g : aligned) {
        if (g != this && g.isVisible()) {
          final int[] other = g.naturalLabelWidths();
          for (int i = 0; i < Math.min(w.length, other.length); i++) {
            w[i] = Math.max(w[i], other[i]);
          }
          if (cw != null && g.alignControls) {
            final int[] otherControls = g.naturalControlWidths();
            for (int i = 0; i < Math.min(cw.length, otherControls.length); i++) {
              cw[i] = Math.max(cw[i], otherControls[i]);
            }
          }
        }
      }
    }
    if (sameLabelWidth) {
      Arrays.fill(w, Arrays.stream(w).max().orElse(0));
    }
    final int[] sw = shares(w);
    if (!Arrays.equals(sw, shareWidths)) {
      // a new width: only this group's columns change
      shareWidths = sw;
      if (Arrays.equals(w, labelWidths) && Arrays.equals(cw, controlWidths)) {
        updateColumns();
        revalidate();
      }
    }
    if (!Arrays.equals(w, labelWidths) || !Arrays.equals(cw, controlWidths)) {
      labelWidths = w;
      controlWidths = cw;
      updateColumns();
      // new columns at the same size: this group is laid out again all the same, and so are the groups aligned with
      // it, as a label of this group hidden, shown or changed invalidates only this one; they stop there, as they
      // then find the widths they have
      revalidate();
      if (aligned != null) {
        for (FormGroup g : aligned) {
          if (g != this) {
            g.revalidate();
          }
        }
      }
    }
    for (HeaderGrid g : grids) {
      g.setRowLabelWidth(w[0]);
    }
  }

  /** A group hidden or shown widens the aligned groups' label columns no more, or again: they are laid out again. */
  @Override
  public void setVisible(boolean visible) {
    final boolean changed = visible != isVisible();
    super.setVisible(visible);
    if (changed && aligned != null) {
      for (FormGroup g : aligned) {
        if (g != this) {
          g.revalidate();
        }
      }
    }
  }

  @Override
  public Dimension getPreferredSize() {
    syncLabelWidths();
    return super.getPreferredSize();
  }

  @Override
  public Dimension getMinimumSize() {
    syncLabelWidths();
    return super.getMinimumSize();
  }

  @Override
  public void doLayout() {
    syncLabelWidths();
    super.doLayout();
  }

  private static String withoutColon(String text) {
    if (text == null) {
      return null;
    }
    final String t = text.strip();
    return t.endsWith(":") ? t.substring(0, t.length() - 1).strip() : text;
  }

  /** A rule of {@link #ruleBefore}: the pair it stands before, and the rows it runs down. */
  private static final class Rule {

    final int pair;
    final int firstRow;
    final int lastRow;

    Rule(int pair, int firstRow, int lastRow) {
      this.pair = pair;
      this.firstRow = firstRow;
      this.lastRow = lastRow;
    }
  }

  /** A component for the label column: see {@link #label(Component)}. */
  private static final class LabelItem {

    final Component c;

    LabelItem(Component c) {
      this.c = c;
    }
  }
}
