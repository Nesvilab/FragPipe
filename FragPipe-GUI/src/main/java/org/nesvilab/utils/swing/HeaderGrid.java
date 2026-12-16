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
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.JPanel;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.theme.FragPipeTheme;

/**
 * Rows that share one set of labels, as a grid with one header row: the headers in the secondary text color over
 * their columns, then a row of components for each item, such as the two enzymes of a search. A header of "" or null
 * over the first column makes it a column of row labels, and so does a header over a first column that holds labels
 * only, {@code String}s and {@code JLabel}s, which then names the rows' labels as a whole, such as "Q-value thresholds"
 * over "Run-specific" and "Global". In a {@link FormGroup} that column is as wide as the group's labels, or as its
 * header if that is wider, so the grid's columns start where the group's controls do. A cell holds a component, a
 * {@code String} (a label) or null (nothing). Fields take their width by kind ({@link FieldWidth}), and the combo boxes
 * of a column are as wide as the column. Cells are 6 px apart ({@code rel}). A hidden component takes no room.
 *
 * <pre>
 *   new HeaderGrid(new String[] {"", "Name", "Cuts", "Missed cleavages"},
 *       new Object[] {"Enzyme 1", uiTextEnzyme1, uiTextCuts1, uiSpinnerMissed1},
 *       new Object[] {"Enzyme 2", uiTextEnzyme2, uiTextCuts2, uiSpinnerMissed2});
 * </pre>
 */
public class HeaderGrid extends JPanel {

  private final MigLayout mig;
  private final JLabel[] headers;
  private final List<Component> rowLabels = new ArrayList<>();
  private int rowLabelWidth = -1;

  /** A grid with {@code headers} over its columns and {@code rows} under them: see the class comment. */
  public HeaderGrid(String[] headers, Object[]... rows) {
    mig = new MigLayout(new LC().insets("0").hideMode(3).gridGap("rel", "rel"));
    setLayout(mig);
    setOpaque(false);
    final boolean labelled = headers.length > 0
        && (headers[0] == null || headers[0].isEmpty() || labelsOnly(rows));
    this.headers = new JLabel[headers.length];
    for (int i = 0; i < headers.length; i++) {
      if (headers[i] != null && !headers[i].isEmpty()) {
        this.headers[i] = secondary(headers[i]);
        add(this.headers[i], new CC().cell(i, 0).alignX("left"));
      }
    }
    for (int r = 0; r < rows.length; r++) {
      for (int i = 0; i < rows[r].length; i++) {
        final Object o = rows[r][i];
        if (o == null) {
          continue;
        }
        final Component c = o instanceof String ? new JLabel((String) o) : (Component) o;
        if (i == 0 && labelled) {
          rowLabels.add(c);
        }
        final CC cc = FieldWidth.apply(new CC().cell(i, r + 1), c);
        if (c instanceof JComboBox) {
          cc.growX();
        }
        add(c, cc);
      }
    }
  }

  /** Whether there are rows and the first cell of each is a label, a {@code String} or a {@code JLabel}, or nothing. */
  private static boolean labelsOnly(Object[][] rows) {
    if (rows.length == 0) {
      return false;
    }
    for (Object[] row : rows) {
      if (row.length > 0 && row[0] != null && !(row[0] instanceof String) && !(row[0] instanceof JLabel)) {
        return false;
      }
    }
    return true;
  }

  /** A label in the secondary text color, as the headers are. */
  public static JLabel secondary(String text) {
    final JLabel l = new JLabel(text);
    l.setForeground(FragPipeTheme.secondaryForeground(l.getForeground()));
    return l;
  }

  /**
   * The header over column {@code column}, or null for a column without one: to give a shortened header the full
   * wording in its tooltip.
   */
  public JLabel header(int column) {
    return column >= 0 && column < headers.length ? headers[column] : null;
  }

  /** The components in the column of row labels, or none if the grid has no such column. */
  public List<Component> rowLabels() {
    return Collections.unmodifiableList(rowLabels);
  }

  /**
   * The widest visible row label's preferred width, or the header over them if that is wider, 0 if there are none: a
   * hidden row takes no room.
   */
  int widestRowLabel() {
    int w = 0;
    if (!rowLabels.isEmpty() && headers.length > 0 && headers[0] != null && headers[0].isVisible()) {
      w = headers[0].getPreferredSize().width;
    }
    for (Component c : rowLabels) {
      if (c.isVisible()) {
        w = Math.max(w, c.getPreferredSize().width);
      }
    }
    return w;
  }

  /** Makes the column of row labels {@code px} wide (a {@link FormGroup}'s label column), or its own width if < 0. */
  void setRowLabelWidth(int px) {
    if (px != rowLabelWidth && !rowLabels.isEmpty()) {
      rowLabelWidth = px;
      mig.setColumnConstraints(px >= 0 ? "[left, " + px + "px!][]" : ""); // the last column's spec repeats
      revalidate(); // new columns at the same size: laid out again all the same
    }
  }
}
