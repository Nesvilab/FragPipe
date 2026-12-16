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

package org.nesvilab.fragpipe.tools.tmtintegrator;

import java.awt.Component;
import java.awt.FontMetrics;
import java.awt.Insets;
import java.awt.event.MouseEvent;
import java.util.ArrayList;
import java.util.Collection;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import javax.swing.JButton;
import javax.swing.JTable;
import javax.swing.table.DefaultTableCellRenderer;
import javax.swing.table.JTableHeader;
import javax.swing.table.TableCellRenderer;
import javax.swing.table.TableColumn;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.SimpleETable;
import org.nesvilab.fragpipe.api.SimpleUniqueTableModel;
import org.nesvilab.fragpipe.api.TableModelColumn;
import org.nesvilab.utils.swing.Dialogs;

/**
 * The sample/channel annotation table: Experiment, Annotation file path, and the Browse and Edit/Create buttons of
 * each row. Its columns share whatever width it is given ({@link #fitColumns}), and the panel asks for no more width
 * for it than {@link #narrowestWidth}, so that long paths never widen the window: a path too long for its cell is cut
 * at its start, and its full text is the cell's tooltip ({@link ShortenedText}).
 */
public class TmtAnnotationTable extends SimpleETable {
  private static final Logger log = LoggerFactory.getLogger(TmtAnnotationTable.class);
  /** The model columns. */
  static final int COL_EXPERIMENT = 0;
  static final int COL_PATH = 1;
  static final int COL_BROWSE = 2;
  static final int COL_CREATE = 3;
  static final String BROWSE = "Browse";
  static final String CREATE = "Edit/Create";
  /**
   * The widest the Experiment column gets, in characters ({@link Dialogs#width}, which counts digits): room for about
   * 30 characters of a name in capitals, wider than digits, such as 19CPTAC_CCRCC_P_JHU_20180529. A longer name is cut
   * at its end.
   */
  static final int EXPERIMENT_MAX_CHARS = 40;
  /** The narrowest the Experiment and Annotation file path columns get, in characters ({@link Dialogs#width}). */
  static final int TEXT_MIN_CHARS = 10;
  /** The ellipsis, U+2026, in place of the part of a text that is cut. */
  static final String ELLIPSIS = String.valueOf((char) 0x2026);
  /** The width of the Browse and Edit/Create columns, measured once ({@link #fitColumns}); 0 until then. */
  private int buttonWidth;
  /** The narrowest width of the Annotation file path column ({@link #fitColumns}); 0 until it is known. */
  private int pathMinWidth;
  protected final String[] columnToolTips = {
      "<html>Experiment.<br/>"
          + "Name of the experiment in LCMS files selection tab.", // "Path" assumed obvious
      "<html>Annotation.<br/>\n"
          + "A mapping from label type to sample name. Sample name can "
          + "be any string of your choosing.",
      "Browse filesystem for an existing file."
  };

  public TmtAnnotationTable() {
    super(createTableModel());
    setFullyEditable(false);
    column(COL_EXPERIMENT).setCellRenderer(new ShortenedText(false));
    column(COL_PATH).setCellRenderer(new ShortenedText(true));
    // the Experiment column follows the names, which change as LC-MS files are assigned to experiments
    getModel().addTableModelListener(e -> fitColumns());
    fitColumns();
  }

  /**
   * Sizes the columns, so that the table fills whatever width it is given: Browse and Edit/Create as wide as the wider
   * button; Experiment as wide as its longest name or its header, up to {@link #EXPERIMENT_MAX_CHARS} characters; the
   * annotation file path the rest. In a narrower table the path gives way first, then the experiment, each down to
   * {@link #TEXT_MIN_CHARS} characters; the buttons never do.
   */
  private void fitColumns() {
    if (buttonWidth == 0) {
      // the button, and the space between cells, which a cell does not get of its column's width
      buttonWidth = Math.max(new JButton(BROWSE).getPreferredSize().width,
          new JButton(CREATE).getPreferredSize().width) + getIntercellSpacing().width;
    }
    for (int col : new int[] {COL_BROWSE, COL_CREATE}) {
      final TableColumn c = column(col);
      if (c != null) {
        setWidths(c, buttonWidth, buttonWidth, buttonWidth);
      }
    }

    final TableColumn experiment = column(COL_EXPERIMENT);
    if (experiment != null && experiment.getCellRenderer() instanceof ShortenedText) {
      final ShortenedText r = (ShortenedText) experiment.getCellRenderer();
      int names = headerWidth(experiment);
      for (int row = 0; row < getModel().getRowCount(); row++) {
        final Object name = getModel().getValueAt(row, COL_EXPERIMENT);
        names = Math.max(names, r.widthOf(this, name == null ? "" : name.toString()));
      }
      final int max = Math.min(names, r.widthOfChars(this, EXPERIMENT_MAX_CHARS));
      setWidths(experiment, Math.min(max, r.widthOfChars(this, TEXT_MIN_CHARS)), max, max);
    }

    final TableColumn path = column(COL_PATH);
    if (path != null && path.getCellRenderer() instanceof ShortenedText) {
      pathMinWidth = ((ShortenedText) path.getCellRenderer()).widthOfChars(this, TEXT_MIN_CHARS);
      // preferred at its minimum, so that the table gives the path all the width it gains, and takes from it first
      setWidths(path, pathMinWidth, pathMinWidth, Integer.MAX_VALUE);
    }
  }

  /**
   * Puts the path column back to its narrowest preferred width before each layout, except while the user drags a
   * column border. ETable fits a column to its cells on a double-click on a header border, or on Ctrl+'+', and holds
   * it at that width for one layout: without this, the path column would stay narrower than the room left for it, with
   * a blank strip beside the table, and the experiment would give way before the path in a narrower table.
   */
  @Override
  public void doLayout() {
    final JTableHeader header = getTableHeader();
    if (pathMinWidth > 0 && (header == null || header.getResizingColumn() == null)) {
      final TableColumn path = column(COL_PATH);
      if (path != null && (path.getMinWidth() != pathMinWidth || path.getPreferredWidth() != pathMinWidth
          || path.getMaxWidth() != Integer.MAX_VALUE)) {
        setWidths(path, pathMinWidth, pathMinWidth, Integer.MAX_VALUE);
      }
    }
    super.doLayout();
  }

  /** The width of the columns together at their narrowest ({@link #fitColumns}). */
  public int narrowestWidth() {
    int width = 0;
    for (int i = 0; i < getColumnModel().getColumnCount(); i++) {
      width += getColumnModel().getColumn(i).getMinWidth();
    }
    return width;
  }

  /** The column of model column {@code modelIndex}, wherever it was moved to, or null if it is hidden. */
  private TableColumn column(int modelIndex) {
    for (int i = 0; i < getColumnModel().getColumnCount(); i++) {
      final TableColumn c = getColumnModel().getColumn(i);
      if (c.getModelIndex() == modelIndex) {
        return c;
      }
    }
    return null;
  }

  /** The width {@code column}'s header needs to show its title whole. */
  private int headerWidth(TableColumn column) {
    final JTableHeader header = getTableHeader();
    TableCellRenderer r = column.getHeaderRenderer();
    if (r == null && header != null) {
      r = header.getDefaultRenderer();
    }
    if (r == null) {
      return 0;
    }
    final int view = convertColumnIndexToView(column.getModelIndex());
    return r.getTableCellRendererComponent(this, column.getHeaderValue(), false, false, -1, view)
        .getPreferredSize().width;
  }

  private static void setWidths(TableColumn c, int min, int preferred, int max) {
    c.setMinWidth(0); // so that the maximum is not held up by the old minimum
    c.setMaxWidth(max);
    c.setMinWidth(min);
    c.setPreferredWidth(preferred);
  }

  /**
   * {@code text} as it fits in {@code room} pixels in {@code fm}'s font: whole if it fits; otherwise an
   * {@link #ELLIPSIS} and as much of its end as fits ({@code cutStart}), or as much of its start as fits and an
   * ellipsis.
   */
  static String fit(String text, FontMetrics fm, int room, boolean cutStart) {
    if (fm.stringWidth(text) <= room) {
      return text;
    }
    // the most characters kept with which the cut text fits
    int lo = 0;
    int hi = text.length() - 1;
    while (lo < hi) {
      final int mid = (lo + hi + 1) >>> 1;
      if (fm.stringWidth(cut(text, mid, cutStart)) <= room) {
        lo = mid;
      } else {
        hi = mid - 1;
      }
    }
    return cut(text, lo, cutStart);
  }

  /** {@code text} cut to its last ({@code cutStart}) or first {@code kept} characters, with an ellipsis for the rest. */
  private static String cut(String text, int kept, boolean cutStart) {
    if (cutStart) {
      int start = text.length() - kept;
      if (start > 0 && start < text.length() && Character.isLowSurrogate(text.charAt(start))) {
        start++; // not half a character
      }
      return ELLIPSIS + text.substring(start);
    }
    int end = kept;
    if (end > 0 && Character.isHighSurrogate(text.charAt(end - 1))) {
      end--;
    }
    return text.substring(0, end) + ELLIPSIS;
  }

  /**
   * A cell's text, cut where it is wider than its cell ({@link #fit}): a path at its start, so that its file name and
   * the folders nearest it show; other text at its end. A cut text's full text is its tooltip; a text shown whole has
   * none.
   */
  static final class ShortenedText extends DefaultTableCellRenderer {
    private static final long serialVersionUID = 1L;
    private final boolean cutStart;

    ShortenedText(boolean cutStart) {
      this.cutStart = cutStart;
    }

    @Override
    public Component getTableCellRendererComponent(JTable table, Object value, boolean isSelected, boolean hasFocus,
        int row, int column) {
      super.getTableCellRendererComponent(table, value, isSelected, hasFocus, row, column);
      final String text = getText();
      final Insets in = getInsets();
      final int room = table.getColumnModel().getColumn(column).getWidth() - table.getIntercellSpacing().width
          - in.left - in.right;
      final String shown = fit(text, getFontMetrics(getFont()), room, cutStart);
      setText(shown);
      setToolTipText(shown.equals(text) ? null : text);
      return this;
    }

    /** The width of a column that shows {@code text} whole in {@code table}. */
    int widthOf(JTable table, String text) {
      final int padding = padding(table);
      return getFontMetrics(getFont()).stringWidth(text) + padding;
    }

    /** The width of a column that shows {@code chars} characters ({@link Dialogs#width}) in {@code table}. */
    int widthOfChars(JTable table, int chars) {
      final int padding = padding(table);
      return Dialogs.width(this, chars) + padding;
    }

    /** The insets of a cell and the space between cells, with this renderer set to {@code table}'s font. */
    private int padding(JTable table) {
      super.getTableCellRendererComponent(table, "", false, false, 0, 0);
      final Insets in = getInsets();
      return in.left + in.right + table.getIntercellSpacing().width;
    }
  }

//  @Override
//  public boolean isCellEditable(int row, int column) {
//    int modelIndex = convertColumnIndexToModel(column);
//    return modelIndex == 1;
//  }

  @Override
  protected JTableHeader createDefaultTableHeader() {
    return new JTableHeader(columnModel) {
      public String getToolTipText(MouseEvent e) {
        try {
          java.awt.Point p = e.getPoint();
          int index = columnModel.getColumnIndexAtX(p.x);
          int realIndex = columnModel.getColumn(index).getModelIndex();
          if (columnToolTips != null && realIndex >= 0 && realIndex < columnToolTips.length)
            return columnToolTips[realIndex];
        } catch (Exception ex) {
          log.error("Error getting tooltip", ex);
        }
        return null;
      }
    };
  }

  @SuppressWarnings("unchecked")
  public SimpleUniqueTableModel<ExpNameToAnnotationFile> fetchModel() {
    return (SimpleUniqueTableModel<ExpNameToAnnotationFile>) getModel();
  }

  private static SimpleUniqueTableModel<ExpNameToAnnotationFile> createTableModel() {
    List<TableModelColumn<ExpNameToAnnotationFile, ?>> cols = new ArrayList<>();

    TableModelColumn<ExpNameToAnnotationFile, String> colExp = new TableModelColumn<>(
        "Experiment",
        String.class, false, row -> row.expName);
    TableModelColumn<ExpNameToAnnotationFile, String> colPath = new TableModelColumn<>(
        "Annotation file path", String.class, true, row -> row.path);
    TableModelColumn<ExpNameToAnnotationFile, String> colBrowse = new TableModelColumn<>(
        "", String.class, true, row -> BROWSE);
    TableModelColumn<ExpNameToAnnotationFile, String> colCreate = new TableModelColumn<>(
        "", String.class, true, row -> CREATE);
    cols.add(colExp);
    cols.add(colPath);
    cols.add(colBrowse);
    cols.add(colCreate);

    SimpleUniqueTableModel<ExpNameToAnnotationFile> model = new SimpleUniqueTableModel<>(
        cols, 0);

    return model;
  }

  public static class ExpNameToAnnotationFile {
    public String expName;
    public Set<InputLcmsFile> lcmsFiles = new HashSet<>();
    public String path;

    public ExpNameToAnnotationFile() {
    }

    public ExpNameToAnnotationFile(String expName, Collection<? extends InputLcmsFile> lcmsFiles, String path) {
      this.expName = expName;
      if (lcmsFiles != null)
        this.lcmsFiles.addAll(lcmsFiles);
      this.path = path;
    }

    public String getExpName() {
      return expName;
    }

    public void setExpName(String expName) {
      this.expName = expName;
    }

    public String getPath() {
      return path;
    }

    public void setPath(String path) {
      this.path = path;
    }
  }
}
