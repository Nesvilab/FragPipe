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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;
import static org.nesvilab.fragpipe.tools.tmtintegrator.TmtAnnotationTable.COL_BROWSE;
import static org.nesvilab.fragpipe.tools.tmtintegrator.TmtAnnotationTable.COL_CREATE;
import static org.nesvilab.fragpipe.tools.tmtintegrator.TmtAnnotationTable.COL_EXPERIMENT;
import static org.nesvilab.fragpipe.tools.tmtintegrator.TmtAnnotationTable.COL_PATH;
import static org.nesvilab.fragpipe.tools.tmtintegrator.TmtAnnotationTable.ELLIPSIS;

import java.awt.Component;
import java.awt.Font;
import java.awt.FontMetrics;
import java.awt.GraphicsEnvironment;
import java.io.File;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.Callable;
import java.util.concurrent.atomic.AtomicReference;
import javax.swing.JButton;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JScrollPane;
import javax.swing.JTable;
import javax.swing.LookAndFeel;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import javax.swing.table.TableColumn;
import org.junit.After;
import org.junit.Assume;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtAnnotationTable.ExpNameToAnnotationFile;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtiPanel.TmtAnnotationValidationException;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.netbeans.swing.etable.ETableColumn;

public class TmtiPanelTest {

  /** The experiments of the report that the annotation table made the window wide, each with its annotation file. */
  private static final String[] EXPERIMENTS = {"19CPTAC_CCRCC_P_JHU_20180529", "16CPTAC_CCRCC_P_JHU_20180326",
      "17CPTAC_CCRCC_P_JHU_20180411", "18CPTAC_CCRCC_P_JHU_20180524"};
  private static final String FOLDER = "G:\\FragPipe_Tutorials\\Bioinfo551\\HW4\\ccRCC_TMT_phosphpo_4plex_1_fraction\\";

  @Rule
  public TemporaryFolder tempFolder = new TemporaryFolder();

  /** The look and feel before a Swing test set FragPipe's, or null if none ran. */
  private LookAndFeel previousLaf;
  private TmtiPanel panel;
  private JFrame frame;

  @After
  public void cleanUpSwing() throws Exception {
    if (previousLaf == null) {
      return;
    }
    PanelTestSupport.settle(() -> {
      if (panel != null) {
        if (Bus.isRegistered(panel)) {
          Bus.unregister(panel);
        }
        Bus.removeStickyEvent((Object) panel);
      }
      if (frame != null) {
        frame.dispose();
      }
      try {
        UIManager.setLookAndFeel(previousLaf);
      } catch (Exception e) {
        throw new IllegalStateException(e);
      }
    });
  }

  /**
   * Long annotation file paths widen nothing: the panel's minimum and preferred widths are those of the empty table,
   * and the table's viewport asks for no more than the table's columns at their narrowest, so that the table only
   * fills the width the card has. The vertical scroll bar, which the four rows here bring as three are in view, is
   * the scroll pane's, outside the viewport.
   */
  @Test
  public void longPathsDoNotWidenThePanel() throws Exception {
    buildPanel();
    final int[] empty = onEdt(() -> new int[] {panel.getMinimumSize().width, panel.getPreferredSize().width});
    PanelTestSupport.settle(this::fillRows);
    final int[] filled = onEdt(() -> {
      final JScrollPane scroll = (JScrollPane) SwingUtilities.getAncestorOfClass(JScrollPane.class, table());
      return new int[] {panel.getMinimumSize().width, panel.getPreferredSize().width,
          scroll.getViewport().getPreferredSize().width, table().narrowestWidth()};
    });
    assertEquals("minimum width", empty[0], filled[0]);
    assertEquals("preferred width", empty[1], filled[1]);
    assertTrue("the table's viewport asks for " + filled[2] + " px, its columns at their narrowest are "
        + filled[3] + " px", filled[2] <= filled[3]);
  }

  /**
   * At the panel's minimum width, Browse and Edit/Create keep the width of their button and the experiment names show
   * whole. A path too long for its cell is cut at its start, so that its experiment folder and file name show, and the
   * full path is its tooltip. In a wider panel the path column takes all the width the panel gains, the Experiment
   * column none, and the paths show whole, with no tooltip.
   */
  @Test
  public void pathsAreCutAtTheirStartAndTheButtonsStayWhole() throws Exception {
    buildPanel();
    PanelTestSupport.settle(this::fillRows);
    final int minimum = onEdt(() -> panel.getMinimumSize().width);
    PanelTestSupport.settle(() -> layOut(minimum));
    final int button = onEdt(() -> Math.max(new JButton("Browse").getPreferredSize().width,
        new JButton("Edit/Create").getPreferredSize().width) + table().getIntercellSpacing().width);
    for (int col : new int[] {COL_BROWSE, COL_CREATE}) {
      assertEquals("button column " + col, button, (int) onEdt(() -> column(col).getWidth()));
    }
    for (int row = 0; row < EXPERIMENTS.length; row++) {
      final String experiment = experimentAt(row);
      final JLabel name = cell(row, COL_EXPERIMENT);
      assertEquals(experiment, name.getText());
      assertNull(name.getToolTipText());
      final JLabel path = cell(row, COL_PATH);
      assertTrue(path.getText(), path.getText().startsWith(ELLIPSIS));
      assertTrue(path.getText(), path.getText().endsWith("\\" + experiment + "\\annotation.txt"));
      assertEquals(annotationPath(experiment), path.getToolTipText());
    }

    // From the panel's preferred width, where every setting has the width it asks for, to one wide enough for the
    // longest path, and some.
    final int base = onEdt(() -> panel.getPreferredSize().width);
    PanelTestSupport.settle(() -> layOut(base));
    final int experimentWidth = onEdt(() -> column(COL_EXPERIMENT).getWidth());
    final int pathWidth = onEdt(() -> column(COL_PATH).getWidth());
    final int wider = base + Math.max(0, fullPathWidth() - pathWidth) + onEdt(() -> Dialogs.width(table(), 5));
    PanelTestSupport.settle(() -> layOut(wider));
    assertEquals("the Experiment column gains nothing", experimentWidth,
        (int) onEdt(() -> column(COL_EXPERIMENT).getWidth()));
    assertEquals("the path column gains all", pathWidth + wider - base,
        (int) onEdt(() -> column(COL_PATH).getWidth()));
    for (int row = 0; row < EXPERIMENTS.length; row++) {
      final JLabel path = cell(row, COL_PATH);
      assertEquals(annotationPath(experimentAt(row)), path.getText());
      assertNull(path.getToolTipText());
    }
  }

  /**
   * ETable fits a column to its cells on a double-click on a header border (and on Ctrl+'+'), and holds it at that
   * width for one layout. Done on the path column, that leaves no blank strip beside the table, and the path still gives
   * way before the experiment names in a narrower panel.
   */
  @Test
  public void fittingThePathColumnToItsCellsChangesNothing() throws Exception {
    buildPanel();
    PanelTestSupport.settle(this::fillRows);
    final int minimum = onEdt(() -> panel.getMinimumSize().width);
    final int wide = minimum + fullPathWidth();
    PanelTestSupport.settle(() -> layOut(wide));
    PanelTestSupport.settle(() -> {
      // what ETable's header runs on a double-click on the border right of the path column
      try {
        final Method fit = ETableColumn.class.getDeclaredMethod("updatePreferredWidth", JTable.class, boolean.class);
        fit.setAccessible(true);
        fit.invoke(column(COL_PATH), table(), true);
      } catch (ReflectiveOperationException e) {
        throw new IllegalStateException(e);
      }
      panel.validate(); // the layout that runs while ETable holds the column at its new width
    });
    final int[] widths = onEdt(() -> new int[] {table().getWidth(), table().getColumnModel().getTotalColumnWidth()});
    assertEquals("the columns fill the table", widths[0], widths[1]);

    PanelTestSupport.settle(() -> layOut(minimum));
    for (int row = 0; row < EXPERIMENTS.length; row++) {
      final JLabel name = cell(row, COL_EXPERIMENT);
      assertEquals(experimentAt(row), name.getText());
      assertNull(name.getToolTipText());
    }
  }

  /**
   * A text that fits is whole; one that does not keeps as much of its end ({@code cutStart}) or of its start as fits
   * with the ellipsis; in less room than the ellipsis, only the ellipsis is left.
   */
  @Test
  public void fitCutsATextToItsRoom() {
    final FontMetrics fm = new JLabel().getFontMetrics(new Font(Font.MONOSPACED, Font.PLAIN, 12));
    final String text = annotationPath(EXPERIMENTS[0]);
    final int all = fm.stringWidth(text);
    assertEquals(text, TmtAnnotationTable.fit(text, fm, all, true));
    for (boolean cutStart : new boolean[] {true, false}) {
      for (int room = all - 1; room >= fm.stringWidth(ELLIPSIS); room--) { // every room, the exact fits included
        final String shown = TmtAnnotationTable.fit(text, fm, room, cutStart);
        assertTrue(shown, fm.stringWidth(shown) <= room);
        final String kept = cutStart ? shown.substring(1) : shown.substring(0, shown.length() - 1);
        assertTrue(shown, cutStart ? shown.startsWith(ELLIPSIS) && text.endsWith(kept)
            : shown.endsWith(ELLIPSIS) && text.startsWith(kept));
        // one more character would not fit
        final String more = cutStart ? ELLIPSIS + text.substring(text.length() - kept.length() - 1)
            : text.substring(0, kept.length() + 1) + ELLIPSIS;
        assertTrue(more, fm.stringWidth(more) > room);
      }
      assertEquals(ELLIPSIS, TmtAnnotationTable.fit(text, fm, 0, cutStart));
    }
  }

  /**
   * Builds the panel with FragPipe's look and feel, in a frame of its own that is packed but not shown, so that it is
   * measured with the screen's scale as in FragPipe.
   */
  private void buildPanel() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    previousLaf = onEdt(UIManager::getLookAndFeel);
    PanelTestSupport.settle(SwingUtils::setLaf);
    panel = PanelTestSupport.build(TmtiPanel::new);
    PanelTestSupport.settle(() -> {
      frame = new JFrame();
      // no layout: the panel gets the width the test gives it, which the window would hold to the screen's width
      frame.getContentPane().setLayout(null);
      frame.getContentPane().add(panel);
      frame.pack();
    });
  }

  /** The rows as {@code TmtiPanel.on(MessageLcmsFilesList)} fills them. */
  private void fillRows() {
    final List<ExpNameToAnnotationFile> rows = new ArrayList<>();
    for (String experiment : EXPERIMENTS) {
      rows.add(new ExpNameToAnnotationFile(experiment, null, annotationPath(experiment)));
    }
    table().fetchModel().dataClear();
    table().fetchModel().dataAddAll(rows);
  }

  private static String annotationPath(String experiment) {
    return FOLDER + experiment + "\\annotation.txt";
  }

  /** Lays the panel out {@code width} wide, at its preferred height. */
  private void layOut(int width) {
    panel.setBounds(0, 0, width, panel.getPreferredSize().height);
    panel.validate();
  }

  /** The width of a path column that shows the first row's path whole. */
  private int fullPathWidth() throws Exception {
    final JLabel path = cell(0, COL_PATH);
    final String full = annotationPath(experimentAt(0));
    return onEdt(() -> path.getFontMetrics(path.getFont()).stringWidth(full) + path.getInsets().left
        + path.getInsets().right + table().getIntercellSpacing().width);
  }

  private TmtAnnotationTable table() {
    for (Component c : PanelTestSupport.descendants(panel)) {
      if (c instanceof TmtAnnotationTable) {
        return (TmtAnnotationTable) c;
      }
    }
    throw new IllegalStateException("no annotation table");
  }

  private TableColumn column(int modelColumn) {
    return table().getColumnModel().getColumn(table().convertColumnIndexToView(modelColumn));
  }

  private String experimentAt(int row) throws Exception {
    return onEdt(() -> (String) table().getModel().getValueAt(table().convertRowIndexToModel(row), COL_EXPERIMENT));
  }

  /** The renderer of the cell at view row {@code row} and model column {@code modelColumn}, as the table paints it. */
  private JLabel cell(int row, int modelColumn) throws Exception {
    return onEdt(() -> {
      final TmtAnnotationTable t = table();
      final int col = t.convertColumnIndexToView(modelColumn);
      final JLabel r = (JLabel) t.prepareRenderer(t.getCellRenderer(row, col), row, col);
      // a copy: the table reuses its renderer for every cell
      final JLabel copy = new JLabel(r.getText());
      copy.setFont(r.getFont());
      copy.setBorder(r.getBorder());
      copy.setToolTipText(r.getToolTipText());
      return copy;
    });
  }

  private static <T> T onEdt(Callable<T> c) throws Exception {
    final AtomicReference<T> result = new AtomicReference<>();
    final AtomicReference<Exception> failure = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> {
      try {
        result.set(c.call());
      } catch (Exception e) {
        failure.set(e);
      }
    });
    if (failure.get() != null) {
      throw failure.get();
    }
    return result.get();
  }

  @Test
  public void plainAnnotationMatchesItsLabel() throws Exception {
    assertEquals("TMT-18", TmtiPanel.validateAnnotations(annotations("TMT-18")).getName());
    assertEquals("TMT-35", TmtiPanel.validateAnnotations(annotations("TMT-35")).getName());
  }

  /**
   * Same format as the annotation files that FragPipe writes for hyperplexing.
   */
  @Test
  public void hyperplexAnnotationMatchesItsLabel() throws Exception {
    File file = tempFolder.newFile("experiment_annotation.txt");
    StringBuilder sb = new StringBuilder();
    for (String prefix : new String[]{"light", "medium", "heavy"}) {
      for (String reagentName : label("TMT-35").getReagentNames()) {
        sb.append(prefix).append("_").append(reagentName).append(" ").append(reagentName.equals("126") ? prefix + "Bridge" : prefix + "__" + reagentName).append("\n");
      }
    }
    Files.write(file.toPath(), sb.toString().getBytes(StandardCharsets.UTF_8));
    List<QuantLabelAnnotation> annotations = TmtiPanel.parseTmtAnnotationFile(file);
    assertEquals(105, annotations.size());
    assertEquals("TMT-35", TmtiPanel.validateAnnotations(annotations).getName());

    assertEquals("TMT-18", TmtiPanel.validateAnnotations(annotations("TMT-18", "light_", "heavy_")).getName());
    assertEquals("TMT-16", TmtiPanel.validateAnnotations(annotations("TMT-16", "Light_", "Medium_")).getName()); // IonQuant accepts the prefixes in any case.
  }

  @Test
  public void hyperplexAnnotationWithoutAllReagentNamesIsAnError() {
    List<QuantLabelAnnotation> annotations = annotations("TMT-18", "light_", "heavy_");
    annotations.remove(annotations.size() - 1);
    String message = validationError(annotations);
    assertTrue(message, message.contains("For hyperplexing, each of light_, heavy_\nneeds all reagent names of the same label type."));
    assertFalse(message, message.contains("Unknown label names"));

    annotations = annotations("TMT-18", "light_");
    annotations.addAll(annotations("TMT-16", "heavy_"));
    validationError(annotations);
  }

  @Test
  public void hyperplexAndPlainReagentNamesTogetherAreAnError() {
    List<QuantLabelAnnotation> annotations = annotations("TMT-18", "light_");
    annotations.addAll(annotations("TMT-18"));
    String message = validationError(annotations);
    assertTrue(message, message.contains("but these do not:\n126, 127N,"));
  }

  /**
   * FragPipe needs at least two hyperplexing labels, and IonQuant does not remove the prefixes without hyperplexing.
   */
  @Test
  public void hyperplexAnnotationWithOnePrefixIsAnError() {
    String message = validationError(annotations("TMT-18", "light_"));
    assertTrue(message, message.endsWith("but given annotations only have light_."));
  }

  @Test
  public void unknownReagentNamesAreListedWithTheirPrefixes() {
    List<QuantLabelAnnotation> annotations = annotations("TMT-18", "light_", "heavy_");
    annotations.set(0, new QuantLabelAnnotation("light_999", "sample"));
    String message = validationError(annotations);
    assertTrue(message, message.endsWith("\nUnknown label names: light_999"));
  }

  @Test
  public void emptyAnnotationIsAnError() {
    validationError(new ArrayList<>());
  }

  /** A name the file chooser accepts is kept: annotation.txt was written as annotation.txt_annotation.txt. */
  @Test
  public void anAnnotationIsSavedUnderTheNameChosenWhenItEndsInAnnotationTxt() throws Exception {
    final java.nio.file.Path dir = tempFolder.getRoot().toPath();
    for (String kept : new String[]{"annotation.txt", "plex1_annotation.txt", "plex1annotation.txt"}) {
      assertEquals(dir.resolve(kept), TmtiPanel.annotationFile(dir.resolve(kept)));
    }
    assertEquals(dir.resolve("plex1_annotation.txt"), TmtiPanel.annotationFile(dir.resolve("plex1_annotation")));
    assertEquals(dir.resolve("plex1_annotation.txt"), TmtiPanel.annotationFile(dir.resolve("plex1")));
    assertEquals(dir.resolve("plex1.txt_annotation.txt"), TmtiPanel.annotationFile(dir.resolve("plex1.txt")));
  }

  private static QuantLabel label(String name) {
    return QuantLabel.LABELS.stream().filter(ql -> ql.getName().equals(name)).findFirst().orElseThrow();
  }

  private static List<QuantLabelAnnotation> annotations(String labelName, String... prefixes) {
    List<QuantLabelAnnotation> annotations = new ArrayList<>();
    for (String prefix : prefixes.length == 0 ? new String[]{""} : prefixes) {
      for (String reagentName : label(labelName).getReagentNames()) {
        annotations.add(new QuantLabelAnnotation(prefix + reagentName, prefix + "sample_" + reagentName));
      }
    }
    return annotations;
  }

  private static String validationError(List<QuantLabelAnnotation> annotations) {
    try {
      QuantLabel quantLabel = TmtiPanel.validateAnnotations(annotations);
      fail("Matched " + quantLabel.getName());
      return null;
    } catch (TmtAnnotationValidationException ex) {
      assertTrue(ex.getMessage(), ex.getMessage().startsWith("No known quant label types match") || ex.getMessage().startsWith("Some labeling reagent names") || ex.getMessage().startsWith("Hyperplexing needs"));
      return ex.getMessage();
    }
  }
}
