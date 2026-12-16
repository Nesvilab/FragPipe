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

import java.util.Locale;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiUtils;
import org.nesvilab.utils.swing.WorkArea;
import java.awt.Dimension;
import java.awt.Frame;
import java.awt.event.KeyEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Optional;
import java.util.stream.Collectors;
import javax.swing.BorderFactory;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.KeyStroke;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.api.SimpleETable;
import org.nesvilab.fragpipe.api.SimpleTableModel;
import org.nesvilab.fragpipe.api.TableModelColumn;
import org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabel;
import org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabelAnnotation;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtAnnotationTable.ExpNameToAnnotationFile;

/**
 * The annotation of one TMT-Integrator experiment: a sample name for each labeling reagent. One surface in the page
 * insets (GUI-LAYOUT.md, section 1, Dialogs): the row that loads annotation stubs, then the table, which shows
 * {@value #VISIBLE_ROWS} rows and takes the room the window gains, then Save and Cancel at the right. It is resizable,
 * no smaller than it packs to, and on a screen too small for the rows the table gives up rows so that the window fits
 * ({@link WorkArea#capScroll}).
 */
public class QuantLabelAnnotationDialog extends javax.swing.JDialog {
  private static final Logger log = LoggerFactory.getLogger(QuantLabelAnnotationDialog.class);
  /** The rows the table shows where the screen has the room: all the reagents of TMT-18. */
  static final int VISIBLE_ROWS = 18;
  private final ExpNameToAnnotationFile expNameToFilePathRow;
  private String initLabelName;
  private List<QuantLabelAnnotation> initAnnotations;

  private static final String[] HYPERPLEX_LABELS = {"light", "medium", "heavy"};

  private JPanel p;
  private JButton buttonOK;
  private JButton buttonCancel;
  private JButton buttonLoad;
  private SimpleETable table;
  private UiCombo comboLabelName;
  private UiCheck checkLight;
  private UiCheck checkMedium;
  private UiCheck checkHeavy;
  private SimpleTableModel<QuantLabelAnnotation> model;
  private Frame parent;
  private int dialogResult = JOptionPane.CLOSED_OPTION;

  public QuantLabelAnnotationDialog(java.awt.Frame parent, ExpNameToAnnotationFile expNameToFilePathRow,
      String initLabelName, List<QuantLabelAnnotation> initAnnotations) {
    super(parent);
    this.expNameToFilePathRow = expNameToFilePathRow;
    this.initLabelName = initLabelName;
    this.initAnnotations = initAnnotations == null ? Collections.emptyList() : initAnnotations;
    this.parent = parent;
    init();
    postInit();
  }

  /** The dialog's title for the experiment {@code expName}, which is empty for files with no Experiment. */
  static String title(String expName) {
    return expName == null || expName.isBlank()
        ? "Annotate labeling experiment (no Experiment name)"
        : "Annotate labeling experiment '" + expName + "'";
  }

  public SimpleTableModel<QuantLabelAnnotation> getModel() {
    return model;
  }

  @Override
  public void dispose() {
    super.dispose();
  }

  private void postInit() {
    this.setDefaultCloseOperation(DISPOSE_ON_CLOSE);
    pack();
    // placed once packed, at its size: centred on its owner, rather than its top left corner at the owner's centre
    this.setLocationRelativeTo(parent);
  }

  private void init() {
    buttonOK = new JButton("Save");
    buttonCancel = new JButton("Cancel");
    createTable();
    model.dataClear();
    model.dataAddAll(initAnnotations);

    JLabel labelLoad = new JLabel("Load annotation stubs for");
    checkLight = new UiCheck("Light", null, false);
    checkMedium = new UiCheck("Medium", null, false);
    checkHeavy = new UiCheck("Heavy", null, false);

    buttonLoad = new JButton("Load into table");
    buttonLoad.addActionListener(e -> {
      String labelName = (String) comboLabelName.getSelectedItem();
      Optional<QuantLabel> label = QuantLabel.LABELS.stream()
          .filter(ql -> ql.getName().equalsIgnoreCase(labelName)).findFirst();
      if (!label.isPresent()) {
        throw new IllegalStateException("Label from dropdown menu not present: " + labelName);
      }

      List<String> activeLabels = new ArrayList<>();
      if (checkLight.isSelected()) activeLabels.add("light");
      if (checkMedium.isSelected()) activeLabels.add("medium");
      if (checkHeavy.isSelected()) activeLabels.add("heavy");

      model.dataClear();
      if (activeLabels.isEmpty()) {
        for (String s : label.get().getReagentNames()) {
          model.dataAdd(new QuantLabelAnnotation(s,
              String.format("%s_%s", expNameToFilePathRow.expName, s)));
        }
      } else {
        for (String prefix : activeLabels) {
          for (String s : label.get().getReagentNames()) {
            model.dataAdd(new QuantLabelAnnotation(prefix + "_" + s,
                String.format("%s_%s_%s", prefix, expNameToFilePathRow.expName, s)));
          }
        }
      }
    });
    comboLabelName = UiUtils.createUiCombo(QuantLabel.LABELS.stream().map(QuantLabel::getName)
        .collect(Collectors.toList()));
    Optional<QuantLabel> label = QuantLabel.LABELS.stream()
        .filter(ql -> ql.getName().equalsIgnoreCase(initLabelName)).findFirst();
    label.ifPresent(quantLabel -> comboLabelName.setSelectedItem(quantLabel.getName()));

    // the rows at the columns' widths; the table takes the room the window gains
    table.setPreferredScrollableViewportSize(new Dimension(table.getPreferredSize().width,
        VISIBLE_ROWS * table.getRowHeight()));
    final FormGroup form = new FormGroup(1);
    form.row(FormGroup.label(labelLoad), comboLabelName, checkLight, checkMedium, checkHeavy, buttonLoad);
    form.unrel().spanToBottom(WorkArea.capScroll(new JScrollPane(table)));

    // Save and Cancel in the order the platform's dialogs put them, as their tags "ok" and "cancel" did
    p = Dialogs.resizable(Dialogs.content(form, Dialogs.okCancel(buttonOK, buttonCancel)));
    setContentPane(p);
    setModal(true);
    setModalityType(ModalityType.APPLICATION_MODAL);
    setTitle(title(expNameToFilePathRow.expName));
    setIconImages(ToolingUtils.loadIcon());
    getRootPane().setDefaultButton(buttonOK);

    buttonOK.addActionListener(e -> onOK());
    buttonCancel.addActionListener(e -> onCancel());
    // call onCancel() when cross is clicked
    setDefaultCloseOperation(DO_NOTHING_ON_CLOSE);
    addWindowListener(new WindowAdapter() {
      public void windowClosing(WindowEvent e) {
        onCancel();
      }
    });
    // call onCancel() on ESCAPE
    p.registerKeyboardAction(e -> onCancel(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0),
        JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT);
  }

  private void onOK() {
    // add your code here
    dialogResult = JOptionPane.OK_OPTION;
    dispose();
  }

  private void onCancel() {
    // add your code here if necessary
    dialogResult = JOptionPane.CANCEL_OPTION;
    dispose();
  }

  public int getDialogResult() {
    return dialogResult;
  }

  private static class QuantLabelAnnotationModel extends SimpleTableModel<QuantLabelAnnotation> {
    private static final Logger log = LoggerFactory.getLogger(QuantLabelAnnotationModel.class);

    public QuantLabelAnnotationModel(
        List<TableModelColumn<QuantLabelAnnotation, ?>> cols, int initSize) {
      super(cols, initSize);
    }

    @Override
    public void setValueAt(Object aValue, int rowIndex, int columnIndex) {
      super.setValueAt(aValue, rowIndex, columnIndex);
      log.debug("setValueAt() called for row: {}, col: {}", rowIndex, columnIndex);
      switch (columnIndex) {
        case 0:
          break;
        case 1:
          dataGet(rowIndex).setSample((String)aValue);
          this.fireTableCellUpdated(rowIndex, columnIndex);
          break;
      }
    }
  }

  private void createTable() {
//    TableModel model = JTableUtils.createTableModelFromBean(QuantLabelAnnotation.class,
//        Arrays.asList(new QuantLabelAnnotation("126", "test-sample")));

    List<TableModelColumn<QuantLabelAnnotation, ?>> cols = new ArrayList<>();
    cols.add(new TableModelColumn<>("Labeling reagent", String.class, false, QuantLabelAnnotation::getLabel));
    cols.add(new TableModelColumn<>("Sample name", String.class, true, QuantLabelAnnotation::getSample));
    final int numRows = 20;
    model = new QuantLabelAnnotationModel(cols, numRows);
    for (int i = 0; i < numRows; i++) {
      model.dataAdd(new QuantLabelAnnotation("", ""));
    }
    table = new SimpleETable(model);
    table.setFullyEditable(true);
    // no outline of its own inside the scroll pane's: a box in a box
    table.setBorder(BorderFactory.createEmptyBorder());
  }

  public static void main(String[] args) {
    Locale.setDefault(Locale.US);
    QuantLabelAnnotationDialog dialog = new QuantLabelAnnotationDialog(null,
        new ExpNameToAnnotationFile("test-experiment", Collections.emptyList(), "Not yet selected"),
        "TMT-10", Collections.emptyList());
    dialog.pack();
    dialog.setVisible(true);
    System.exit(0);
  }
}
