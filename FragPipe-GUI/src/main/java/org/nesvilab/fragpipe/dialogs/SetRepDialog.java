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

import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.utils.swing.UiSpinnerInt;
import java.awt.Frame;
import java.awt.event.KeyEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.KeyStroke;

public class SetRepDialog extends javax.swing.JDialog {

  private JPanel p;
  private JButton buttonOK;
  private JButton buttonCancel;
  private final Frame parent;
  private UiSpinnerInt uiSpinnerReplicate;
  private int dialogResult = JOptionPane.CLOSED_OPTION;

  public SetRepDialog(Frame parent) {
    super(parent);
    this.parent = parent;
    init();
    postInit();
  }

  @Override
  public void dispose() {
    super.dispose();
  }

  private void postInit() {
    this.setDefaultCloseOperation(DISPOSE_ON_CLOSE);
    this.setLocationRelativeTo(parent);
    pack();
  }

  public boolean isOk() {
    return dialogResult == JOptionPane.OK_OPTION;
  }

  public int getReplicate() {
    return uiSpinnerReplicate.getActualValue();
  }

  /**
   * The dialog: "Replicate" and its spinner, then Save and Cancel (Dialogs.content, through SetValueForm). It packs to
   * its content and is not resizable.
   */
  private void init() {
    buttonOK = new JButton("Save");
    buttonCancel = new JButton("Cancel");

    uiSpinnerReplicate = new UiSpinnerInt(1, 1, 99999, 1, 5);

    p = SetValueForm.content("Replicate", "Set replicate", uiSpinnerReplicate, buttonOK, buttonCancel);
    setContentPane(p);
    setResizable(false);
    setModal(true);
    setModalityType(ModalityType.APPLICATION_MODAL);
    setTitle("Set replicate");
    setIconImages(ToolingUtils.loadIcon());
    getRootPane().setDefaultButton(buttonOK);

    buttonOK.addActionListener(e -> onOK());
    buttonCancel.addActionListener(e -> onCancel());
    setDefaultCloseOperation(DO_NOTHING_ON_CLOSE);
    addWindowListener(new WindowAdapter() {
      public void windowClosing(WindowEvent e) {
        onCancel();
      }
    });
    p.registerKeyboardAction(e -> onCancel(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0), JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT);
  }

  private void onOK() {
    dialogResult = JOptionPane.OK_OPTION;
    dispose();
  }

  private void onCancel() {
    dialogResult = JOptionPane.CANCEL_OPTION;
    dispose();
  }
}
