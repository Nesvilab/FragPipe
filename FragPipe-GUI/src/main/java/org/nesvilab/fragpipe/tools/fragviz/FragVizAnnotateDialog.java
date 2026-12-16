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

package org.nesvilab.fragpipe.tools.fragviz;

import java.awt.Component;
import java.awt.Dialog;
import java.awt.Frame;
import java.awt.event.KeyEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.util.List;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.KeyStroke;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FormLayouts;

/**
 * The Run tab's annotation settings for "Export matched fragments": how FragViz annotates each PSM's
 * matched fragments. Opens on the settings given and, on OK, hands back the ones it shows; the Run
 * tab saves them ({@link FragVizAnnotateStore}).
 *
 * <p>The settings ({@link FragVizAnnotatePanel}) in the page insets, then Reset to defaults, OK and Cancel at the right
 * (GUI-LAYOUT.md, section 1, Dialogs). A small form: it packs and is not resizable.
 */
public class FragVizAnnotateDialog extends JDialog {

  public static final String TITLE = "FragViz annotation settings";

  private final FragVizAnnotatePanel panel;
  private int dialogResult = JOptionPane.CLOSED_OPTION;

  public FragVizAnnotateDialog(Frame parent, FragVizAnnotateParams current) {
    super(parent, TITLE, true);
    panel = new FragVizAnnotatePanel(current);
    init();
    pack();
    // the note is measured on fewer lines once it has the width of the form: packed again, the window keeps no blank
    // band where its second line was (the window is not resizable, so nothing else takes that room)
    FormLayouts.relayout(panel.intro().text());
    pack();
    setLocationRelativeTo(parent);
  }

  private void init() {
    setModalityType(Dialog.ModalityType.APPLICATION_MODAL);
    setIconImages(ToolingUtils.loadIcon());

    final JButton buttonReset = new JButton("Reset to defaults");
    buttonReset.setToolTipText("<html>Set every option back to FragViz's default.<br>"
        + "Whether to override the defaults, and whether to match MSFragger, stays as chosen.");
    buttonReset.addActionListener(e -> panel.resetIndividualSettings());
    final JButton buttonOk = new JButton("OK");
    buttonOk.addActionListener(e -> onOk());
    final JButton buttonCancel = new JButton("Cancel");
    buttonCancel.addActionListener(e -> onCancel());
    getRootPane().setDefaultButton(buttonOk);

    // the window's close button and Escape cancel
    setDefaultCloseOperation(DO_NOTHING_ON_CLOSE);
    addWindowListener(new WindowAdapter() {
      @Override
      public void windowClosing(WindowEvent e) {
        onCancel();
      }
    });

    // OK and Cancel in the order the platform's dialogs put them, as their tags "ok" and "cancel" did
    final Component[] okCancel = Dialogs.okCancel(buttonOk, buttonCancel);
    final JPanel content = Dialogs.content(panel, buttonReset, okCancel[0], okCancel[1]);
    content.registerKeyboardAction(e -> onCancel(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0),
        JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT);
    setContentPane(content);
    setResizable(false);
  }

  private void onOk() {
    final List<String> problems = panel.getParams().check();
    if (!problems.isEmpty()) {
      SwingUtils.showErrorDialog(this, String.join("\n", problems), TITLE);
      return;
    }
    dialogResult = JOptionPane.OK_OPTION;
    dispose();
  }

  private void onCancel() {
    dialogResult = JOptionPane.CANCEL_OPTION;
    dispose();
  }

  /** {@link JOptionPane#OK_OPTION} once closed with OK. */
  public int getDialogResult() {
    return dialogResult;
  }

  /** The settings the dialog shows. */
  public FragVizAnnotateParams getParams() {
    return panel.getParams();
  }
}
