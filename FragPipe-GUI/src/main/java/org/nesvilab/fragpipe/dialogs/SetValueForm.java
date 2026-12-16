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

import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JPanel;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FormGroup;

/**
 * The content of the small dialogs that set one value of the selected LC-MS files on the Workflow tab
 * ({@link SetExpDialog}, {@link SetRepDialog}): a labelled field inside the page insets, and under it the Save and
 * Cancel buttons at the right, in the platform's order ({@link Dialogs#okCancel}).
 */
final class SetValueForm {

  private SetValueForm() {
  }

  /**
   * The content pane: {@code field} labelled {@code label}, whose tooltip is {@code oldLabel}, the label it had, then
   * {@code save} and {@code cancel}.
   */
  static JPanel content(String label, String oldLabel, JComponent field, JButton save, JButton cancel) {
    final JLabel l = new JLabel(label);
    l.setToolTipText(oldLabel);
    l.setLabelFor(field);
    final FormGroup form = new FormGroup(1);
    form.row(FormGroup.label(l), field);
    return Dialogs.content(form, Dialogs.okCancel(save, cancel));
  }
}
