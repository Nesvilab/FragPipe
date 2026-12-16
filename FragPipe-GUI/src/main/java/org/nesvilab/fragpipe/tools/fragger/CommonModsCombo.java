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

package org.nesvilab.fragpipe.tools.fragger;

import java.awt.Component;
import java.util.ArrayList;
import java.util.List;
import java.util.function.Consumer;
import java.util.function.Function;
import javax.swing.DefaultListCellRenderer;
import javax.swing.JComboBox;
import javax.swing.JList;
import javax.swing.SwingUtilities;

/**
 * The "Add common mod" dropdowns of the MSFragger tab's mods tables ({@link CommonMods}) and of the mass offsets editor
 * ({@link CommonMassOffsets}).
 */
public final class CommonModsCombo {

  private CommonModsCombo() {
  }

  /**
   * A dropdown that adds a common mod when one is picked, then goes back to its prompt. It has no name, so it is not
   * saved in workflows.
   * @param prompt what the dropdown shows, e.g. "Add common mod..."
   * @param definition the tooltip of a mod in the list
   */
  public static <T> JComboBox<Object> create(String prompt, List<T> mods, String tooltip, Function<T, String> definition,
      Consumer<T> onPick) {
    List<Object> items = new ArrayList<>();
    items.add(prompt);
    items.addAll(mods);
    JComboBox<Object> combo = new JComboBox<>(items.toArray());
    combo.setToolTipText(tooltip);
    // a mod is added only when picked from the list: arrow keys just move the list's selection, and typing a letter
    // does not select (and so add) the first mod starting with it
    combo.putClientProperty("JComboBox.isTableCellEditor", Boolean.TRUE);
    combo.setKeySelectionManager((key, model) -> -1);
    combo.setRenderer(new DefaultListCellRenderer() {
      @Override
      @SuppressWarnings("unchecked")
      public Component getListCellRendererComponent(JList<?> list, Object value, int index, boolean isSelected, boolean cellHasFocus) {
        Component c = super.getListCellRendererComponent(list, value, index, isSelected, cellHasFocus);
        setToolTipText(value != null && !prompt.equals(value) ? definition.apply((T) value) : null);
        return c;
      }
    });
    combo.addActionListener(e -> {
      int index = combo.getSelectedIndex();
      if (index <= 0) {
        return;
      }
      SwingUtilities.invokeLater(() -> {
        combo.setSelectedIndex(0);
        onPick.accept(mods.get(index - 1));
      });
    });
    return combo;
  }
}
