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

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import javax.swing.JPanel;
import org.nesvilab.utils.swing.UiText;

/**
 * The FragViz annotation settings as the Run tab keeps them: one hidden text field per workflow key
 * ({@link FragVizAnnotateParams#KEYS}), named by the key.
 *
 * <p>Workflow files and the UI cache are saved from, and loaded into, the named controls of the
 * main window's component tree. The annotation settings dialog is a window of its own, outside that
 * tree, so its controls would be neither saved nor loaded. It reads its settings from here when it
 * opens and writes them back here on OK, as the MBG residue picker and the detailed mass offset
 * editor do with a text field on their panel. These fields stay in the tree, hidden, so a workflow
 * saves them and loading one fills them, like any other control.
 */
public class FragVizAnnotateStore extends JPanel {

  private final Map<String, UiText> fields = new LinkedHashMap<>();

  /** Holds FragViz's default settings until a workflow, the UI cache or the dialog sets others. */
  public FragVizAnnotateStore() {
    setVisible(false);
    for (Map.Entry<String, String> e : new FragVizAnnotateParams().toMap().entrySet()) {
      final UiText field = new UiText(e.getValue());
      field.setName(e.getKey());
      fields.put(e.getKey(), field);
      add(field);
    }
  }

  /** The saved values, by workflow key. */
  public Map<String, String> values() {
    final Map<String, String> values = new LinkedHashMap<>();
    fields.forEach((key, field) -> values.put(key, field.getNonGhostText()));
    return values;
  }

  /**
   * The saved settings. A value that cannot be read (from a workflow edited by hand) is its
   * default, and {@code unreadable} gets a line naming it.
   */
  public FragVizAnnotateParams get(List<String> unreadable) {
    return FragVizAnnotateParams.fromMap(values(), unreadable);
  }

  public void set(FragVizAnnotateParams params) {
    params.toMap().forEach((key, value) -> fields.get(key).setText(value));
  }
}
