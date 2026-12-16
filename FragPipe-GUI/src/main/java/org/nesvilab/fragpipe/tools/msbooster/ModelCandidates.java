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

package org.nesvilab.fragpipe.tools.msbooster;

import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;
import javax.swing.BoxLayout;
import javax.swing.JCheckBox;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import org.nesvilab.fragpipe.tools.EngineGate;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.StringRepresentable;

/**
 * The models MSBooster may try when it searches for the best model of one property, one checkbox
 * each. A workflow and the UI cache store the ticked ones as MSBooster's names, comma-separated in
 * list order, as MSBooster's {@code rtSearchModelsString}, {@code ms2SearchModelsString} and
 * {@code imSearchModelsString} take them. Loading ticks exactly the names listed, ignoring case as
 * MSBooster does; a name the list does not offer, such as the DIA-NN FragPipe no longer bundles, is
 * dropped.
 * <p>
 * The checkboxes have no names of their own, so only the list as a whole is saved.
 */
final class ModelCandidates extends JPanel implements StringRepresentable {

  private final Map<String, JCheckBox> boxes = new LinkedHashMap<>();
  /** The FragCast row, or null when FragCast is not a candidate. */
  private final JCheckBox fragCast;
  private final String fragCastTooltip;

  /**
   * @param candidates the name shown, then MSBooster's name, in list order
   * @param ticked MSBooster's names of the candidates ticked at the start
   * @param tooltip the plain-text tooltip of a candidate, from MSBooster's name, or null for none
   */
  ModelCandidates(Map<String, String> candidates, Collection<String> ticked, Function<String, String> tooltip) {
    setLayout(new BoxLayout(this, BoxLayout.Y_AXIS));
    JCheckBox fragCastBox = null;
    for (Map.Entry<String, String> e : candidates.entrySet()) {
      final JCheckBox box = new JCheckBox(e.getKey(), ticked.contains(e.getValue()));
      box.setOpaque(false);
      final String text = tooltip.apply(e.getValue());
      box.setToolTipText(text == null ? null : SwingUtils.makeHtml(text));
      boxes.put(e.getValue(), box);
      add(box);
      if (MSBoosterPanel.MODEL_FRAGCAST.equals(e.getValue())) {
        fragCastBox = box;
      }
    }
    fragCast = fragCastBox;
    fragCastTooltip = fragCast == null ? null : fragCast.getToolTipText();
  }

  /** MSBooster's names of the ticked candidates, in list order. */
  List<String> ticked() {
    final List<String> names = new ArrayList<>();
    boxes.forEach((name, box) -> {
      if (box.isSelected()) {
        names.add(name);
      }
    });
    return names;
  }

  /** The FragCast row, or null when FragCast is not a candidate. */
  JCheckBox fragCastBox() {
    return fragCast;
  }

  /** The height of one row, for sizing the scroll pane the list sits in. */
  int rowHeight() {
    return boxes.isEmpty() ? 0 : boxes.values().iterator().next().getPreferredSize().height;
  }

  int rowCount() {
    return boxes.size();
  }

  /** Says on the FragCast row why FragCast cannot be used, or restores its tooltip when {@code problem} is null. */
  void setFragCastProblem(String problem) {
    if (fragCast == null) {
      return;
    }
    SwingUtilities.invokeLater(() -> fragCast.setToolTipText(problem == null ? fragCastTooltip
        : EngineGate.unavailableTooltip(MSBoosterPanel.MODEL_FRAGCAST + ": " + problem
            + "\nA run with it ticked is refused. Untick it to search without it.")));
  }

  @Override
  public String asString() {
    return String.join(",", ticked());
  }

  @Override
  public void fromString(String s) {
    final List<String> listed = new ArrayList<>();
    if (s != null) {
      for (String name : s.split(",")) {
        if (!name.isBlank()) {
          listed.add(name.trim());
        }
      }
    }
    boxes.forEach((name, box) -> box.setSelected(listed.stream().anyMatch(name::equalsIgnoreCase)));
  }
}
