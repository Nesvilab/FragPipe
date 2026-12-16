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

package org.nesvilab.fragpipe.tools.transferlearning;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.List;
import javax.swing.JButton;
import javax.swing.text.JTextComponent;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.ModsTableModel;
import org.nesvilab.fragpipe.dialogs.CustomModsEditorDialog;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmModsUtils;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Field;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Suggestion;
import org.nesvilab.fragpipe.util.SDRFtable;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.UiText;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * The button beside a custom modifications field that opens the custom modifications editor
 * ({@link CustomModsEditorDialog}) on the field's text, and writes the text OK gives back into the field. Its menu of
 * the MSFragger tab's modifications is read when it opens, and its Add to MSFragger tab writes the tab's variable
 * modifications table. The button is unnamed, so it saves nothing.
 */
public final class CustomModsButton {

  private static final Logger log = LoggerFactory.getLogger(CustomModsButton.class);
  /** The button's text. */
  public static final String TEXT = "Edit mods...";

  private CustomModsButton() {
  }

  /** A button that edits the custom modifications {@code text} holds, the field {@code field} says. */
  public static JButton forField(Field field, JTextComponent text) {
    final JButton b = new JButton(TEXT);
    b.setToolTipText(SwingUtils.makeHtml("Define the custom modifications in a table: name, sites, composition and "
        + "mass, each in a cell of its own,\nor add them from the MSFragger tab's modifications. OK writes them in the "
        + "format FragCast reads."));
    b.addActionListener(e -> {
      final String value = nonGhostText(text);
      final String result = CustomModsEditorDialog.edit(b, field, value, CustomModsButton::fromMsfraggerTab,
          CustomModsButton::msfraggerVarMods);
      if (result != null && !result.equals(value)) {
        text.setText(result);
      }
    });
    return b;
  }

  private static String nonGhostText(JTextComponent field) {
    final String text = field instanceof UiText ? ((UiText) field).getNonGhostText() : field.getText();
    return text == null ? "" : text.trim();
  }

  /**
   * The MSFragger tab's enabled variable modifications and mass offsets with a mass, one per mass as PTMProphet-rs is
   * given them, each with the UniMod modification FragCast resolves its mass to, if any.
   */
  public static List<Suggestion> fromMsfraggerTab() {
    final TabMsfragger tab = Bus.getStickyEvent(TabMsfragger.class);
    if (tab == null) {
      return List.of();
    }
    final List<Mod> varMods = tab.getVarModsTable();
    List<Mod> offsets = List.of();
    try {
      offsets = tab.getOffsetsAsMods();
    } catch (RuntimeException ex) {
      // offsets MSFragger could not read: the run says so; the menu lists the variable modifications
      log.warn("Could not read the mass offsets for the custom modifications editor: {}", ex.getMessage());
    }
    final List<Suggestion> out = new ArrayList<>();
    for (PtmModsUtils.Entry e : PtmModsUtils.entries(varMods, offsets)) {
      final String sites = CustomModsModel.sitesFromPtm(e.sites());
      if (sites.isEmpty()) {
        continue;
      }
      out.add(new Suggestion(new BigDecimal(Float.toString(e.mass())).toPlainString(), e.mass(), sites,
          unimodName(e.mass())));
    }
    return out;
  }

  /** The MSFragger tab's variable modifications table, which the editor adds rows to; null without the tab. */
  public static ModsTableModel msfraggerVarMods() {
    final TabMsfragger tab = Bus.getStickyEvent(TabMsfragger.class);
    return tab == null ? null : tab.getVarModsModel();
  }

  /** The UniMod modification FragCast resolves {@code mass} to, the closest within its tolerance; else null. */
  private static String unimodName(double mass) {
    try {
      return SDRFtable.closestUnimod(mass, CustomModsModel.UNIMOD_TOL);
    } catch (RuntimeException | LinkageError ex) {
      log.debug("No UniMod lookup for {}", mass, ex);
      return null;
    }
  }
}
