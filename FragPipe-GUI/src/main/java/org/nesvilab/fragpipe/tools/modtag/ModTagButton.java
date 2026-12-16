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

package org.nesvilab.fragpipe.tools.modtag;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;
import java.util.function.Supplier;
import javax.swing.JButton;
import javax.swing.text.JTextComponent;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.CmdPtmProphetRs;
import org.nesvilab.fragpipe.dialogs.ModTagEditorDialog;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmModsUtils;
import org.nesvilab.fragpipe.tools.ptmprophetrs.PtmProphetRsPanel;
import org.nesvilab.fragpipe.util.SDRFtable;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * The button beside a mod tag field that opens the mod tag editor ({@link ModTagEditorDialog}) with the MSFragger
 * tab's modifications, and writes the tag OK gives back into the field. The button is unnamed, so it saves nothing.
 */
public final class ModTagButton {

  private static final Logger log = LoggerFactory.getLogger(ModTagButton.class);
  /** The button's text. */
  public static final String TEXT = "Choose mods...";

  private ModTagButton() {
  }

  /** A button that edits the mod tag a field holds, as {@code tool} writes it. */
  public static JButton forField(ModTagTool tool, JTextComponent field) {
    return create(tool, () -> nonGhostText(field), v -> field.setText(v),
        "Choose the modifications for the " + tool.toolName + " mod tag from the MSFragger tab's variable "
            + "modifications and mass offsets, and write them in the format " + tool.toolName + " reads");
  }

  /**
   * A button that edits the {@code --mods} option of PTMProphet-rs's command line, leaving its other options as they
   * are ({@link ModTagModel#withMods}).
   */
  public static JButton forPtmProphetRs(JTextComponent cmdField) {
    return create(ModTagTool.PTMPROPHET_RS, () -> ModTagModel.modsOf(nonGhostText(cmdField)),
        v -> cmdField.setText(ModTagModel.withMods(nonGhostText(cmdField), v)),
        "Choose the modifications PTMProphet-rs localizes (its --mods option) from the MSFragger tab's variable "
            + "modifications and mass offsets");
  }

  private static JButton create(ModTagTool tool, Supplier<String> get, Consumer<String> set, String tooltip) {
    final JButton b = new JButton(TEXT);
    b.setToolTipText(SwingUtils.makeHtml(tooltip));
    b.addActionListener(e -> {
      final String value = get.get();
      final String result = ModTagEditorDialog.edit(b, fromMsfraggerTab(tool), value);
      if (result != null && !result.equals(value)) {
        set.accept(result);
      }
    });
    return b;
  }

  private static String nonGhostText(JTextComponent field) {
    final String text = field instanceof org.nesvilab.utils.swing.UiText
        ? ((org.nesvilab.utils.swing.UiText) field).getNonGhostText() : field.getText();
    return text == null ? "" : text.trim();
  }

  /**
   * The rows of the editor for the MSFragger tab as it is now: its enabled variable modifications and mass offsets, as
   * PTMProphet-rs is given them, the fixed masses on residues for TMT-Integrator, and the localization columns of the
   * PTM site localization command line for FragReporter. Philosopher's group FDR list shows no likely names, so its
   * rows look none up.
   */
  public static ModTagModel fromMsfraggerTab(ModTagTool tool) {
    final TabMsfragger tab = Bus.getStickyEvent(TabMsfragger.class);
    List<Mod> varMods = List.of();
    List<Mod> offsets = List.of();
    Map<Character, Double> fixed = Map.of();
    if (tab != null) {
      varMods = tab.getVarModsTable();
      fixed = ModTagModel.fixedMassesByResidue(tab.getFixedModsTable());
      try {
        offsets = tab.getOffsetsAsMods();
      } catch (RuntimeException ex) {
        // offsets MSFragger could not read: the run says so; the editor lists the variable modifications
        log.warn("Could not read the mass offsets for the mod tag editor: {}", ex.getMessage());
      }
    }
    List<String> columns = List.of();
    if (tool.syntax == ModTagTool.Syntax.FRAGREPORTER) {
      final PtmProphetRsPanel ptm = Bus.getStickyEvent(PtmProphetRsPanel.class);
      if (ptm != null) {
        try {
          columns = CmdPtmProphetRs.localizationColumns(ptm.getCmdLineOpts());
        } catch (RuntimeException ex) {
          log.warn("Could not read the PTM site localization command line: {}", ex.getMessage());
        }
      }
    }
    return ModTagModel.of(tool, PtmModsUtils.entries(varMods, offsets), fixed, columns,
        tool.syntax == ModTagTool.Syntax.PHILOSOPHER ? null : ModTagButton::unimodName);
  }

  /** The Unimod modification of this mass on these sites, where only one fits; else of this mass alone; else null. */
  private static String unimodName(PtmModsUtils.Entry e) {
    try {
      final ArrayList<String> sites = new ArrayList<>();
      for (char c : e.sites().toCharArray()) {
        if (c >= 'A' && c <= 'Z') {
          sites.add(String.valueOf(c));
        } else if (c == 'n') {
          sites.add("N-term");
        } else if (c == 'c') {
          sites.add("C-term");
        }
      }
      String name = SDRFtable.matchUnimod(e.mass(), sites);
      if (name == null && !sites.isEmpty()) {
        name = SDRFtable.matchUnimod(e.mass(), new ArrayList<>());
      }
      return name;
    } catch (RuntimeException | LinkageError ex) {
      log.debug("No Unimod name for {}", e, ex);
      return null;
    }
  }
}
