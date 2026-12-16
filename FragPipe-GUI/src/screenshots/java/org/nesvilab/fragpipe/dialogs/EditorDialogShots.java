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

import java.awt.Component;
import java.awt.Container;
import java.io.IOException;
import java.nio.file.Path;
import java.util.List;
import java.util.Set;
import javax.swing.JDialog;
import javax.swing.JTabbedPane;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsCheck.Context;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinition;
import org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader;
import org.nesvilab.fragpipe.tools.glyco.OxoniumIonDefinition;
import org.nesvilab.fragpipe.tools.modtag.ModTagModel;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsFile;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Field;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Suggestion;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

/**
 * The editor dialogs whose constructors or factories are package-private, and the help window, which
 * {@link GlycanEditorUi#showHelp} builds and shows at once, for {@code org.nesvilab.fragpipe.DialogShots}. Each is
 * built, not shown.
 */
public final class EditorDialogShots {

  private EditorDialogShots() {
  }

  /** The mass offsets editor, as "Edit mass offsets..." opens it. */
  public static JDialog massOffsets(List<MassOffset> offsets, boolean adjustForFixedMods, Context context) {
    return new MassOffsetsEditorDialog(null, offsets, adjustForFixedMods, context);
  }

  /** "Paste masses..." of the mass offsets editor, with {@code text} pasted. */
  public static JDialog pasteMassOffsets(Set<String> existing, String text) {
    return MassOffsetsAssignDialog.createPaste(null, existing, text);
  }

  /** "Set sites and ions..." of the mass offsets editor, for {@code nSelected} of {@code nRows} rows. */
  public static JDialog assignMassOffsets(int nSelected, int nRows) {
    return MassOffsetsAssignDialog.createAssign(null, nSelected, nRows);
  }

  /** The help window of a "?" button. */
  public static JDialog help(String title, String html) {
    return GlycanEditorUi.createHelp(null, title, html);
  }

  /**
   * The mass offsets help, as its "?" buttons open it, in the editor, its helpers and on the MSFragger tab, titled
   * {@code title}.
   */
  public static JDialog massOffsetsHelp(String title) {
    return help(title, MassOffsetsEditorDialog.HELP);
  }

  /**
   * The mod tag editor, as a tool's "Choose mods..." button opens it: the rows of {@code model}, for a field that
   * holds {@code value}.
   */
  public static JDialog modTagEditor(ModTagModel model, String value) {
    return new ModTagEditorDialog(null, model, value);
  }

  /**
   * The custom modifications editor, as a custom modifications field's "Edit mods..." button opens it: the entries of
   * {@code value}, and {@code suggestions} in its Add from MSFragger tab menu.
   */
  public static JDialog customModsEditor(Field field, String value, List<Suggestion> suggestions) {
    return new CustomModsEditorDialog(null, field, value, () -> suggestions, () -> null);
  }

  /**
   * The checklist of the custom modifications editor on the chemoproteomics probes FragPipe ships, for an editor that
   * holds {@code value}: as the Add chemoproteomics mod menu's Choose several... opens it, none ticked, or, with
   * {@code load}, as Load... opens a file, all ticked.
   */
  public static JDialog customModsPick(Field field, String value, boolean load) throws IOException {
    final CustomModsModel editor = new CustomModsModel(field);
    editor.read(value);
    return new CustomModsPickDialog(null, load ? CustomModsEditorDialog.LOAD_TITLE
        : CustomModsEditorDialog.CHOOSE_SEVERAL_TITLE, CustomModsFile.CHEMOPROTEOMICS,
        CustomModsFile.readRows(CustomModsFile.chemoproteomics()), editor, load);
  }

  /**
   * The glycan definitions editor, as "Edit Glycan Definitions..." opens it: the definitions read from {@code dir},
   * its tab {@code tab} (0 residues, 1 modifications, 2 oxonium ions) selected.
   */
  public static JDialog glycanDefinitions(Path dir, int tab) throws IOException {
    final List<GlycanDefinition> residues = GlycanDefinition.readResidues(dir.resolve(GlycoMassLoader.GLYCAN_RESIDUES_NAME));
    final List<GlycanDefinition> mods = GlycanDefinition.readMods(dir.resolve(GlycoMassLoader.GLYCAN_MODS_NAME));
    final List<OxoniumIonDefinition> ions = OxoniumIonDefinition.read(dir.resolve(GlycoMassLoader.OXONIUM_IONS_NAME));
    final GlycanDefinitionsEditorDialog d = new GlycanDefinitionsEditorDialog(null, dir, residues, mods, ions);
    final JTabbedPane tabs = findTabs(d.getContentPane());
    if (tabs == null) {
      throw new IllegalStateException("The glycan definitions editor has no tabs");
    }
    tabs.setSelectedIndex(tab); // as edit() does with its initial tab
    return d;
  }

  private static JTabbedPane findTabs(Component c) {
    if (c instanceof JTabbedPane) {
      return (JTabbedPane) c;
    }
    if (c instanceof Container) {
      for (Component child : ((Container) c).getComponents()) {
        final JTabbedPane found = findTabs(child);
        if (found != null) {
          return found;
        }
      }
    }
    return null;
  }
}
