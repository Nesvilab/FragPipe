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

import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiText;

/**
 * The custom modifications rows in the Transfer Learning and the Predicted Library panels of the Library Builder tab
 * ({@link #build}): the field, the button that edits it in a table ({@link CustomModsButton}), and a note under them,
 * a group without a title of its own, as the field's label says what it is. Transfer learning hands the value to
 * FragCast or the prediction server, and library prediction to the prediction server alone: a model FragCast
 * fine-tunes stores the modifications it was trained with, and FragCast reads them from the model whenever it
 * predicts with it, so FragCast predicting a library is not handed the field. The two panels share one
 * {@link javax.swing.text.Document}, as transfer learning and the library predicted with its model take the same
 * modifications. The Transfer Learning panel owns the field that is saved and loaded
 * ({@code transfer-learning.custom-mods}); the Predicted Library panel's is a mirror carrying a no-cache name, shown
 * only while the prediction server is selected, and then, while both panels are shown, only the Transfer Learning
 * panel's copy is visible.
 */
final class CustomModsBox {

  /**
   * The tooltip's format and example: the custom modification syntax FragCast, MSBooster, the prediction server and
   * FPOP-Reporter read ({@link CustomModSyntax}).
   */
  private static final String FORMAT_TOOLTIP =
      "<html>Define non-Unimod modifications. Format: <b>mod_name@sites,composition,mod_loss_composition,mod_mass</b><br>"
          + "Example: <b>Glycan@N,C(76)H(126)N(2)O(60),,2026.68698;D_to_pyrogluE@n,C(1)O(-1),,-3.9949;MyPTM@A,H(2)O(2)S(2),H(1)O(1),97.94962</b><br>"
          + "The columns are: mod name and sites, composition, mod loss composition (can be blank), and mod mass.<br>"
          + "The sites are one or more residue letters (e.g. <b>SEE-CITE@STY</b>), <b>n</b> or <b>c</b> for the peptide "
          + "N- or C-terminus, or <b>*</b> for all 20 residues.<br>"
          + "Isotopes are written as in UniMod, e.g. 2H(6) or 13C(6).<br>"
          + "Separate multiple modifications with semicolons.<br>";
  /** The field's tooltip. */
  static final String TOOLTIP = FORMAT_TOOLTIP
      + "Used by transfer learning, with FragCast or the prediction server, and by spectral library prediction on the "
      + "prediction server.<br>"
      + "A model fine-tuned with FragCast stores them, so FragCast reads them from the model when it predicts.<br>"
      + "The same field is in Transfer Learning and, with the prediction server, in Predicted Library (Library Builder "
      + "tab).</html>";

  /**
   * The note under the field: shortened, with the full wording in its icon's tooltip. "(can be blank)" and the
   * isotopes are left to the tooltips.
   */
  static final String NOTE = "Used by transfer learning, and by prediction on the prediction server; a model "
      + "fine-tuned with FragCast keeps them. Format: mod_name@sites,composition,mod_loss_composition,mod_mass; "
      + "separate mods with semicolons.";
  /** The note's full wording: the icon's tooltip. */
  static final String NOTE_FULL = "Used by transfer learning, with FragCast or the prediction server, and by spectral "
      + "library prediction on the prediction server. A model fine-tuned with FragCast stores them, and FragCast reads "
      + "them from the model whenever it predicts with it, rescoring included. This field is the same in Transfer "
      + "Learning and Predicted Library in the Library Builder tab; Predicted Library shows it only while the "
      + "prediction server is selected in the Config tab. "
      + "Format: mod_name@sites,composition,mod_loss_composition (can be blank),mod_mass, where the sites are residue "
      + "letters, n or c for a peptide terminus, or * for all 20 residues. "
      + "E.g., Glycan@N,C(76)H(126)N(2)O(60),,2026.68698 or SEE-CITE@STY,C(20)H(32)N(6)O(3)S(1),,436.22565. "
      + "Isotopes are written as in UniMod, e.g. 2H(6) or 13C(6). "
      + "Separate multiple mods with semicolons.";

  private CustomModsBox() {
  }

  /**
   * Builds the rows around {@code field}, which the caller has already created and named (so that the two panels can
   * name theirs differently): the label "Custom modifications", the field, which fills the row, and the button that
   * edits it in a table ({@link CustomModsButton}), then the note under them. The caller lines the group's label
   * column up with the rest of its card ({@link FormGroup#alignLabels}).
   */
  static FormGroup build(MigUtils mu, String fieldName, UiText field) {
    field.setColumns(40);
    FieldWidth.set(field, FieldWidth.FILL);
    FormEntry feCustomMods = mu.feb(fieldName, field)
        .label("Custom modifications")
        .tooltip(TOOLTIP)
        .create();

    final FormGroup g = new FormGroup(1);
    g.row(feCustomMods, CustomModsButton.forField(CustomModsModel.Field.LIBRARY_BUILDER, field));
    g.span(new Note(NOTE, NOTE_FULL));
    return g;
  }
}
