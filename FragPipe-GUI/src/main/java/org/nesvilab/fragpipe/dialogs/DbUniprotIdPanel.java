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

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.tabs.TabDatabase;
import org.nesvilab.utils.StringUtils;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import javax.swing.*;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.UiText;

public class DbUniprotIdPanel extends JPanel {

  private ButtonGroup btnGroupUniprotIds;
  private List<JRadioButton> radios;
  private JRadioButton radioOther;
  private UiText textSpikeInFASTA;
  private JTextField textOther;
  private JCheckBox checkIsReviewed;
  private JCheckBox checkAddContaminants;
  private JCheckBox checkAddIsoforms;
  private JCheckBox checkAddDecoys;
  private JCheckBox checkAddIrt;

  private static final String PROP_UNIPROT_IDS = "database.uniprot.ids";
  public static final Pattern RE_UNIPROT_ID = Pattern.compile("Uniprot ID:.*?\\b(.+?)\\b", Pattern.CASE_INSENSITIVE);

  public DbUniprotIdPanel() {
    initMore();
  }

  /**
   * The message of "Download options", one surface for a small option pane: the organisms' radio buttons, the last,
   * "Other", with the proteome IDs' field beside it; under "Options", the check boxes; under "Spike-in sequences (do
   * not include decoys)", the FASTA file's row. "Other" and "FASTA file path" share the label column, so the two fields
   * line up.
   */
  private void initMore() {
    // add external spike-in sequences from an existing FASTA file
    textSpikeInFASTA = FieldWidth.set(new UiText(), FieldWidth.FILL);

    FormEntry feDbPath = Fragpipe.fe(textSpikeInFASTA, "spike-in-db-path").label("FASTA file path").create();
    JButton btnBrowse = feDbPath.browseButton("Browse", "optional",
            () -> TabDatabase.createFilechooserFasta(textSpikeInFASTA),
            paths -> textSpikeInFASTA.setText(paths.get(0).toString()));

    // option checkboxes
    checkIsReviewed = new JCheckBox("Reviewed sequences only", true);
    checkAddDecoys = new JCheckBox("Add decoys", true);
    checkAddContaminants = new JCheckBox("Add common contaminants", true);
    checkAddIsoforms = new JCheckBox("Add isoforms", false);
    checkAddIrt = new JCheckBox("Add iRT sequences", false);
    checkAddDecoys.setToolTipText("<html>Decoy sequences will be generated based on the downloaded database.<br/>\n" +
            "Decoys are required for FDR estimation.");

    // organism selection radio buttons
    radios = new ArrayList<>();
    btnGroupUniprotIds = new ButtonGroup();
    String ids = null;
    try {
      ids = ThisAppProps.getLocalProperties().getProperty(PROP_UNIPROT_IDS);
    } catch (IllegalStateException ignored) {}
    if (!StringUtils.isNullOrWhitespace(ids)) {
      Arrays.stream(ids.split(";;")).map(String::trim).forEach(id -> radios.add(new JRadioButton(id)));
    } else {
      radios.add(new JRadioButton("Human - Uniprot ID: UP000005640"));
      radios.add(new JRadioButton("Mouse - Uniprot ID: UP000000589"));
    }
    radioOther = new JRadioButton("Other");
    radios.add(radioOther);
    if (radios.isEmpty())
      throw new IllegalStateException("no radio buttons");
    radios.get(0).setSelected(true);
    radios.forEach(r -> btnGroupUniprotIds.add(r));

    textOther = FieldWidth.set(new JTextField(), FieldWidth.FILL); // a list of proteome IDs
    textOther.setToolTipText("<html>Uniprot ID, similar to: UP000005640<br/>See https://www.uniprot.org/proteomes");

    final FormGroup g = new FormGroup("Select organism / Input proteome ID", 1);
    for (JRadioButton radio : radios) {
      if (radio != radioOther) {
        g.span(radio, false);
      }
    }
    g.row(FormGroup.label(radioOther), textOther);
    g.para().span(new GroupHeader("Options"));
    for (JCheckBox check : List.of(checkIsReviewed, checkAddDecoys, checkAddContaminants, checkAddIsoforms,
        checkAddIrt)) {
      g.span(check, false);
    }
    g.para().span(new GroupHeader("Spike-in sequences (do not include decoys)"));
    g.row(feDbPath, btnBrowse);

    setOpaque(false);
    FormLayouts.fill(this, g);
  }

  /**
   * Only to be called if user clicked OK on dialog.
   */
  public String getSelectedUniprotId() {
    for (JRadioButton radio : radios) {
      if (!radio.isSelected())
        continue;
      if (radioOther == radio) {
        // selected manual selection
        final String text = textOther.getText().trim();
        return StringUtils.isNullOrWhitespace(text) ? null : text;
      } else {
        final String text = radio.getText();
        Matcher m = RE_UNIPROT_ID.matcher(text);
        if (!m.find())
          throw new IllegalStateException("Could not match radio button text to regular expression.");
        return m.group(1);
      }
    }
    return null;
  }

  public boolean isReviewed() {
    return checkIsReviewed.isSelected();
  }

  public boolean isAddContaminants() {
    return checkAddContaminants.isSelected();
  }

  public boolean isAddIsoforms() {
    return checkAddIsoforms.isSelected();
  }

  public boolean isAddDecoys() {
    return checkAddDecoys.isSelected();
  }

  public boolean isAddIrt() {
    return checkAddIrt.isSelected();
  }

  public Path addSpikeIn() {
    final String text = textSpikeInFASTA.getNonGhostText().trim();
    if (StringUtils.isNullOrWhitespace(text))
      return null;
    return Paths.get(text);
  }
}
