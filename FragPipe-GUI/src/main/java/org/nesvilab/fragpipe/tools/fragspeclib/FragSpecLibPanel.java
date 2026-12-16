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

package org.nesvilab.fragpipe.tools.fragspeclib;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import java.awt.Component;
import java.awt.ItemSelectable;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.filechooser.FileNameExtensionFilter;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Panel for the Rust <b>FragSpecLib</b> empirical spectral library
 * generator, the sole EmpLib engine. Options map directly onto the {@code fragspeclib}
 * command-line flags. The library keeps every precursor; what transfer learning leaves out when it
 * fine-tunes on it is the Transfer Learning panel's ({@link TrainingFilter}).
 *
 * <p>Components are named under the {@code speclibgen.} prefix, which is the
 * long-standing key namespace for EmpLib generation in saved
 * workflows. Workflows written by much older releases may carry extra keys
 * beneath that prefix; those match no component here, so such a workflow keeps
 * library generation enabled but runs with this panel's defaults.
 *
 * <p>The panel is one card, titled "Empirical spectral library generation", with one left-aligned
 * label column: RT calibration, with the row of its calibration file indented under it, shown only
 * for the user-provided file; IM calibration and its file row likewise; the fragment annotation
 * tolerance.
 */
public class FragSpecLibPanel extends JPanelBase {

  private static final Logger log = LoggerFactory.getLogger(FragSpecLibPanel.class);
  private static final String PREFIX = "speclibgen.";

  private JCheckBox checkRun;
  private JPanel pContent;

  private UiCombo uiComboRtCal;
  private UiCombo uiComboImCal;
  private UiText uiTextRtCalFile;
  private UiText uiTextImCalFile;
  private UiSpinnerDouble uiSpinnerMaxDeltaPpm;

  // RT calibration combo options (index-aligned with the fragspeclib --rt-ref values).
  private static final String RT_AUTO = "Automatic selection of a run as reference RT";
  private static final String RT_MANUAL = "User provided RT calibration file";
  private static final String IM_AUTO = "Automatic selection of a run as reference IM";
  private static final String IM_MANUAL = "User provided IM calibration file";

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  /**
   * The run checkbox, which the Library Builder tab moves into its row of step checkboxes. It keeps
   * its name, {@code speclibgen.run-speclibgen}, wherever it sits.
   */
  public JCheckBox getCheckRun() {
    return checkRun;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return pContent;
  }

  @Override
  protected String getComponentNamePrefix() {
    return PREFIX;
  }

  /**
   * The run checkbox at the top, until the Library Builder tab moves it into its bar, which leaves the
   * card alone in the panel. The card sits inside {@link #pContent}, which the run checkbox enables, so
   * its title greys out with the settings.
   */
  @Override
  protected void init() {
    checkRun = new UiCheck("Empirical Library", null, false);
    checkRun.setName("run-speclibgen");
    checkRun.setToolTipText(SwingUtils.makeHtml("Generate a spectral library from experimental data.\n"
        + "The FragSpecLib engine builds it from the peptides identified at the FDR threshold\n"
        + "(psm.tsv and peptide.tsv).\n"
        + "Fragment ion types, the maximum fragment charge, and labile modification handling\n"
        + "(remainder and Y ions) follow the MSFragger search parameters."));

    final Card card = new Card("Empirical spectral library generation");
    card.add(createGroupOptions());
    pContent = new JPanel();
    pContent.setOpaque(false);
    FormLayouts.fill(pContent, card);
    FormLayouts.fill(this, checkRun, pContent);
  }

  /**
   * The card's rows, one label/control pair each: each calibration's combo box, across the row, with
   * the row of its calibration file and Browse indented under it, shown only for the user-provided
   * file ({@link #toggleFileVisibility}); the fragment annotation tolerance.
   */
  private FormGroup createGroupOptions() {
    // --- RT calibration ---
    uiComboRtCal = UiUtils.createUiCombo(Arrays.asList(RT_AUTO, "Biognosys_iRT", "ciRT", "Pierce_iRT", RT_MANUAL));
    FormEntry feRtCal = mu.feb("rt-cal", uiComboRtCal).label("RT calibration").tooltip(SwingUtils.makeHtml(
        "<b>Automatic selection of a run as reference RT</b> selects the run with the most identified peptides as a reference.\n"
            + "<b>Biognosys_iRT</b>, <b>ciRT</b>, and <b>Pierce_iRT</b> use the Biognosys iRT kit, common human peptides, and Pierce iRT kit for the alignment.\n"
            + "<b>ciRT</b> is overall the safest option for human samples.\n"
            + "Use <b>User provided RT calibration file</b> to supply your own iRT peptides (TSV with modified_peptide, precursor_charge, irt).")).create();

    uiTextRtCalFile = FieldWidth.set(UiUtils.uiTextBuilder().create(), FieldWidth.FILL);
    FormEntry feRtCalFile = mu.feb(uiTextRtCalFile).name("select-file.text").label("Calibration file").create();
    JLabel labelRtCalFile = feRtCalFile.label();
    Fragpipe.renameNoCache(labelRtCalFile, "select-file.label");
    final JButton btnRtCalFile = feRtCalFile.browseButton("Browse", "Select RT calibration file",
        this::createCalFileChooser,
        paths -> paths.stream().findFirst().ifPresent(path -> uiTextRtCalFile.setText(path.toString())));
    btnRtCalFile.setName("select-file.button." + Fragpipe.PROP_NOCACHE);

    // --- IM calibration ---
    uiComboImCal = UiUtils.createUiCombo(Arrays.asList(IM_AUTO, IM_MANUAL));
    FormEntry feImCal = mu.feb("im-cal", uiComboImCal).label("IM calibration").create();

    uiTextImCalFile = FieldWidth.set(UiUtils.uiTextBuilder().create(), FieldWidth.FILL);
    FormEntry feImCalFile = mu.feb(uiTextImCalFile).name("select-im-file.text").label("Calibration file").create();
    JLabel labelImCalFile = feImCalFile.label();
    Fragpipe.renameNoCache(labelImCalFile, "select-im-file.label");
    final JButton btnImCalFile = feImCalFile.browseButton("Browse", "Select IM calibration file",
        this::createCalFileChooser,
        paths -> paths.stream().findFirst().ifPresent(path -> uiTextImCalFile.setText(path.toString())));
    btnImCalFile.setName("select-im-file.button." + Fragpipe.PROP_NOCACHE);

    // --- Annotation tolerance ---
    uiSpinnerMaxDeltaPpm = UiUtils.spinnerDouble(15, 1, 30, 1).setCols(5).setFormat("#.##").create();
    FormEntry feMaxDeltaPpm = mu.feb("max_delta_ppm", uiSpinnerMaxDeltaPpm)
        .label("Fragment annotation tol (ppm)")
        .tooltip("Maximum delta mass (PPM) for annotation, hard-capped at 30. [default: 15]").create();

    // --- Layout: one label column; a file row, under its combo box, takes no room while hidden ---
    final FormGroup p = new FormGroup(1);
    p.row(feRtCal);
    p.indent(FormGroup.label(labelRtCalFile), uiTextRtCalFile, btnRtCalFile);
    p.row(feImCal);
    p.indent(FormGroup.label(labelImCalFile), uiTextImCalFile, btnImCalFile);
    p.row(feMaxDeltaPpm);

    // Show the RT/IM cal-file rows only when "User provided ..." is selected.
    uiComboRtCal.addItemListener(e -> toggleFileVisibility(p, "select-file.", RT_MANUAL.equals(e.getItem())));
    uiComboRtCal.setSelectedIndex(1);
    uiComboRtCal.setSelectedIndex(0);

    uiComboImCal.addItemListener(e -> toggleFileVisibility(p, "select-im-file.", IM_MANUAL.equals(e.getItem())));
    uiComboImCal.setSelectedIndex(1);
    uiComboImCal.setSelectedIndex(0);

    return p;
  }

  /**
   * Shows or hides the components of a calibration file's row, its label, field and Browse button, which
   * carry {@code marker} in their names, through {@link FormLayouts#setShown}, so that the card makes
   * room for the row or closes the gap it leaves.
   */
  private void toggleFileVisibility(JPanel p, String marker, boolean show) {
    final List<Component> row = new ArrayList<>();
    SwingUtils.traverse(p, false, c -> {
      String name = c.getName();
      if (name != null && name.contains(marker)) {
        row.add(c);
      }
    });
    for (Component c : row) {
      FormLayouts.setShown(c, show);
    }
  }

  private JFileChooser createCalFileChooser() {
    final FileNameExtensionFilter filter = new FileNameExtensionFilter("TSV files", "tsv", "txt");
    JFileChooser fc = FileChooserUtils.create("Calibration file", "Select", false, FcMode.FILES_ONLY, true, filter);
    fc.setFileFilter(filter);
    return fc;
  }

  @Override
  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  /** fragspeclib {@code --rt-ref} value: auto | biognosys | cirt | pierce | &lt;file path&gt;. */
  public String getRtRef() {
    switch (uiComboRtCal.getSelectedIndex()) {
      case 1: return "biognosys";
      case 2: return "cirt";
      case 3: return "pierce";
      case 4: return uiTextRtCalFile.getNonGhostText();
      case 0:
      default: return "auto";
    }
  }

  /** fragspeclib {@code --im-ref} value: auto | &lt;file path&gt;. */
  public String getImRef() {
    if (uiComboImCal.getSelectedIndex() == 1) {
      return uiTextImCalFile.getNonGhostText();
    }
    return "auto";
  }

  /** True if RT calibration is set to a user-provided file (last combo option). */
  public boolean isRtCalFile() {
    return uiComboRtCal.getSelectedIndex() == 4;
  }

  /** True if IM calibration is set to a user-provided file (last combo option). */
  public boolean isImCalFile() {
    return uiComboImCal.getSelectedIndex() == 1;
  }

  public double getMaxDeltaPpm() {
    return uiSpinnerMaxDeltaPpm.getActualValue();
  }
}
