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

package org.nesvilab.fragpipe.tools.diann;

import java.awt.Component;
import java.awt.ItemSelectable;
import java.util.ArrayList;
import java.util.List;
import javax.swing.JCheckBox;
import javax.swing.JPanel;
import org.nesvilab.fragpipe.tools.modtag.ModTagButton;
import org.nesvilab.fragpipe.tools.modtag.ModTagTool;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.HeaderGrid;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;

/**
 * FragReporter report generation: it reads the precursor report DIA-NN produced,
 * {@code dia-quant-output/report.tsv}, and rolls it up to gene / protein / peptide /
 * modified-peptide / site level. It is the Reports and Q-value filters groups at the bottom of
 * {@link DiannPanel}'s card.
 * <p>
 * DIA-NN only: FragDIA writes its own peptide, protein, gene and site reports and no
 * {@code report.tsv}, and its panel has a Reports group of its own, so this one is disabled while
 * FragDIA is the selected engine. The normalized-intensity option is locked off while DIA-NN
 * runs without its own cross-run normalization — see {@link #applyNormalizeConstraint()}.
 * <p>
 * The component names keep the {@code diann.} prefix of the panel these groups sit in: these
 * settings have persisted under {@code diann.mod-tag}, {@code diann.global-protein-qvalue}, and
 * so on in every shipped workflow, and renaming them would silently discard the values in every
 * saved workflow and every user's cached settings.
 * <p>
 * This panel has no run checkbox of its own — FragReporter is not an independent pipeline
 * step. DIA-NN drives it, and {@code DiaQuantification} keeps the panel's enablement tied to
 * whether that will happen via {@link #setWillRun(boolean)}.
 */
public class FragReporterPanel extends JPanelBase {

  /** See the class comment: the prefix of {@link DiannPanel}, kept for saved workflows. */
  private static final String PREFIX = "diann.";

  private JPanel pContent;
  /** The Reports group and the Q-value filters group beside it, which {@link DiannPanel} lines up with its own. */
  private FormGroup reports;
  private FormGroup qvalues;
  /**
   * Tracked explicitly rather than read back off Swing, because
   * {@code updateEnabledStatus} applies the change on a later event-queue pass.
   */
  private boolean willRun;
  /** DIA-NN's own "Normalize intensity across runs"; see {@link #setDiannNormalizes(boolean)}. */
  private boolean diannNormalizes = true;
  /**
   * The value the normalized-intensity box is held at, or null while the user's own value
   * stands; see {@link #applyNormalizeConstraint()}. While it is held, the user's own value is
   * kept in {@link #savedNormalizeIntensity}, and so is a value a workflow load sets. That value,
   * not the held one, is what a saved workflow keeps.
   */
  private Boolean heldNormalizeIntensity;
  private boolean savedNormalizeIntensity;

  private JCheckBox checkSkipQuant;
  private UiText uiTextModTag;
  private UiSpinnerDouble uiSpinnerSiteProb;
  private UiCheck uiCheckGeneLevel;
  private UiCheck uiCheckProteinLevel;
  private UiCheck uiCheckPeptideLevel;
  private UiCheck uiCheckModifiedPeptideLevel;
  private UiCheck uiCheckSiteLevel;
  private UiText uiTextFragReporterCmdOpts;
  private UiCheck uiCheckRecalculateQvalue;
  private UiCheck uiCheckNormalizeIntensity;
  private UiCheck uiCheckUseMaxLFQ;
  private UiSpinnerDouble uiSpinnerRunSpecificPrecursorQvalue;
  private UiSpinnerDouble uiSpinnerGlobalPrecursorQvalue;
  private UiSpinnerDouble uiSpinnerRunSpecificProteinQvalue;
  private UiSpinnerDouble uiSpinnerGlobalProteinQvalue;

  @Override
  protected ItemSelectable getRunCheckbox() {
    return null; // No run checkbox: the enabled DIA engine decides whether this runs.
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return null;
  }

  @Override
  protected String getComponentNamePrefix() {
    return PREFIX;
  }

  @Override
  protected void init() {
    pContent = createPanelContent();
    FormLayouts.fill(this, pContent);
  }

  /**
   * The Reports group, with the report levels, the intensities, the site settings and the
   * command-line options, beside the Q-value filters group, whose run-specific and global
   * thresholds make a grid.
   */
  private JPanel createPanelContent() {
    final Note note = new Note("Run FragReporter to generate additional reports from DIA-NN's precursor report.",
        "Run FragReporter to generate additional reports from DIA-NN's precursor report:");

    // Belongs to the reporting step rather than to DIA-NN's search options, so it lives here,
    // where it greys those options out and leaves this group live. The name keeps its original
    // `skip-quant` spelling so the shipped workflows' `diann.skip-quant` keeps loading.
    checkSkipQuant = new UiCheck("Skip quantification, run FragReporter only", null, false);
    checkSkipQuant.setName("skip-quant");
    checkSkipQuant.setToolTipText(SwingUtils.makeHtml(
        "Re-generate the reports from a DIA-NN precursor report that already exists in "
            + "<b>dia-quant-output</b>, without re-running the DIA-NN search and quantification.\n"
            + "FragDIA has its own \"Reuse existing precursor.parquet\" box beside its title."));

    // a mod tag such as STY:79.9663: a short text
    uiTextModTag = FieldWidth.set(UiUtils.uiTextBuilder().cols(40).create(), FieldWidth.SHORT);
    FormEntry feModTag = new FormEntry("mod-tag", "Mod tag", uiTextModTag, "<html>Modification tag for generating modification-specific reports <br/>\n"
        + "STY:79.9663 for phospho<br/>\n"
        + "K:114.0429 for ubiquitin");

    uiSpinnerSiteProb = UiUtils.spinnerDouble(0.75, 0, 1, 0.01).setCols(5).setFormat("#.###").create();
    FormEntry feSiteProb = mu.feb(uiSpinnerSiteProb).name("min-site-prob").label("Min site probability").tooltip("Site localization confidence threshold").create();

    uiCheckGeneLevel = UiUtils.createUiCheck("Gene", false);
    FormEntry feGeneLevel = new FormEntry("gene-level-report", "Gene", uiCheckGeneLevel,
        "Generate gene-level report");

    uiCheckProteinLevel = UiUtils.createUiCheck("Protein", false);
    FormEntry feProteinLevel = new FormEntry("protein-level-report", "Protein", uiCheckProteinLevel, "Generate protein-level report");

    uiCheckPeptideLevel = UiUtils.createUiCheck("Peptide", true);
    FormEntry fePeptideLevel = new FormEntry("peptide-level-report", "Peptide", uiCheckPeptideLevel, "Generate peptide-level report");

    uiCheckModifiedPeptideLevel = UiUtils.createUiCheck("Modified peptide", true);
    FormEntry feModifiedPeptideLevel = new FormEntry("modified-peptide-level-report", "Modified peptide", uiCheckModifiedPeptideLevel, "Generate modified peptide-level report");

    uiCheckSiteLevel = UiUtils.createUiCheck("Site", false);
    uiCheckSiteLevel.setEnabled(false);
    FormEntry feSiteLevel = new FormEntry("site-level-report", "Site", uiCheckSiteLevel, "Generate site-level report (multi-site and single-site)");

    // Relabelled on screen only: saved workflows' value still loads by `normalize-intensity`.
    uiCheckNormalizeIntensity = new UiCheck("Use normalized intensities across runs", null, true) {
      /**
       * Loading a workflow sets the box through here, before or after the settings that hold
       * it. While it is held, the loaded value is kept as the user's own and the box stays at
       * the held value. Caught here rather than by an item listener: loading the held value
       * itself changes nothing on screen and fires no event, and the value from before the load
       * would then come back when the hold clears.
       */
      @Override
      public void fromString(String s) {
        super.fromString(s);
        if (heldNormalizeIntensity != null) {
          savedNormalizeIntensity = isSelected();
          setSelected(heldNormalizeIntensity);
        }
      }

      /**
       * Saving a workflow, and the UI cache on exit, read the box through here. While it is held,
       * the user's own value is written rather than the held one. The hold is worked out again
       * from the other settings when the workflow is loaded, whereas a held value written here
       * would come back as the user's own once the hold clears: after a restart, re-enabling
       * DIA-NN's normalization would leave the box off.
       */
      @Override
      public String asString() {
        return Boolean.toString(
            heldNormalizeIntensity == null ? isSelected() : savedNormalizeIntensity);
      }
    };
    FormEntry feNormalizeIntensity = new FormEntry("normalize-intensity", "Use normalized intensities across runs", uiCheckNormalizeIntensity,
        "Use the normalized quantities (Precursor.Normalised, Ms1.Normalised) from the engine's "
            + "precursor report instead of the raw ones (Precursor.Quantity, Ms1.Area).\n"
            + "This option does not normalize anything itself: it only selects which quantities "
            + "FragReporter reads. The output file names carry \"Norm\" or \"None\" accordingly.\n"
            + "Off and locked when DIA-NN runs with its own cross-run normalization disabled: its "
            + "normalized quantities are then the same as the raw ones.");

    uiCheckUseMaxLFQ = UiUtils.createUiCheck("Use MaxLFQ", true);
    FormEntry feUseMaxLFQ = new FormEntry("use-maxlfq", "Use MaxLFQ", uiCheckUseMaxLFQ, "Use MaxLFQ");

    uiCheckRecalculateQvalue = UiUtils.createUiCheck("Re-calculate q-values (if the results have decoys)", false);
    FormEntry feRecalculateQvalue = new FormEntry("recalculate-qvalues", "Re-calculate q-values (if the results have decoys)", uiCheckRecalculateQvalue,
        "Recalculate Q-values using decoys from report.tsv. Only apply if the results have decoys.");

    uiSpinnerRunSpecificPrecursorQvalue = UiUtils.spinnerDouble(0.01, 0.001, 1.0, 0.01).setCols(5).setFormat("#.###").create();
    FormEntry feRunSpecificPrecursorQvalue = mu.feb(uiSpinnerRunSpecificPrecursorQvalue).name("run-specific-precursor-qvalue").label("Run-specific precursor").tooltip("Run-specific precursor: Q-value threshold for run-specific precursor filtering").create();

    uiSpinnerGlobalPrecursorQvalue = UiUtils.spinnerDouble(0.01, 0.001, 1.0, 0.01).setCols(5).setFormat("#.###").create();
    FormEntry feGlobalPrecursorQvalue = mu.feb(uiSpinnerGlobalPrecursorQvalue).name("global-precursor-qvalue").label("Global precursor").tooltip("Global precursor: Minimum global Q-value allowed for precursor filtration").create();

    uiSpinnerRunSpecificProteinQvalue = UiUtils.spinnerDouble(0.05, 0.001, 1.0, 0.01).setCols(5).setFormat("#.###").create();
    FormEntry feRunSpecificProteinQvalue = mu.feb(uiSpinnerRunSpecificProteinQvalue).name("run-specific-protein-qvalue").label("Run-specific protein").tooltip("Run-specific protein: Q-value threshold for run-specific protein filtering").create();

    uiSpinnerGlobalProteinQvalue = UiUtils.spinnerDouble(0.01, 0.001, 1.0, 0.01).setCols(5).setFormat("#.###").create();
    FormEntry feGlobalProteinQvalue = mu.feb(uiSpinnerGlobalProteinQvalue).name("global-protein-qvalue").label("Global protein").tooltip("Global protein: Minimum global protein group Q-value allowed for precursor filtration").create();

    uiTextFragReporterCmdOpts = FieldWidth.set(UiUtils.uiTextBuilder().cols(20).text("").create(), FieldWidth.FILL);
    FormEntry feFragReporterCmdOpts = new FormEntry("fragreporter-cmd-opts", "Cmd line opts", uiTextFragReporterCmdOpts, "--pr: Precursor report (DIA-NN report.tsv, or Skyline .csv file)\n" +
            "--exp-ann: The fragpipe-files.fp-manifest file\n" +
            "--out-dir: Output directory\n" +
            "--mod-tag: Modification tag, eg. STY:79.96633\n" +
            "--qvalue: Qvalue threshold for run-specific precursor filtering\n" +
            "--global-qvalue: Minimum global QValue allowed for precursor filtration (default: 1.0)\n" +
            "--global-pg-qvalue: Minimum global protein group (PG) QValue allowed for precursor filtration (default: 1.0)\n" +
            "--recalculate: Recalculate global Q-values and global PG Q-values using decoys from report.tsv: 0 = disabled, 1 = enabled (default: 0)\n" +
            "--min-site-prob: Minimum site probability allowed for PTM localization (default: 0.75)\n" +
            "--agg-method: Aggregation method (default: 'best'; alternative: 'sum')\n" +
            "--cross-run-norm: Use the cross-run normalized intensities of the report (Precursor.Normalised, Ms1.Normalised): 1 = enabled, 0 = disabled. FragPipe passes the value of \"Use normalized intensities across runs\"\n" +
            "--topN: Number of top precursors for aggregation (default: 3 for 'sum' aggregation)\n" +
            "--level: Specify the report level (options: gene, protein, peptide, modified-peptide, multi-site, single-site, or all; use semicolon to specify multiple levels, e.g., 'multi-site;single-site'; default is all)");

    reports = new FormGroup("Reports", 1);
    reports.span(note);
    reports.row(checkSkipQuant);
    reports.row(feGeneLevel.comp, feProteinLevel.comp, fePeptideLevel.comp, feModifiedPeptideLevel.comp,
        feSiteLevel.comp);
    for (Component c : List.of(feProteinLevel.comp, fePeptideLevel.comp, feModifiedPeptideLevel.comp,
        feSiteLevel.comp)) {
      reports.gapBefore(c, "para");
    }
    reports.row(feNormalizeIntensity.comp, feUseMaxLFQ.comp);
    reports.gapBefore(feUseMaxLFQ.comp, "para");
    // the mod tag editor's button right after the field it fills
    reports.row(feModTag, ModTagButton.forField(ModTagTool.FRAGREPORTER_DIANN, uiTextModTag));
    reports.row(feSiteProb);
    reports.row(feFragReporterCmdOpts);

    qvalues = new FormGroup("Q-value filters", 1);
    qvalues.row(feRecalculateQvalue.comp);
    qvalues.span(new HeaderGrid(new String[] {"", "Precursor", "Protein"},
        new Object[] {"Run-specific", feRunSpecificPrecursorQvalue.comp, feRunSpecificProteinQvalue.comp},
        new Object[] {"Global", feGlobalPrecursorQvalue.comp, feGlobalProteinQvalue.comp}), false);

    final JPanel p = FormLayouts.columns(reports, qvalues);

    checkSkipQuant.addItemListener(e -> applyNormalizeConstraint());

    updateEnabledStatus(p, true);
    return p;
  }

  /**
   * Enables the panel when DIA-NN will actually drive FragReporter. Called by
   * {@link org.nesvilab.fragpipe.tools.DiaQuantification} whenever "Run DIA
   * Analysis" or the engine choice changes.
   */
  public void setWillRun(boolean willRun) {
    this.willRun = willRun;
    // Ordered so the per-component override is in the map before the panel-wide walk reads it;
    // updateEnabledStatus records synchronously and applies on a later pass. And after the field
    // is set, which the normalize constraint reads.
    applyNormalizeConstraint();
    updateEnabledStatus(pContent, willRun);
  }

  /**
   * Called by {@link DiannPanel} when DIA-NN's own "Normalize
   * intensity across runs" box changes; see {@link #applyNormalizeConstraint()}.
   */
  public void setDiannNormalizes(boolean diannNormalizes) {
    this.diannNormalizes = diannNormalizes;
    applyNormalizeConstraint();
  }

  /**
   * Holds the normalized-intensity box, greyed out, at the value
   * {@link #forcedNormalizeIntensity} gives, and puts the user's own value back once nothing
   * forces it. Every input is re-read on every call — the DIA run checkbox and engine radios,
   * DIA-NN's normalization, "Skip quantification" — and the user's value is saved only when the
   * box goes from free to held and restored only when it goes from held to free, so the
   * constraint holds whatever order those inputs change in.
   * <p>
   * The UI half only: what FragReporter is given comes from
   * {@link #effectiveNormalizeIntensity}, which applies the same rule without relying on these
   * events having been delivered.
   */
  private void applyNormalizeConstraint() {
    final Boolean forced = forcedNormalizeIntensity(willRun, checkSkipQuant.isSelected(),
        diannNormalizes);
    final Boolean wasHeld = heldNormalizeIntensity;
    if (forced != null && wasHeld == null) {
      savedNormalizeIntensity = uiCheckNormalizeIntensity.isSelected();
    }
    heldNormalizeIntensity = forced;
    if (forced != null) {
      uiCheckNormalizeIntensity.setSelected(forced);
    } else if (wasHeld != null) {
      uiCheckNormalizeIntensity.setSelected(savedNormalizeIntensity);
    }
    updateEnabledStatus(uiCheckNormalizeIntensity, forced == null);
  }

  /**
   * The value the normalized-intensity option is forced to, or null when the user's own value
   * stands. The one rule that both the box's lock and {@link #effectiveNormalizeIntensity}
   * apply: off when DIA-NN runs with its own cross-run normalization disabled. DIA-NN's
   * normalized columns then hold the same values as the raw ones, so "on" would only name the
   * reports {@code Norm} while they hold raw values. Not with "Skip quantification": DIA-NN does
   * not run then, and the report being re-read may have been normalized.
   */
  private static Boolean forcedNormalizeIntensity(boolean isDiann, boolean isSkipQuant,
      boolean diannNormalizes) {
    if (isDiann && !isSkipQuant && !diannNormalizes) {
      return false;
    }
    return null;
  }

  /** The Reports group, at the left, for {@link DiannPanel} to line up its labels with the groups above it. */
  public FormGroup form() {
    return reports;
  }

  /** The Q-value filters group, at the right, for {@link DiannPanel} to line up with the plexDIA group above it. */
  public FormGroup qValueForm() {
    return qvalues;
  }

  /** The "Skip quantification" box, for wiring DIA-NN's option enablement to it. */
  public JCheckBox getCheckSkipQuant() {
    return checkSkipQuant;
  }

  /** True when only FragReporter should run, reusing an existing DIA-NN precursor report. */
  public boolean isSkipQuant() {
    return SwingUtils.isEnabledAndChecked(checkSkipQuant);
  }

  /**
   * FragReporter is not an independently runnable step — it is configured by DIA-NN, which drives
   * it — so this reports whether DIA-NN is doing so.
   */
  @Override
  public boolean isRun() {
    return willRun;
  }

  public String getModTag() {
    return uiTextModTag.getNonGhostText().trim();
  }

  public float getSiteProb() {
    return (float) uiSpinnerSiteProb.getActualValue();
  }

  public boolean isGeneLevelReport() {
    return uiCheckGeneLevel.isSelected();
  }

  public boolean isProteinLevelReport() {
    return uiCheckProteinLevel.isSelected();
  }

  public boolean isPeptideLevelReport() {
    return uiCheckPeptideLevel.isSelected();
  }

  public boolean isModifiedPeptideLevelReport() {
    return uiCheckModifiedPeptideLevel.isSelected();
  }

  public boolean isSiteLevelReport() {
    return uiCheckSiteLevel.isSelected();
  }

  /** The box as displayed; what FragReporter is given is {@link #effectiveNormalizeIntensity}. */
  public boolean isNormalizeIntensity() {
    return uiCheckNormalizeIntensity.isSelected();
  }

  /**
   * Whether FragReporter reads the normalized quantities: the user's own value under the rule
   * of {@link #forcedNormalizeIntensity}. Worked out from the arguments, which are what the
   * engines' own commands are built from, rather than read off the box, so that it does not
   * depend on the box's lock having seen every change. FragReporter and GlycoReporter's DIA mode
   * are both given this value.
   *
   * @param isDiannSource DIA-NN writes the precursor report
   * @param diannNormalizes what {@code DiannPanel.isDiannNormalizeIntensity()} reports, the
   *     value DIA-NN's {@code --no-norm} follows. It is also false while "Skip quantification"
   *     greys DIA-NN's options out, so this panel's skip box is read here and takes precedence.
   */
  public boolean effectiveNormalizeIntensity(boolean isDiannSource, boolean diannNormalizes) {
    final Boolean forced = forcedNormalizeIntensity(isDiannSource, isSkipQuant(), diannNormalizes);
    if (forced != null) {
      return forced;
    }
    // While the box is held it shows the forced value, and the user's own is kept aside.
    return heldNormalizeIntensity == null
        ? uiCheckNormalizeIntensity.isSelected() : savedNormalizeIntensity;
  }

  public boolean isUseMaxLFQ() {
    return uiCheckUseMaxLFQ.isSelected();
  }

  public boolean isRecalculateQvalue() {
    return uiCheckRecalculateQvalue.isSelected();
  }

  public float getRunSpecificPrecursorQvalue() {
    return (float) uiSpinnerRunSpecificPrecursorQvalue.getActualValue();
  }

  public float getGlobalPrecursorQvalue() {
    return (float) uiSpinnerGlobalPrecursorQvalue.getActualValue();
  }

  public float getRunSpecificProteinQvalue() {
    return (float) uiSpinnerRunSpecificProteinQvalue.getActualValue();
  }

  public float getGlobalProteinQvalue() {
    return (float) uiSpinnerGlobalProteinQvalue.getActualValue();
  }

  public String getFragReporterCmdOpts() {
    return uiTextFragReporterCmdOpts.getNonGhostText().trim();
  }

  public String getReportLevels() {
    List<String> levels = new ArrayList<>();
    if (uiCheckGeneLevel.isSelected()) {
      levels.add("gene");
    }
    if (uiCheckProteinLevel.isSelected()) {
      levels.add("protein");
    }
    if (uiCheckPeptideLevel.isSelected()) {
      levels.add("peptide");
    }
    if (uiCheckModifiedPeptideLevel.isSelected()) {
      levels.add("modified-peptide");
    }
    if (uiCheckSiteLevel.isSelected() && !getModTag().isEmpty()) {
      levels.add("multi-site");
      levels.add("single-site");
    }
    return levels.isEmpty() ? "all" : String.join(";", levels);
  }
}
