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

package org.nesvilab.fragpipe.tools.philosopher;

import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;

import com.formdev.flatlaf.FlatClientProperties;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherFilter.Method;
import org.nesvilab.fragpipe.dialogs.GroupFdrModsDialog;
import org.nesvilab.fragpipe.messages.MessageReportEnablement;
import org.nesvilab.fragpipe.tools.modtag.ModTagButton;
import org.nesvilab.fragpipe.tools.modtag.ModTagTool;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import org.nesvilab.utils.swing.UiUtils.UiTextBuilder;
import java.awt.Component;
import java.awt.ItemSelectable;
import java.awt.event.ItemEvent;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.List;
import java.util.stream.Stream;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JLabel;
import net.java.balloontip.BalloonTip;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class ReportPanel extends JPanelBase {
  private static final Logger log = LoggerFactory.getLogger(ReportPanel.class);
  private static final MigUtils mu = MigUtils.get();

  public static final String PREFIX = "phi-report.";

  /**
   * The starting value of the PSM, ion, peptide and protein FDR spinners, which a workflow without their keys loads
   * ({@code WorkflowDefaults.fillMissing}).
   */
  public static final double DEFAULT_FDR = 0.01;

  private final List<BalloonTip> balloonTips = new ArrayList<>();
  private JCheckBox checkRun;
  private FormGroup pOptions;
  private UiCombo uiComboMethod;
  private JLabel labelMethod;
  private UiCheck uiCheckPicked;
  private UiText uiTextFilter;
  private UiCombo uiComboGroupFdr;
  private JButton btnGroupFdrMods;
  /** The Common modifications of the modification group FDR, which Choose mods... sets: read-only. */
  private UiText uiTextGroupFdrMods;
  private UiSpinnerDouble uiSpinnerPsmFdr;
  private UiSpinnerDouble uiSpinnerIonFdr;
  private UiSpinnerDouble uiSpinnerPepFdr;
  private UiSpinnerDouble uiSpinnerProtFdr;
  private JLabel labelProtFdr;
  public UiCheck uiCheckPepSummary;
  public UiCheck uiCheckProtSummary;
  private UiCheck uiCheckPrintDecoys;
  private UiCheck uiCheckDontUseProtProphFile;
  private UiCheck uiCheckRemoveContaminants;

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  @Override
  protected Component getEnablementToggleComponent() {
    return pOptions;
  }

  @Override
  protected String getComponentNamePrefix() {
    return PREFIX;
  }

  /**
   * The FDR filter and report card: the run check box as its title, "FDR filter and report" (until now "Generate
   * reports", which its tooltip keeps), with step number 5, then what it enables ({@link #pOptions}): the method, the
   * FDR thresholds, the filter and the report options.
   */
  @Override
  protected void init() {
    createRunCheck();
    pOptions = createPanelOptions();

    final Card card = new Card(checkRun, 5);
    card.add(pOptions);
    FormLayouts.fill(this, card);
  }

  /** What the run check box enables: the method, the FDR thresholds, the filter and the report options. */
  public FormGroup form() {
    return pOptions;
  }

  @Override
  protected void initMore() {
    updateEnabledStatus(this, true);
    super.initMore();
    postReportEnablement();
  }

  /**
   * Tells the panels that follow whether psm.tsv is written ({@link MessageReportEnablement}).
   * {@link #isRun} changes with "FDR filter and report" and with the Validation tab, which greys this
   * panel out, so both the selection and the enabled state of the checkbox post it.
   */
  private void postReportEnablement() {
    final boolean isRun = isRun();
    final MessageReportEnablement m = Bus.getStickyEvent(MessageReportEnablement.class);
    if (m == null || m.isReportEnabled != isRun) {
      Bus.postSticky(new MessageReportEnablement(isRun));
    }
  }

  private FormGroup createPanelOptions() {
    final FormGroup p = new FormGroup(1);

    uiComboMethod = UiUtils.createUiCombo(Stream.of(Method.values()).map(m -> m.label).toArray(String[]::new));
    final FormEntry feMethod = mu.feb("filter-method", uiComboMethod).label("Method").tooltip(SwingUtils.makeHtml(
        "How philosopher filter applies the protein FDR to PSMs, peptide ions and peptides.\n"
            + Method.SEQUENTIAL.label + " (" + Method.SEQUENTIAL.flag + "): the PSMs that pass the PSM FDR and match a "
            + "protein that passes the protein FDR are filtered again at the PSM, ion and peptide FDR.\n"
            + Method.TWO_D.label + " (" + Method.TWO_D.flag + "): the PSMs of the proteins that pass the protein FDR, "
            + "and of their decoys, are filtered at the PSM, ion and peptide FDR. The protein FDR is fixed at "
            + CmdPhilosopherFilter.TWO_D_PROT_FDR + ".\n"
            + Method.SEQUENTIAL.label + " and greyed out while Group FDR is not None: the group FDR filters with the "
            + Method.SEQUENTIAL.label + " method only.\n"
            + "Greyed out while 'Do not use ProteinProphet file' is checked: without a protein list, neither is "
            + "passed.")).create();
    labelMethod = feMethod.label();

    uiCheckPicked = new UiCheck("Picked protein FDR", null, false);
    final FormEntry fePicked = new FormEntry("picked-fdr", "not-shown", uiCheckPicked, SwingUtils.makeHtml(
        "Picked protein FDR (" + CmdPhilosopherFilter.PICKED_FLAG + ") of philosopher filter and of the "
            + "multi-experiment report (philosopher abacus): of each target protein and its decoy, only the one "
            + "with the higher top peptide probability is kept before the protein FDR.\n"
            + "Greyed out while 'Do not use ProteinProphet file' is checked: without a protein list, it is not "
            + "passed."));

    uiSpinnerPsmFdr = fdrSpinner(DEFAULT_FDR);
    uiSpinnerIonFdr = fdrSpinner(DEFAULT_FDR);
    uiSpinnerPepFdr = fdrSpinner(DEFAULT_FDR);
    uiSpinnerProtFdr = fdrSpinner(DEFAULT_FDR);
    final FormEntry fePsmFdr = fdrEntry("psm-fdr", "PSM", "PSM FDR", "--psm", uiSpinnerPsmFdr, "");
    final FormEntry feIonFdr = fdrEntry("ion-fdr", "Ion", "Peptide ion FDR", "--ion", uiSpinnerIonFdr, "");
    final FormEntry fePepFdr = fdrEntry("pep-fdr", "Peptide", "Peptide FDR", "--pep", uiSpinnerPepFdr, "");
    final FormEntry feProtFdr = fdrEntry("prot-fdr", "Protein", "Protein FDR", "--prot", uiSpinnerProtFdr,
        "\nFixed at " + CmdPhilosopherFilter.TWO_D_PROT_FDR + " and greyed out while Method is "
            + Method.TWO_D.label + ".\n"
            + "Greyed out while 'Do not use ProteinProphet file' is checked. Not used when the filter gets no prot.xml "
            + "file, and so no protein list: when 'Protein inference (ProteinProphet)' runs with 'Do not use "
            + "ProteinProphet file' checked, or when it does not run and no prot.xml files of an earlier run are "
            + "used.");
    final JLabel labelPsmFdr = fePsmFdr.label();
    final JLabel labelIonFdr = feIonFdr.label();
    final JLabel labelPepFdr = fePepFdr.label();
    labelProtFdr = feProtFdr.label();
    final JLabel labelFdr = new JLabel("FDR");
    labelFdr.setToolTipText(SwingUtils.makeHtml("The FDR thresholds of philosopher filter, each a level's: PSM "
        + "(--psm), peptide ion (--ion), peptide (--pep) and protein (--prot).\n1 turns a level's filter off."));

    uiComboGroupFdr = UiUtils.createUiCombo(GroupFdr.Mode.labels());
    final FormEntry feGroupFdr = mu.feb(GroupFdr.NAME, uiComboGroupFdr).label("Group FDR")
        .tooltip(SwingUtils.makeHtml("The group FDR of philosopher filter (--group): the PSM, peptide ion and "
            + "peptide FDR estimated separately for each group of PSMs, the groups then put together.\n"
            + "- Number of enzymatic termini (ntt): the PSMs grouped by how many of their peptide's termini the enzyme "
            + "cuts, 0, 1 or 2, as the pepXML's num_tol_term says.\n"
            + "- Protein evidence from FASTA file (pe): the PSMs grouped by the lowest protein evidence (PE=) in the "
            + "FASTA headers of their peptide's protein and alternative proteins; the PSMs with no PE= are one group. "
            + "Keep Report alternative proteins checked on the MSFragger tab, or only one protein of each peptide "
            + "counts.\n"
            + "- Modifications (mods): unmodified PSMs, PSMs with Common modifications only, and PSMs with any Rare "
            + "modification, the variable modifications and mass offsets of the MSFragger tab split between Common and "
            + "Rare with Choose mods.... Fixed modifications do not count.\n"
            + "None estimates one FDR for all the PSMs.\n"
            + "The group FDR filters with the " + Method.SEQUENTIAL.label + " method only: any mode but None sets "
            + "Method to " + Method.SEQUENTIAL.label + " and greys it out.\n"
            + "Philosopher finds the groups itself. --group and --mods typed in Cmd line opts are ignored while it "
            + "is not None."))
        .create();
    uiTextGroupFdrMods = FieldWidth.set(new UiTextBuilder().cols(5).create(), FieldWidth.FILL);
    uiTextGroupFdrMods.setEditable(false);
    uiTextGroupFdrMods.putClientProperty(FlatClientProperties.PLACEHOLDER_TEXT, "none: every modification is Rare");
    final FormEntry feGroupFdrMods = new FormEntry(GroupFdr.NAME_COMMON_MODS, "not-shown", uiTextGroupFdrMods,
        SwingUtils.makeHtml("The Common modifications of the modification group FDR, as philosopher filter reads them "
            + "(--mods): residue:mass, n and c for the peptide N- and C-terminus, the mass to 4 decimals, e.g. "
            + "M:15.9949,n:42.0106.\nEvery other variable modification is Rare. Set them with Choose mods....\n"
            + "Used only when Group FDR is Modifications."));
    btnGroupFdrMods = new JButton(ModTagButton.TEXT);
    btnGroupFdrMods.setToolTipText(SwingUtils.makeHtml("Split the MSFragger tab's variable modifications and mass "
        + "offsets between Common and Rare for the modification group FDR.\nShown when Group FDR is Modifications."));
    btnGroupFdrMods.addActionListener(e -> chooseGroupFdrMods());

    uiTextFilter = FieldWidth.set(new UiTextBuilder().cols(5).text("").create(),
        FieldWidth.FILL);
    FormEntry feFilter = new FormEntry("filter", "Cmd line opts", uiTextFilter,
        "<html>A custom algorithm for MS/MS data filtering and multi-level false discovery rate estimation.<br/>\n"
            + "See: https://github.com/Nesvilab/philosopher/wiki/Filter<br/><br/>\n" +
            "The Method row above sets --sequential or --2d and --picked, and the FDR row the PSM, peptide ion,<br/>\n" +
            "peptide and protein FDR thresholds: --sequential, --2d, --picked, --psm, --ion, --pep and --prot<br/>\n" +
            "typed here are ignored.<br/>\n" +
            "The Group FDR row sets the group FDR: --group and --mods typed here are ignored while it is not None.<br/>\n" +
            // CmdPhilosopherFilter.configure adds these, and flags() takes --razor out of the text
            "FragPipe passes --pepxml, --protxml, --tag (the decoy tag) and, with the prot.xml, --razor itself.<br/><br/>\n" +
            "philosopher filter [flags]<br>\n" +
            "Flags:<br/>\n" +
            "<ul>\n" +
            "<li>--inference        fast protein inference, compatible with the 2D and sequential filters</li>\n" +
            "<li>--mapmods          map modifications acquired by an open search</li>\n" +
            "<li>--minPepLen int    minimum peptide length for protein probability assignment (default 7)</li>\n" +
            "<li>--models           print model distribution</li>\n" +
            "<li>--pepProb float    top peptide probability threshold for the FDR filtering (default 0.7)</li>\n" +
            "<li>--protProb float   protein probability threshold for the FDR filtering (not used with the razor algorithm) (default 0.5)</li>\n" +
            "<li>--weight float     threshold for defining peptide uniqueness (default 1)</li>\n" +
            "</ul>");


    uiCheckPepSummary = new UiCheck("Generate peptide-level summary", null, false);
    FormEntry feCheckPepSummary = new FormEntry("pep-level-summary", "not-shown", uiCheckPepSummary, "<html>Let Philosopher generate combined_peptide.tsv file.<br><b>Uncheck</b> it if analyzing large dataset because Philosopher needs lots of memory to run.<br>It is <b>disabled</b> if IonQuant is enabled because IonQuant will generate the same file.");

    uiCheckProtSummary = new UiCheck("Generate protein-level summary", null, true);
    FormEntry feCheckProtSummary = new FormEntry("prot-level-summary", "not-shown", uiCheckProtSummary, "<html>Let Philosopher generate combined_protein.tsv file.<br><b>Uncheck</b> it if analyzing large dataset because Philosopher needs lots of memory to run.<br>It is <b>disabled</b> if IonQuant is enabled because IonQuant will generate the same file.");

    uiCheckRemoveContaminants = new UiCheck("Remove contaminants", null, false);
    FormEntry feCheckRemoveContaminants = new FormEntry("remove-contaminants", "not-shown", uiCheckRemoveContaminants, "<html>Remove contaminant proteins from the tsv files.");

    uiCheckPrintDecoys = new UiCheck("Print decoys", null, false);
    FormEntry feCheckPrintDecoys = new FormEntry("print-decoys", "not-shown",
        uiCheckPrintDecoys,
        "<html>Option to show decoy entries in report tables.");

    uiCheckDontUseProtProphFile = new UiCheck("Do not use ProteinProphet file", null, false);
    FormEntry feCheckDontUseProtProphFile = new FormEntry(
        "dont-use-prot-proph-file", "not-shown", uiCheckDontUseProtProphFile,
        "<html>Only to be used in rare cases.<br/>\n" +
            "Consider unchecking 'Protein inference (ProteinProphet)' above instead of using this checkbox.");

    // the method and the picked protein FDR, which say how the protein FDR applies, above the thresholds
    p.row(FormGroup.label(labelMethod), uiComboMethod, fePicked.comp);
    p.gapBefore(fePicked.comp, "para");
    // the four thresholds in Philosopher's order, each after its own label, 16 px after the one before
    p.row(FormGroup.label(labelFdr), labelPsmFdr, uiSpinnerPsmFdr, labelIonFdr, uiSpinnerIonFdr, labelPepFdr,
        uiSpinnerPepFdr, labelProtFdr, uiSpinnerProtFdr);
    p.gapBefore(labelIonFdr, "para").gapBefore(labelPepFdr, "para").gapBefore(labelProtFdr, "para");
    // the mode, then the button that sets the Common modifications and the field that shows them
    p.row(feGroupFdr, btnGroupFdrMods, feGroupFdrMods.comp);
    p.row(feFilter);
    // the check boxes in a grid of three columns, in today's order
    p.span(FormLayouts.grid(3, feCheckDontUseProtProphFile.comp, feCheckRemoveContaminants.comp,
        feCheckPrintDecoys.comp, feCheckPepSummary.comp, feCheckProtSummary.comp), false);

    uiCheckDontUseProtProphFile.addItemListener(e -> updateProtFdrEnablement());
    uiComboMethod.addItemListener(e -> {
      if (e.getStateChange() == ItemEvent.SELECTED) {
        fixTwoDProtFdr();
        updateProtFdrEnablement();
      }
    });
    // No listener on the protein FDR: loading sets it and the method in no set order, so one would set a Sequential
    // workflow's to 0.01 while the panel still shows 2D. Settings whose method is 2D load with 0.01 instead
    // (PhilosopherFilterSettings.fixTwoDProtFdr), and the greyed-out box takes nothing else.
    updateProtFdrEnablement();
    // No listener on the method takes it back from 2D while a group FDR is chosen: loading sets the method and the group
    // FDR in no set order, so one would turn a workflow's 2D Sequential while the panel still shows its group FDR.
    // Settings with both load as Sequential instead (PhilosopherFilterSettings.fixGroupFdrMethod).
    uiComboGroupFdr.addItemListener(e -> {
      if (e.getStateChange() == ItemEvent.SELECTED) {
        sequentialForGroupFdr();
      }
      updateGroupFdrModsShown();
      updateProtFdrEnablement();
    });
    updateGroupFdrModsShown();
    return p;
  }

  /**
   * While Group FDR is not None, sets the method to Sequential, if it is not: the group FDR filters with the Sequential
   * method only. Setting it from 2D leaves the protein FDR at the 2D method's {@link CmdPhilosopherFilter#TWO_D_PROT_FDR},
   * as going back to Sequential by hand does.
   */
  private void sequentialForGroupFdr() {
    if (getGroupFdr().mode() != GroupFdr.Mode.NONE && getMethod() != Method.SEQUENTIAL) {
      setMethod(Method.SEQUENTIAL);
    }
  }

  /** While the method is 2D, sets the protein FDR to {@link CmdPhilosopherFilter#TWO_D_PROT_FDR}, if it is not. */
  private void fixTwoDProtFdr() {
    if (getMethod() == Method.TWO_D && asSaved(uiSpinnerProtFdr) != CmdPhilosopherFilter.TWO_D_PROT_FDR) {
      uiSpinnerProtFdr.setValue(CmdPhilosopherFilter.TWO_D_PROT_FDR);
    }
  }

  /**
   * Shows Choose mods... and the Common modifications only while Group FDR is Modifications: the other modes use no
   * modifications. Hidden, the field takes no room and still saves and loads its value.
   */
  private void updateGroupFdrModsShown() {
    final boolean mods = getGroupFdr().mode() == GroupFdr.Mode.MODIFICATIONS;
    FormLayouts.setShown(btnGroupFdrMods, mods);
    FormLayouts.setShown(uiTextGroupFdrMods, mods);
  }

  /**
   * Opens the Common and Rare editor ({@link GroupFdrModsDialog}) with the MSFragger tab's modifications as they are
   * now and the Common ones the field holds, and puts the ones OK gives in the field.
   */
  private void chooseGroupFdrMods() {
    final String value = uiTextGroupFdrMods.getNonGhostText().trim();
    final String result = GroupFdrModsDialog.edit(btnGroupFdrMods,
        ModTagButton.fromMsfraggerTab(ModTagTool.PHILOSOPHER_GROUP_FDR), value);
    if (result != null && !result.equals(value)) {
      uiTextGroupFdrMods.setText(result);
      uiTextGroupFdrMods.setCaretPosition(0);
    }
  }

  /**
   * A spinner of an FDR threshold, starting at {@code initVal}: 0.001 to 1, where 1 turns the level's filter off. It is
   * 5 digits wide, the room its longest value, 0.001, needs, not a number field's 7, so that the four fit the card.
   */
  private static UiSpinnerDouble fdrSpinner(double initVal) {
    return FieldWidth.setChars(UiUtils.spinnerDouble(initVal, 0.001, 1.0, 0.01).setCols(5).setFormat("#.###")
        .create(), 5);
  }

  /**
   * Names the spinner of an FDR threshold, {@code name}, labelled {@code label}. Its tooltip starts with the
   * threshold's full name, {@code fullName}, and Philosopher's {@code flag}, and names the spinner's starting value;
   * {@code more} follows.
   */
  private static FormEntry fdrEntry(String name, String label, String fullName, String flag,
      UiSpinnerDouble spinner, String more) {
    return mu.feb(name, spinner).label(label).tooltip(SwingUtils.makeHtml(fullName + " (" + flag
        + ") of philosopher filter.\n" + PROGRAM_TITLE + "'s default is " + spinner.asString()
        + "; 1 turns the filter off." + more)).create();
  }

  /**
   * Greys out the method, the picked protein FDR, the protein FDR and their labels while "Do not use ProteinProphet
   * file" is checked: philosopher filter then gets no prot.xml, no method, no {@code --picked} and no {@code --prot}
   * ({@link CmdPhilosopherFilter#flags}) when ProteinProphet runs, and philosopher abacus no {@code --picked}. When it
   * does not run, FragPipe decides at run time whether the prot.xml files of an earlier run are used, whatever the check
   * box says, so philosopher filter may still get them then. The method is greyed out while Group FDR is not None too,
   * as it is then Sequential ({@link #sequentialForGroupFdr}). The protein FDR is greyed out while the method is 2D too,
   * as it is fixed at {@link CmdPhilosopherFilter#TWO_D_PROT_FDR} ({@link #fixTwoDProtFdr}).
   */
  private void updateProtFdrEnablement() {
    final boolean protxml = !uiCheckDontUseProtProphFile.isSelected();
    final boolean methodFree = protxml && getGroupFdr().mode() == GroupFdr.Mode.NONE;
    updateEnabledStatus(labelMethod, methodFree);
    updateEnabledStatus(uiComboMethod, methodFree);
    updateEnabledStatus(uiCheckPicked, protxml);
    final boolean protFdr = protxml && getMethod() != Method.TWO_D;
    updateEnabledStatus(labelProtFdr, protFdr);
    updateEnabledStatus(uiSpinnerProtFdr, protFdr);
  }

  private void createRunCheck() {
    checkRun = new UiCheck("FDR filter and report", null, true);
    checkRun.setToolTipText("Generate reports");
    checkRun.setName("run-report");
    checkRun.addActionListener(e -> {
      final boolean isSelected = checkRun.isSelected();
      enablementMapping.put(pOptions, isSelected);
      updateEnabledStatus(pOptions, isSelected);
    });
    checkRun.addItemListener(e -> postReportEnablement());
    checkRun.addPropertyChangeListener("enabled", e -> postReportEnablement());
  }

  @Override
  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  public boolean isPepSummary() {
    return uiCheckPepSummary.isSelected();
  }

  public boolean isProtSummary() {
    return uiCheckProtSummary.isSelected();
  }

  public boolean isNoProtXml() {
    return uiCheckDontUseProtProphFile.isSelected();
  }

  public String getFilterCmdText() {
    return uiTextFilter.getNonGhostText();
  }

  /** The Group FDR row: the mode, and the Common modifications the field holds. */
  public GroupFdr.Setting getGroupFdr() {
    return new GroupFdr.Setting(GroupFdr.Mode.ofLabel(String.valueOf(uiComboGroupFdr.getSelectedItem())),
        uiTextGroupFdrMods.getNonGhostText());
  }

  /** The method of the Method row. */
  public Method getMethod() {
    final Method method = Method.ofLabel(uiComboMethod.asString());
    return method == null ? Method.SEQUENTIAL : method;
  }

  /** Sets the Method row to {@code method}; choosing 2D sets the protein FDR to its 0.01 ({@link #fixTwoDProtFdr}). */
  public void setMethod(Method method) {
    uiComboMethod.setSelectedItem(method.label);
  }

  /** Whether the picked protein FDR of the Method row is checked. */
  public boolean isPickedFdr() {
    return uiCheckPicked.isSelected();
  }

  /** The PSM, peptide ion, peptide and protein FDR thresholds of the FDR row, as the panel shows and saves them. */
  public CmdPhilosopherFilter.Thresholds getFdrThresholds() {
    return new CmdPhilosopherFilter.Thresholds(asSaved(uiSpinnerPsmFdr), asSaved(uiSpinnerIonFdr),
        asSaved(uiSpinnerPepFdr), asSaved(uiSpinnerProtFdr));
  }

  /**
   * A threshold as the workflow saves it and the panel shows it: rounded, half-even as {@code DecimalFormat} rounds,
   * to the 3 decimals of the spinner's format. The model itself can hold more: a typed 0.0015, or the
   * 0.060000000000000005 that stepping up from 0.05 leaves. Sent as is, philosopher would filter at a threshold the
   * panel never showed and a saved workflow does not hold ({@code FragDiaPanel.asSaved} rounds for the same reason).
   */
  private static double asSaved(UiSpinnerDouble spinner) {
    return BigDecimal.valueOf(spinner.getActualValue()).setScale(3, RoundingMode.HALF_EVEN).doubleValue();
  }

  /** Sets the PSM, peptide ion, peptide and protein FDR thresholds of the FDR row. */
  public void setFdrThresholds(CmdPhilosopherFilter.Thresholds thresholds) {
    uiSpinnerPsmFdr.setValue(thresholds.psm());
    uiSpinnerIonFdr.setValue(thresholds.ion());
    uiSpinnerPepFdr.setValue(thresholds.pep());
    uiSpinnerProtFdr.setValue(thresholds.prot());
  }

  public void setNoProtXml(boolean noProtXml) {
    uiCheckDontUseProtProphFile.setSelected(noProtXml);
  }

  /** Calls {@code onChange} on every change of the FDR row, of the method or of "Do not use ProteinProphet file". */
  public void addFdrSettingsListener(Runnable onChange) {
    for (UiSpinnerDouble spinner : List.of(uiSpinnerPsmFdr, uiSpinnerIonFdr, uiSpinnerPepFdr, uiSpinnerProtFdr)) {
      spinner.addChangeListener(e -> onChange.run());
    }
    uiComboMethod.addItemListener(e -> onChange.run());
    uiCheckDontUseProtProphFile.addItemListener(e -> onChange.run());
  }

  public void setPrintDecoys(boolean printDecoys) {
    uiCheckPrintDecoys.setSelected(printDecoys);
  }

  public boolean isPrintDecoys() {
    return uiCheckPrintDecoys.isSelected();
  }

  public boolean isRemoveContaminants() {
    return uiCheckRemoveContaminants.isSelected();
  }

  private void clearBalloonTips() {
    for (BalloonTip balloonTip : balloonTips) {
      if (balloonTip != null) {
        try {
          balloonTip.closeBalloon();
        } catch (Exception ignore) {
        }
      }
    }
    balloonTips.clear();
  }

}
