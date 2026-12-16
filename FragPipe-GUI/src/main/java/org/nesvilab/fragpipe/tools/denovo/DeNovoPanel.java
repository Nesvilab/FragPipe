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

package org.nesvilab.fragpipe.tools.denovo;

import net.miginfocom.layout.AC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.cmd.CmdBase;
import org.nesvilab.fragpipe.cmd.CmdDeNovo.Source;
import org.nesvilab.fragpipe.messages.MessageReportEnablement;
import org.nesvilab.fragpipe.messages.NoteConfigFragNovo;
import org.nesvilab.fragpipe.tools.EngineGate;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.*;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;

import javax.swing.*;
import javax.swing.event.DocumentEvent;
import javax.swing.event.DocumentListener;
import javax.swing.filechooser.FileNameExtensionFilter;
import java.awt.*;
import java.awt.event.HierarchyEvent;
import java.nio.file.Path;
import java.text.DecimalFormat;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.stream.Stream;


/**
 * The FragNovo de novo sequencing tab. FragNovo runs on this computer with the bundled binary, or on
 * a FragNovo server, which needs a credential file. Both run every source: the built-in model, LoRA
 * fine-tuning with or without prediction, and existing LoRA weights.
 *
 * <p>The predictions can be merged into each experiment's psm.tsv ({@link #isMergePsm}). That
 * follows a control on another tab, the Validation tab's "FDR filter and report", which the report panel
 * reports on the bus ({@link MessageReportEnablement}).
 *
 * <p>An edition without remote services (FragPipePlus, {@link Edition#allowsRemoteServices()}) runs
 * locally only. The execution mode, the credential file and the prediction timeout are hidden. A
 * credential file that a workflow file or the UI cache loads is an explicit request for the server
 * ({@link #remoteRequests}), and {@link #getCredentialPath} drops it in that edition.
 */
public class DeNovoPanel extends JPanelBase {

  static final String PREFIX = "fragnovo.";
  /** Workflow key (under {@link #PREFIX}) of the setting that asks for the server outright. */
  static final String KEY_CREDENTIAL = "credential";
  /** Workflow keys of the other controls; without a server the execution mode and the timeout are hidden. */
  static final String KEY_FINE_TUNING = "source-fine-tuning";
  static final String KEY_FINE_TUNING_ONLY = "source-fine-tuning-only";
  static final String KEY_LORA_WEIGHTS = "source-lora-weights";
  static final String KEY_EXEC_REMOTE = "exec-remote";
  static final String KEY_EXEC_LOCAL = "exec-local";
  static final String KEY_BUILT_IN_MODEL = "source-built-in";
  static final String KEY_LORA_WEIGHTS_PATH = "lora-weights-path";
  static final String KEY_NEW_TOKENS = "new-tokens";
  static final String KEY_TIMEOUT = "timeout";
  static final String KEY_MERGE_PSM = "merge-psm";
  /** How long each prediction job may run on the server unless the tab says otherwise. */
  static final int DEFAULT_TIMEOUT_SECONDS = 3600;
  /**
   * The longest prediction timeout the tab takes, 24 h, and the one a fine-tuning job on the server
   * always gets, since fine-tuning on this computer has no time limit.
   */
  public static final int MAX_TIMEOUT_SECONDS = 86400;

  private JCheckBox checkRun;
  private JPanel pContent;
  /** The credential file and the server note, then the documentation note: the top of {@link #pBody}. */
  private JPanel pTop;
  /** The credential file and the server note, hidden with each of them without a server. */
  private FormGroup pServer;
  /**
   * The tab but its run checkbox and where it runs: what greys out when FragNovo cannot be used and
   * the run is local.
   */
  private JPanel pBody;
  private EngineGate gate;
  /** Why FragNovo cannot be used here ({@link NoteConfigFragNovo#problem()}), or null when it can. */
  private volatile String fragNovoProblem;
  private JLabel labelRunOn;
  private JPanel panelPrediction;
  private UiText uiTextCredential;
  private UiRadio radioBuiltInModel;
  private UiRadio radioFineTuning;
  private UiRadio radioFineTuningOnly;
  private UiRadio radioLoraWeights;
  private UiSpinnerInt uiSpinnerPrecursorMassTol;
  private UiSpinnerInt uiSpinnerIsotopeErrorMin;
  private UiSpinnerInt uiSpinnerIsotopeErrorMax;
  private UiCheck uiCheckUseIrt;
  private UiText uiTextNewTokens;
  private UiText uiTextCalFilePath;
  private FormEntry feCalFile;
  /** Kept because {@link FormEntry#label()} builds a new label each call; these are the ones shown. */
  private JLabel labelCalFile;
  private JLabel labelCredential;
  private JLabel labelTimeout;
  private JLabel labelNewTokens;
  private JLabel labelLoraWeights;
  private JButton jButtonCalFile;
  private UiSpinnerInt uiSpinnerTimeout;
  private UiSpinnerDouble uiSpinnerScoreThreshold;
  private UiCheck uiCheckMergePsm;
  /** What the last {@link MessageReportEnablement} said; until one arrives, the report runs, as by default. */
  private volatile boolean isReportRun = true;
  private UiText uiTextLoraWeightsPath;
  private FormEntry feLoraWeights;
  private JButton jButtonLoraWeights;
  private UiCombo uiComboModel;
  private FormEntry feModel;
  private UiRadio radioExecRemote;
  private UiRadio radioExecLocal;
  private FormEntry feCredential;
  private JButton jButtonCredential;
  /** Who may use the server: greyed out in local mode, as the credential file is. */
  private Note availabilityNote;
  private FormEntry fePrecursorMassTol;
  private FormEntry feTimeout;
  private FormEntry feNewTokens;

  private static final String[] MODEL_OPTIONS = {
      "DDA",
      "DIA",
      "diaPASEF",
      "Nonspecific_DDA",
      "Nonspecific_ddaPASEF",
      "Nonspecific_diaPASEF"
  };

  /** The run check box, the title of the tab's card. */
  static final String RUN_LABEL = "De novo sequencing (FragNovo)";
  /** The run check box's text before it titled the card, the first line of its tooltip. */
  static final String RUN_LABEL_BEFORE = "Run FragNovo de novo sequencing";
  /** The FragNovo tutorial the documentation note links to. */
  private static final String DOCUMENTATION_URL = "https://fragpipe.nesvilab.org/docs/tutorial_denovo.html";

  private static final String LOCAL_EXEC_TOOLTIP =
      "<html>Run de novo sequencing on this computer's CPU with the FragNovo binary and models in tools/engines/fragnovo.<br>"
          + "No internet connection or credential is required.</html>";

  /** The edition the tab is built for: {@link Edition#CURRENT}, unless a test names another. */
  private final Edition edition;

  public DeNovoPanel() {
    this(Edition.CURRENT);
  }

  /**
   * The tab as {@code edition} shows and runs it. JPanelBase's constructor calls {@link #init()} and
   * {@link #initMore()} before this one has set the edition, so both return at once from there and
   * run here instead.
   */
  DeNovoPanel(Edition edition) {
    this.edition = Objects.requireNonNull(edition, "edition must not be null");
    init();
    initMore();
  }

  @Override
  protected void initMore() {
    if (edition == null) {
      return; // called by JPanelBase's constructor; see DeNovoPanel(Edition)
    }
    super.initMore();

    DocumentListener textFieldListener = new DocumentListener() {
      @Override
      public void insertUpdate(DocumentEvent e) {
        updateContentPanelEnablement();
      }

      @Override
      public void removeUpdate(DocumentEvent e) {
        updateContentPanelEnablement();
      }

      @Override
      public void changedUpdate(DocumentEvent e) {
        updateContentPanelEnablement();
      }
    };

    uiTextCredential.getDocument().addDocumentListener(textFieldListener);

    checkRun.addItemListener(e -> updateContentPanelEnablement());

    uiCheckUseIrt.addItemListener(e -> updateCalFileEnablement());

    radioBuiltInModel.addItemListener(e -> updateModeEnablement());
    radioFineTuning.addItemListener(e -> updateModeEnablement());
    radioFineTuningOnly.addItemListener(e -> updateModeEnablement());
    radioLoraWeights.addItemListener(e -> updateModeEnablement());
    // the radios share a group, so this one changes whenever the source does
    radioFineTuningOnly.addItemListener(e -> updateMergePsmEnablement());

    radioExecRemote.addItemListener(e -> updateExecModeEnablement());
    radioExecLocal.addItemListener(e -> updateExecModeEnablement());
    // the radios share a group, so this one changes whenever the execution mode does
    radioExecLocal.addItemListener(e -> updateGate());

    updateLocalExecAvailability();
    // Re-check whenever the tab is shown, so model files installed while FragPipe is open are picked up.
    addHierarchyListener(e -> {
      if ((e.getChangeFlags() & HierarchyEvent.SHOWING_CHANGED) != 0 && isShowing()) {
        updateLocalExecAvailability();
      }
    });
    updateContentPanelEnablement();
    updateCalFileEnablement();
    updateModeEnablement();
    updateExecModeEnablement();
    updateMergePsmEnablement();
  }

  /**
   * Local mode needs the FragNovo binary and at least one model in tools/engines/fragnovo, and a FragNovo
   * the Config tab found usable here ({@link NoteConfigFragNovo#problem()}). Without them the Local radio
   * is greyed out, so the gap shows here rather than as an error after Run. It stays selected where it
   * is the default or a workflow or cached session selected it, and the run then stops naming the
   * missing files or the problem. Without remote services the radio is hidden and every run is local,
   * so that stop is where the gap shows.
   */
  private void updateLocalExecAvailability() {
    final boolean installed = FragNovoLocal.isLocalExecutionAvailable();
    final String problem = fragNovoProblem;
    updateEnabledStatus(radioExecLocal, installed && problem == null);
    radioExecLocal.setToolTipText(!installed
        ? "<html>Unavailable: the FragNovo binary or models are not installed in<br>"
            + FragNovoLocal.getModelsDir().getParent() + "</html>"
        : problem != null ? EngineGate.unavailableTooltip(problem) : LOCAL_EXEC_TOOLTIP);
  }

  private void updateContentPanelEnablement() {
    boolean checkRunSelected = checkRun.isSelected();

    if (pContent != null) {
      updateEnabledStatus(pContent, checkRunSelected);
    }
  }

  /** The calibration file is read only when "Use RT" is on; that holds in both execution modes. */
  private void updateCalFileEnablement() {
    boolean enabled = uiCheckUseIrt.isSelected();
    updateEnabledStatus(labelCalFile, enabled);
    updateEnabledStatus(feCalFile.comp, enabled);
    updateEnabledStatus(jButtonCalFile, enabled);
  }

  /** The credential file and the prediction timeout apply to remote execution only, everything else to both modes. */
  private void updateExecModeEnablement() {
    boolean local = isLocalMode();

    // Server-only inputs (greyed in local mode).
    updateEnabledStatus(labelCredential, !local);
    updateEnabledStatus(feCredential.comp, !local);
    updateEnabledStatus(jButtonCredential, !local);
    updateEnabledStatus(availabilityNote, !local);
    updateEnabledStatus(labelTimeout, !local);
    updateEnabledStatus(feTimeout.comp, !local);
  }

  /** The extra tokens follow fine-tuning and the weights file follows "Use existing LoRA weights". */
  private void updateModeEnablement() {
    boolean fineTunes = radioFineTuning.isSelected() || radioFineTuningOnly.isSelected();
    updateEnabledStatus(labelNewTokens, fineTunes);
    updateEnabledStatus(feNewTokens.comp, fineTunes);

    boolean lora = radioLoraWeights.isSelected();
    updateEnabledStatus(labelLoraWeights, lora);
    updateEnabledStatus(feLoraWeights.comp, lora);
    updateEnabledStatus(jButtonLoraWeights, lora);
  }

  /**
   * The merge needs predictions, which "Run LoRA fine-tuning only" makes none of, and a psm.tsv
   * written in this run, by Philosopher's report on the Validation tab. The run checks both again
   * ({@code CmdDeNovoMerge.runs}), since a headless run never looks at what is greyed out here.
   */
  private void updateMergePsmEnablement() {
    updateEnabledStatus(uiCheckMergePsm, !radioFineTuningOnly.isSelected() && isReportRun);
  }

  /**
   * The report panel posts this sticky and on every change, so the order the two panels are built
   * in does not matter: built first, it reaches this one on registration, else when it is built.
   */
  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageReportEnablement m) {
    isReportRun = m.isReportEnabled;
    updateMergePsmEnablement();
  }

  @Override
  protected ItemSelectable getRunCheckbox() {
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
   * The run checkbox and where it runs, which {@link #init()} lays out above what greys out, and the
   * top of what does ({@link #pTop}): the credential file and the note on who may use the server,
   * then the note that links to the documentation.
   */
  private JPanel createPanelTop() {
    uiTextCredential = FieldWidth.set(new UiText("", ""), FieldWidth.FILL);
    uiTextCredential.setColumns(20);
    feCredential = mu.feb(KEY_CREDENTIAL, uiTextCredential)
        .label("Credential file")
        .tooltip("Credential file with the FragNovo server's URL and API key (remote execution only).")
        .create();

    jButtonCredential = feCredential.browseButton("Browse", "Select credential file", () -> {
      final FileNameExtensionFilter fileNameExtensionFilter = new FileNameExtensionFilter("Key files", "key");
      JFileChooser fc = FileChooserUtils.create("Credential file", "Select", false, FcMode.FILES_ONLY, true, fileNameExtensionFilter);
      fc.setFileFilter(fileNameExtensionFilter);
      FileChooserUtils.setPath(fc, Stream.of(uiTextCredential.getNonGhostText()));
      return fc;
    }, paths -> {
      Path path = paths.get(0);
      uiTextCredential.setText(path.toString());
    });

    // The title of the tab's card; its text until then is the first line of its tooltip.
    checkRun = new UiCheck(RUN_LABEL, null, false);
    checkRun.setToolTipText(RUN_LABEL_BEFORE);
    checkRun.setName("run-fragnovo");

    radioExecRemote = new UiRadio("Remote server", null, false);
    radioExecRemote.setName(KEY_EXEC_REMOTE);
    radioExecRemote.setToolTipText("Run de novo sequencing on the FragNovo server (requires a credential file).");
    radioExecLocal = new UiRadio("Local (CPU)", null, true);
    radioExecLocal.setName(KEY_EXEC_LOCAL);
    radioExecLocal.setToolTipText(LOCAL_EXEC_TOOLTIP);
    ButtonGroup execGroup = new ButtonGroup();
    execGroup.add(radioExecRemote);
    execGroup.add(radioExecLocal);

    // Notes: the info icon's tooltip holds the full text. "Note:" goes, as the icon says it; the
    // documentation note's link opens the tutorial, as the clickable pane's did.
    availabilityNote = new Note("The remote server option is currently available to selected collaborators only.",
        "Note: The remote server option is currently available to selected collaborators only.");
    final Note documentationNote = new Note(
        "Please read the <a href=\"" + DOCUMENTATION_URL + "\">documentation</a> carefully before proceeding.",
        "Please read the documentation (" + DOCUMENTATION_URL + ") carefully before proceeding.")
        .followLinks();

    labelRunOn = new JLabel("Run on");
    labelCredential = feCredential.label();

    // the run checkbox and "Run on" are laid out by init(), above what greys out
    pServer = new FormGroup(1);
    pServer.row(FormGroup.label(labelCredential), feCredential.comp, jButtonCredential);
    pServer.span(availabilityNote);

    // Local is the only place left to run: nothing to choose and no server to sign in to. The
    // server group goes too, so that the documentation note starts the card.
    hideWithoutServer(labelRunOn, radioExecRemote, radioExecLocal,
        labelCredential, feCredential.comp, jButtonCredential, availabilityNote, pServer);

    return rows(pServer, documentationNote);
  }

  /**
   * Blocks one under the other, each as wide as the panel, 6 px apart ({@code rel}), as the rows of
   * a group are. A hidden block takes no room, its gap included, so the first block shown starts at
   * the top: without a server, the documentation note starts the card.
   */
  private static JPanel rows(Component... blocks) {
    final JPanel p = new JPanel(new MigLayout(new LC().insets("0").fillX().hideMode(3).wrapAfter(1)
        .gridGapY("rel"), new AC().grow().fill()));
    p.setOpaque(false);
    for (Component c : blocks) {
      p.add(c);
    }
    return p;
  }

  /**
   * What the run checkbox enables ({@link #pContent}), in two columns: Sequencing at the left, the
   * precursor tolerance, isotope error range, prediction timeout and score threshold in one column,
   * the merge into psm.tsv under them, then "Use RT" heading the RT calibration file; Prediction at
   * the right, the model and what predicts with it, then the additional modifications fine-tuning
   * adds.
   */
  private JPanel createPanelContent() {
    uiSpinnerPrecursorMassTol = new UiSpinnerInt(20, 1, 500, 1);
    fePrecursorMassTol = mu.feb("precursor-mass-tol", uiSpinnerPrecursorMassTol)
        .label("Precursor mass tolerance (ppm)")
        .tooltip("Precursor mass tolerance in ppm for de novo sequencing.")
        .create();

    uiSpinnerIsotopeErrorMin = new UiSpinnerInt(0, -5, 5, 1);
    FormEntry feIsotopeErrorMin = mu.feb("isotope-error-min", uiSpinnerIsotopeErrorMin)
        .label("Isotope error range")
        .tooltip("Minimum isotope error")
        .create();

    uiSpinnerIsotopeErrorMax = new UiSpinnerInt(1, -5, 5, 1);
    // a dash between the two ends of the range, as the MSFragger tab's ranges have
    FormEntry feIsotopeErrorMax = mu.feb("isotope-error-max", uiSpinnerIsotopeErrorMax)
        .label("-")
        .tooltip("Maximum isotope error")
        .create();

    // a free-text list: it fills the row
    uiTextNewTokens = FieldWidth.set(
        new UiText("", "S[79.9663]:166.998358; T[79.9663]:181.014000; Y[79.9663]:243.029659"), FieldWidth.FILL);
    uiTextNewTokens.setColumns(30);
    feNewTokens = mu.feb(KEY_NEW_TOKENS, uiTextNewTokens)
        .label("Additional modifications")
        .tooltip("<html>Amino acids or modifications to add to the model vocabulary (optional).<br>"
            + "Only specify modified amino acids that are <b>NOT</b> already in the base model.<br><br>"
            + "<b>Format:</b> token:mass, separated by semicolons.<br>"
            + "The mass is the <b>residue mass</b> (amino acid mass + modification mass shift).<br><br>"
            + "<b>Examples (phosphorylation, +79.96633 Da):</b><br>"
            + "&nbsp;&nbsp;<code>S[79.9663]:166.998358</code> (phospho-Ser: 87.032028 + 79.96633)<br>"
            + "&nbsp;&nbsp;<code>T[79.9663]:181.014000</code> (phospho-Thr: 101.04767 + 79.96633)<br>"
            + "&nbsp;&nbsp;<code>Y[79.9663]:243.029659</code> (phospho-Tyr: 163.063329 + 79.96633)<br><br>"
            + "<b>Other examples:</b><br>"
            + "&nbsp;&nbsp;<code>C:103.009185</code> (unmodified cysteine)<br>"
            + "&nbsp;&nbsp;<code>n[42.0106]:42.010565</code> (N-terminal acetylation)<br><br>"
            + "LoRA fine-tuning learns them, and the fine-tuned weights carry them into prediction.</html>")
        .create();

    uiSpinnerTimeout = new UiSpinnerInt(DEFAULT_TIMEOUT_SECONDS, 60, MAX_TIMEOUT_SECONDS, 60);
    feTimeout = mu.feb(KEY_TIMEOUT, uiSpinnerTimeout)
        .label("Prediction timeout per file (sec)")
        .tooltip("<html>Maximum run time, in seconds, of each prediction job on the server; the server "
            + "stops a job that runs longer.<br>"
            + "Prediction is one job per spectrum file. Increase for large files.<br>"
            + "Fine-tuning is one job, which runs up to 24 h (" + MAX_TIMEOUT_SECONDS + " seconds) "
            + "whatever this says.</html>")
        .create();

    // The arrows step in hundredths: 0.05 has no exact binary form, and repeated steps drifted far
    // enough that they stopped short of 0 and 1.
    uiSpinnerScoreThreshold = new UiSpinnerDouble(0.90, 0.0, 1.0, 0.05, 2, new DecimalFormat("0.00")) {
      @Override
      public Object getNextValue() {
        return stepped(1);
      }

      @Override
      public Object getPreviousValue() {
        return stepped(-1);
      }

      private Object stepped(int direction) {
        double v = Math.round(getActualValue() * 100 + direction * 5) / 100.0;
        return v < 0 || v > 1 ? null : v;
      }
    };
    uiSpinnerScoreThreshold.setColumns(4);
    FormEntry feScoreThreshold = mu.feb("score-threshold", uiSpinnerScoreThreshold)
        .label("Score threshold")
        .tooltip("<html>Minimum de novo score, from 0 to 1. The de novo results in the FragNovo folder hold FragNovo's<br>"
            + "top 5 candidates for each scan, whatever their scores. Without the merge into psm.tsv, each scan's<br>"
            + "top-ranked candidate adds its peptide to the generated FASTA file when it scores at least this.<br>"
            + "When the de novo results are merged into psm.tsv, a scan without a database PSM (same run, scan<br>"
            + "and charge) is appended with its best candidate that scores at least this, while a database PSM<br>"
            + "gets the best of its scan's candidates whatever their scores. Only the merged rows whose<br>"
            + "DB vs FragNovo is differ or denovo_only and that score at least this then add their peptides to<br>"
            + "the generated FASTA file. Candidates shorter or longer than the peptide length range on the<br>"
            + "MSFragger tab are not written to the de novo results.</html>")
        .create();

    uiCheckMergePsm = new UiCheck("Merge de novo results into psm.tsv", null, true);
    uiCheckMergePsm.setName(KEY_MERGE_PSM);
    uiCheckMergePsm.setToolTipText("<html>After prediction, rewrite each experiment's psm.tsv in place. FragNovo writes its top 5<br>"
        + "candidates for each scan, and each database PSM gets the FragNovo Peptide, FragNovo Score,<br>"
        + "FragNovo BCS, FragNovo AA Scores and DB vs FragNovo columns from the best candidate of its run,<br>"
        + "scan and charge, whatever their scores: the one whose DB vs FragNovo comes first in the order<br>"
        + "agree, agree_different_scan, ptm_differ, isobaric, aa_shuffle, differ, then the highest-scoring<br>"
        + "one. FragNovo BCS is the candidate's backbone cleavage score by MSFragger's rule, but computed on<br>"
        + "the raw spectrum at the MSFragger tab's fragment tolerance with b and y ions, so it is not<br>"
        + "directly comparable to the BCS column, which MSFragger computes on its processed spectrum.<br>"
        + "FragNovo AA Scores holds the candidate's per-residue scores, N- to C-terminus.<br>"
        + "A scan without a PSM there is appended as a new row with its best candidate that passes the<br>"
        + "Score threshold (agree_different_scan before denovo_only, then the highest score); the tools<br>"
        + "after FragNovo (IonQuant, TMT-Integrator, PTM-Shepherd, ...) read these rows. Only candidates<br>"
        + "within the MSFragger tab's peptide length range are merged.<br><br>"
        + "DB vs FragNovo is agree_different_scan where the candidate differs from the PSM's database<br>"
        + "peptide but is the database peptide of another PSM of the same run. Appended rows have<br>"
        + "Probability 0, and DB vs FragNovo denovo_only, or agree_different_scan where a PSM of the<br>"
        + "same run has their peptide.<br><br>"
        + "The generated FASTA file then gains only the peptides of merged rows whose DB vs FragNovo is<br>"
        + "differ or denovo_only and that pass the Score threshold, read from the merged psm.tsv files.<br><br>"
        + "Needs prediction, so not \"Run LoRA fine-tuning only\", and a psm.tsv written in this run:<br>"
        + "\"FDR filter and report\" checked on the Validation tab.</html>");

    uiCheckUseIrt = new UiCheck("Use RT", null, true);
    uiCheckUseIrt.setName("use-rt");
    uiCheckUseIrt.setToolTipText(useRtTooltip(edition));

    uiTextCalFilePath = FieldWidth.set(new UiText("", ""), FieldWidth.FILL);
    uiTextCalFilePath.setColumns(20);
    feCalFile = mu.feb("cal-file-path", uiTextCalFilePath)
        .label("RT calibration file (optional)")
        .tooltip(calFileTooltip(edition))
        .create();

    jButtonCalFile = feCalFile.browseButton("Browse", "Select RT calibration file", () -> {
      final FileNameExtensionFilter filter = new FileNameExtensionFilter("Text files", "txt");
      JFileChooser fc = FileChooserUtils.create("RT calibration file", "Select", false, FcMode.FILES_ONLY, true, filter);
      fc.setFileFilter(filter);
      FileChooserUtils.setPath(fc, Stream.of(uiTextCalFilePath.getNonGhostText()));
      return fc;
    }, paths -> uiTextCalFilePath.setText(paths.get(0).toString()));
    labelCalFile = feCalFile.label();

    labelTimeout = feTimeout.label();
    labelNewTokens = feNewTokens.label();

    // The four numbers in one column, in today's order, the merge into psm.tsv, which reads the
    // score threshold, under them; then "Use RT" heading the file it reads, indented under it.
    final FormGroup sequencing = new FormGroup("Sequencing");
    sequencing.row(fePrecursorMassTol);
    sequencing.row(feIsotopeErrorMin, feIsotopeErrorMax.label(), feIsotopeErrorMax.comp);
    sequencing.row(FormGroup.label(labelTimeout), feTimeout.comp);
    sequencing.row(feScoreThreshold);
    sequencing.row(uiCheckMergePsm);
    sequencing.para().span(new GroupHeader(uiCheckUseIrt));
    sequencing.indent(FormGroup.label(labelCalFile), feCalFile.comp, jButtonCalFile);

    panelPrediction = createPanelPrediction();

    // The prediction timeout configures server jobs only.
    hideWithoutServer(labelTimeout, feTimeout.comp);

    return FormLayouts.columns(sequencing, panelPrediction);
  }

  /** Names both execution modes only in an edition that has a server to run on. */
  static String useRtTooltip(Edition edition) {
    return "<html>Feed calibrated retention time to the model"
        + edition.onlyWithRemoteServices(" (remote and local execution)") + ".<br>"
        + "Needs an RT calibration file: the <code>_RTcalibration.txt</code> MSBooster writes into its output<br>"
        + "folder during this run, or the file selected below. With MSBooster disabled and no file selected,<br>"
        + "the run stops before it starts.</html>";
  }

  /** Names both execution modes only in an edition that has a server to run on. */
  static String calFileTooltip(Edition edition) {
    return "<html>RT calibration file used for prediction and fine-tuning"
        + edition.onlyWithRemoteServices(", in remote and local execution alike")
        + ".<br>"
        + "If not specified, FragPipe uses the <code>_RTcalibration.txt</code> MSBooster writes into its<br>"
        + "output folder during this run.</html>";
  }

  /**
   * Hides controls an edition without remote services has no use for. They stay in the component
   * tree, so workflow files and the UI cache still save and load their values, and the getters keep
   * those values from reaching a run. The groups lay out with hidemode 3, so a hidden control takes
   * no room, and a row whose controls are all hidden takes none either, its gap included. Called
   * while the panel is built, before it is in a window; nothing shows or hides them later.
   */
  private void hideWithoutServer(Component... controls) {
    if (edition.allowsRemoteServices()) {
      return;
    }
    for (Component c : controls) {
      c.setVisible(false);
    }
  }

  /**
   * The Prediction group, which was the box "Perform de novo prediction": the model, then what
   * predicts with the model, the LoRA weights file indented under "Use existing LoRA weights", then
   * the additional modifications fine-tuning adds. Only "Model" is in the label column, so the picker
   * sits next to its label; the other labels open their rows.
   */
  private JPanel createPanelPrediction() {
    radioBuiltInModel = new UiRadio("Built-in model", null, true);
    radioBuiltInModel.setName(KEY_BUILT_IN_MODEL);
    radioBuiltInModel.setToolTipText("Run de novo prediction with the model as it is.");

    radioFineTuning = new UiRadio("LoRA fine-tuning and prediction", null, false);
    radioFineTuning.setName(KEY_FINE_TUNING);
    radioFineTuning.setToolTipText("Fine-tune a LoRA adapter on the PSMs of the DDA run with the most PSMs, "
        + "then run de novo prediction with the fine-tuned weights.");

    radioFineTuningOnly = new UiRadio("Run LoRA fine-tuning only, no prediction", null, false);
    radioFineTuningOnly.setName(KEY_FINE_TUNING_ONLY);
    radioFineTuningOnly.setToolTipText("Fine-tune a LoRA adapter on the PSMs of the DDA run with the most PSMs "
        + "and save the weights, without running prediction afterward.");

    radioLoraWeights = new UiRadio("Use existing LoRA weights", null, false);
    radioLoraWeights.setName(KEY_LORA_WEIGHTS);
    radioLoraWeights.setToolTipText("Run de novo prediction with the LoRA weights of an earlier fine-tuning run.");

    ButtonGroup modeGroup = new ButtonGroup();
    modeGroup.add(radioBuiltInModel);
    modeGroup.add(radioFineTuning);
    modeGroup.add(radioLoraWeights);
    modeGroup.add(radioFineTuningOnly);

    uiComboModel = UiUtils.createUiCombo(MODEL_OPTIONS);
    feModel = mu.feb("model", uiComboModel)
        .label("Model")
        .tooltip("The built-in model to predict with, to fine-tune, or to apply the LoRA weights to.")
        .create();

    uiTextLoraWeightsPath = FieldWidth.set(new UiText("", ""), FieldWidth.FILL);
    uiTextLoraWeightsPath.setColumns(20);
    feLoraWeights = mu.feb(KEY_LORA_WEIGHTS_PATH, uiTextLoraWeightsPath)
        .label("LoRA weights file")
        .tooltip("The lora_weights.tar a FragNovo fine-tuning run wrote.")
        .create();

    jButtonLoraWeights = feLoraWeights.browseButton("Browse", "Select LoRA weights file", () -> {
      final FileNameExtensionFilter filter = new FileNameExtensionFilter("FragNovo LoRA weights", "tar");
      JFileChooser fc = FileChooserUtils.create("LoRA weights file", "Select", false, FcMode.FILES_ONLY, true, filter);
      fc.setFileFilter(filter);
      FileChooserUtils.setPath(fc, Stream.of(uiTextLoraWeightsPath.getNonGhostText()));
      return fc;
    }, paths -> uiTextLoraWeightsPath.setText(paths.get(0).toString()));

    labelLoraWeights = feLoraWeights.label();

    final FormGroup g = new FormGroup("Prediction");
    g.row(feModel);
    g.row(radioBuiltInModel);
    g.row(radioFineTuning);
    g.row(radioLoraWeights);
    g.indent(labelLoraWeights, feLoraWeights.comp, jButtonLoraWeights);
    g.row(radioFineTuningOnly);
    g.unrel().row(labelNewTokens, feNewTokens.comp);
    return g;
  }

  /**
   * The tab's card: the run checkbox as its title, "De novo sequencing (FragNovo)" (until now "Run
   * FragNovo de novo sequencing", which its tooltip keeps), then where it runs, both outside what
   * greys out; then {@link #pBody}: the credential file and the notes, and the two columns the run
   * checkbox enables ({@link #pContent}). Neither {@link #pBody} nor {@link #pContent} holds the
   * run checkbox.
   */
  @Override
  protected void init() {
    if (edition == null) {
      return; // called by JPanelBase's constructor; see DeNovoPanel(Edition)
    }
    pTop = createPanelTop();
    pContent = createPanelContent();
    // Where it runs, under the run checkbox and above everything else, which greys out when FragNovo
    // cannot be used and the run is local; switched to the server, it is usable again. Without a
    // server the row goes, so that nothing is left in its place.
    final FormGroup pRun = new FormGroup(1);
    pRun.row(FormGroup.label(labelRunOn), radioExecRemote, radioExecLocal);
    pRun.gapBefore(radioExecLocal, "para");
    FormGroup.alignLabels(pRun, pServer);
    hideWithoutServer(pRun);
    pBody = FormLayouts.stack(pTop, pContent);

    final Card card = new Card(checkRun);
    card.add(rows(pRun, pBody));
    FormLayouts.fill(this, card);
    // while FragNovo cannot be used, the check box's tooltip says why, under its text before it titled the card
    gate = new EngineGate(this, checkRun, pBody,
        (tip, problem) -> EngineGate.tooltipWithReason(RUN_LABEL_BEFORE, "Unavailable: " + problem));
  }

  /**
   * When FragNovo cannot be used here, greys out the Local radio and, while the run is local, the tab
   * but for its checkbox while it is checked and where it runs ({@link EngineGate}). A local run with
   * the box checked is then refused when it starts. The server needs no FragNovo here to predict, so
   * on the server the tab stays usable, and a run is refused only for a step that runs FragNovo here
   * ({@link org.nesvilab.fragpipe.cmd.CmdDeNovo#serverRunLocalSteps}).
   */
  @Subscribe(sticky = true, threadMode = ThreadMode.POSTING)
  public void on(NoteConfigFragNovo m) {
    fragNovoProblem = m.problem();
    // Null-guarded: a sticky note is delivered the moment JPanelBase registers on the bus.
    if (gate != null) {
      SwingUtilities.invokeLater(this::updateLocalExecAvailability); // sets a tooltip; notes come on any thread
      updateGate();
    }
  }

  /** The gate holds FragNovo's problem while the run is local, and nothing on the server. */
  private void updateGate() {
    if (gate != null) {
      gate.setProblem(isLocalMode() ? fragNovoProblem : null);
    }
  }

  /** Whether the run checkbox is checked, whether or not the tab is greyed out. */
  public boolean isRunSelected() {
    return checkRun.isSelected();
  }

  /**
   * Whether "Merge de novo results into psm.tsv" is checked, whether or not it is greyed out; a run
   * merges only when {@code CmdDeNovoMerge.runs} says so too.
   */
  public boolean isMergePsmSelected() {
    return uiCheckMergePsm.isSelected();
  }

  @Override
  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun);
  }

  /**
   * The settings that explicitly ask for the FragNovo server, given what the tab holds, each named
   * by its workflow key, or none. Only an edition without remote services has any to report: there
   * a credential file, named in a workflow file or left in the UI cache, is a request the run cannot
   * honour, so a FragNovo run stops on it ({@code CmdDeNovo.configure}). "Remote server" is not
   * one: it runs locally there ({@link #isLocalMode}).
   */
  static List<String> remoteRequests(Edition edition, String credentialPath) {
    if (edition.allowsRemoteServices()) {
      return Collections.emptyList();
    }
    return CmdBase.credentialRequest("FragNovo", PREFIX + KEY_CREDENTIAL, credentialPath);
  }

  /** The explicit requests for the FragNovo server this edition refuses, if the tab makes any. */
  public List<String> remoteRequests() {
    return remoteRequests(edition, uiTextCredential.getNonGhostText());
  }

  /**
   * Whether a run executes on this machine instead of on the server. An edition without
   * remote services has no FragNovo server, so there it always does, "Remote server" included
   * ({@link #remoteRequests}).
   */
  public boolean isLocalMode() {
    return edition.forcedWithoutRemoteServices(radioExecLocal.isSelected());
  }

  /** What a run predicts with, and whether it fine-tunes that first. */
  public Source getSource() {
    if (radioFineTuning.isSelected()) {
      return Source.FINE_TUNE_AND_PREDICT;
    }
    if (radioFineTuningOnly.isSelected()) {
      return Source.FINE_TUNE_ONLY;
    }
    return radioLoraWeights.isSelected() ? Source.LORA_WEIGHTS : Source.BUILT_IN;
  }

  /** Empty without remote services, so a credential file loaded into the hidden field reaches no run. */
  public String getCredentialPath() {
    return edition.onlyWithRemoteServices(uiTextCredential.getNonGhostText());
  }

  public int getPrecursorMassTol() {
    return uiSpinnerPrecursorMassTol.getActualValue();
  }

  public int getIsotopeErrorMin() {
    return uiSpinnerIsotopeErrorMin.getActualValue();
  }

  public int getIsotopeErrorMax() {
    return uiSpinnerIsotopeErrorMax.getActualValue();
  }

  public boolean isUseIrt() {
    return uiCheckUseIrt.isSelected();
  }

  public String getNewTokens() {
    return uiTextNewTokens.getNonGhostText();
  }

  public String getLoraWeightsPath() {
    return uiTextLoraWeightsPath.getNonGhostText();
  }

  public String getCalFilePath() {
    return uiTextCalFilePath.getNonGhostText();
  }

  public String getModelName() {
    return uiComboModel.getSelectedItem().toString();
  }

  /** How long, in seconds, each prediction job may run on the server. */
  public int getTimeout() {
    return uiSpinnerTimeout.getActualValue();
  }

  public float getScoreThreshold() {
    return (float) uiSpinnerScoreThreshold.getActualValue();
  }

  /** Whether the predictions go into psm.tsv: checked, and enabled ({@link #updateMergePsmEnablement}). */
  public boolean isMergePsm() {
    return SwingUtils.isEnabledAndChecked(uiCheckMergePsm);
  }
}
