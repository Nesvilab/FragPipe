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

package org.nesvilab.fragpipe.tools.tmtintegrator;

import static org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabel.labelModMap;
import static org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabelAnnotation.disallowedPattern;
import static org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabelAnnotation.unifyAnnotationSampleName;

import java.awt.Component;
import java.awt.Dimension;
import java.awt.ItemSelectable;
import java.awt.event.ActionEvent;
import java.io.BufferedWriter;
import java.io.File;
import java.io.IOException;
import java.io.Writer;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.text.DecimalFormat;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.TreeMap;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import java.util.stream.Stream;

import javax.swing.AbstractAction;
import javax.swing.Action;
import javax.swing.ButtonGroup;
import javax.swing.JComponent;
import javax.swing.JFileChooser;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JScrollPane;

import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.jooq.lambda.Seq;
import org.mozilla.universalchardet.UniversalDetector;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.dialogs.QuantLabelAnnotationDialog;
import org.nesvilab.fragpipe.messages.MessageLcmsFilesList;
import org.nesvilab.fragpipe.messages.MessageType;
import org.nesvilab.fragpipe.messages.NoteConfigTmtI;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.fragpipe.tabs.TabQuant;
import org.nesvilab.fragpipe.tools.EngineGate;
import org.nesvilab.fragpipe.tools.modtag.ModTagButton;
import org.nesvilab.fragpipe.tools.modtag.ModTagTool;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtAnnotationTable.ExpNameToAnnotationFile;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelBase;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiRadio;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import org.nesvilab.utils.swing.renderers.ButtonColumn;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import com.google.common.base.Joiner;

public class TmtiPanel extends JPanelBase {
  private static final Logger log = LoggerFactory.getLogger(TmtiPanel.class);
  private static final MigUtils mu = MigUtils.get();
  private static final String STRING_NO_PATH_SET = "No path set yet";

  /**
   * The label of the run checkbox, which the Quant tab shows at the top of this step's page. It names the tool, so the
   * card under it has no title.
   */
  public static final String RUN_LABEL = "Run TMT-Integrator";
  /** What the step does, which the Quant tab shows as the tooltip of this step's sub-tab. */
  public static final String DESCRIPTION = "TMT or iTRAQ quantification of DDA data from reporter ion intensities.";
  static final String RUN_TOOLTIP = DESCRIPTION + " " + TabQuant.ONE_STEP_ONLY;
  static final String UNAVAILABLE_WITHOUT_DDA = "Unavailable: the input files include DIA, DIA-Lib, GPF-DIA or DDA+ data,"
      + " and isobaric quantification reads DDA data only.";
  /**
   * The rows of the annotation table in view before it scrolls, one row for each experiment: few enough that the
   * settings above Advanced options fit on a 1280x720 screen without scrolling the page.
   */
  private static final int ANNOTATION_ROWS_SHOWN = 3;

  private UiCheck checkRun;
  private EngineGate gate;
  private JPanel pContent;
  private TmtAnnotationTable tmtAnnotationTable;
  private JScrollPane scrollPaneTmtTable;
  private Action actionBrowse;
  private Action actionCreate;
  private ButtonColumn colBrowse;
  private ButtonColumn colCreate;
  private UiCombo uiComboQuantLevel;
  private UiSpinnerInt uiSpinnerTolerance;
  private UiCombo uiComboLabelNames;
  private UiSpinnerDouble uiSpinnerMinPsmProb;
  private UiSpinnerDouble uiSpinnerMinPurity;
  private UiSpinnerDouble uiSpinnerMinPercent;
  private UiSpinnerInt uiSpinnerMinResolution;
  private UiSpinnerDouble uiSpinnerMinSnr;
  private UiText uiTextModTag;
  private UiSpinnerDouble uiSpinnerMinSiteProb;
  private UiText uiTextHyperLight;
  private UiText uiTextHyperMedium;
  private UiText uiTextHyperHeavy;
  private UiText uiTextRefTag;
  public static final String PREFIX = "tmtintegrator.";
  public static final String PROP_LAST_ANNOTATION_PATH = "fragpipe.tmt.last-annotation-path";
  private static final Map<String, Function<String, String>> CONVERT_TO_FILE;
  private static final Map<String, Function<String, String>> CONVERT_TO_GUI;

  static {
    CONVERT_TO_FILE = new HashMap<>();
    CONVERT_TO_GUI = new HashMap<>();

    CONVERT_TO_FILE.put(TmtiConfProps.PROP_channel_num, s -> {
      QuantLabel label = QuantLabel.LABELS.stream()
          .filter(ql -> ql.getName().equalsIgnoreCase(s))
          .findFirst().orElseThrow(supplyRunEx("No matching quant label"));
      return Integer.toString(label.getReagentNames().size());
    });
    CONVERT_TO_FILE.put(TmtiConfProps.PROP_groupby, s -> findOrThrow(false, TmtiConfProps.COMBO_GROUP_BY,
        s,supplyRunEx("No matching groupby value")).getValInConfig());
    CONVERT_TO_FILE.put(TmtiConfProps.PROP_prot_norm, s -> findOrThrow(false, TmtiConfProps.COMBO_NORM,
        s,supplyRunEx("No matching prot_norm value")).getValInConfig());
    CONVERT_TO_FILE.put(TmtiConfProps.PROP_unique_gene, s -> findOrThrow(false, TmtiConfProps.COMBO_UNIQUE_GENE,
        s,supplyRunEx("No matching unique_gene value")).getValInConfig());
    CONVERT_TO_FILE.put(TmtiConfProps.PROP_add_Ref, s -> findOrThrow(false, TmtiConfProps.COMBO_ADD_REF,
        s,supplyRunEx("No matching add_Ref value")).getValInConfig());
    CONVERT_TO_FILE.put(TmtiConfProps.PROP_unique_pep, s -> findOrThrow(false, TmtiConfProps.COMBO_PEPTIDE_PROTEIN_UNIQUENESS,
        s,supplyRunEx("No matching prot_norm value")).getValInConfig());
    CONVERT_TO_FILE.put(TmtiConfProps.PROP_aggregation_method, s -> findOrThrow(false, TmtiConfProps.COMBO_AGGREGATION_METHOD,
        s,supplyRunEx("No matching prot_norm value")).getValInConfig());
    CONVERT_TO_FILE.put(TmtiConfProps.PROP_abundance_type, s -> findOrThrow(false, TmtiConfProps.COMBO_ABUNDANCE_TYPE,
        s,supplyRunEx("No matching abn_type value")).getValInConfig());

    CONVERT_TO_GUI.put(TmtiConfProps.PROP_channel_num, s -> {
      int numChannels = Integer.parseInt(s);
      QuantLabel label = QuantLabel.LABELS.stream()
          .filter(ql -> ql.getReagentNames().size() == numChannels)
          .findFirst().orElseThrow(supplyRunEx("No matching quant label"));
      return label.getName();
    });
    CONVERT_TO_GUI.put(TmtiConfProps.PROP_groupby, s -> findOrThrow(true, TmtiConfProps.COMBO_GROUP_BY,
        s,supplyRunEx("No matching groupby value")).getValInUi());
    CONVERT_TO_GUI.put(TmtiConfProps.PROP_prot_norm, s -> findOrThrow(true, TmtiConfProps.COMBO_NORM,
        s,supplyRunEx("No matching prot_norm value")).getValInUi());
    CONVERT_TO_GUI.put(TmtiConfProps.PROP_unique_gene, s -> findOrThrow(true, TmtiConfProps.COMBO_UNIQUE_GENE,
        s,supplyRunEx("No matching unique_gene value")).getValInUi());
    CONVERT_TO_GUI.put(TmtiConfProps.PROP_unique_pep, s -> findOrThrow(true, TmtiConfProps.COMBO_PEPTIDE_PROTEIN_UNIQUENESS,
        s,supplyRunEx("No matching unique_gene value")).getValInUi());
    CONVERT_TO_GUI.put(TmtiConfProps.PROP_add_Ref, s -> findOrThrow(true, TmtiConfProps.COMBO_ADD_REF,
        s,supplyRunEx("No matching add_Ref value")).getValInUi());
    CONVERT_TO_GUI.put(TmtiConfProps.PROP_aggregation_method, s -> findOrThrow(true, TmtiConfProps.COMBO_AGGREGATION_METHOD,
        s,supplyRunEx("No matching aggregation_method value")).getValInUi());
    CONVERT_TO_GUI.put(TmtiConfProps.PROP_abundance_type, s -> findOrThrow(true, TmtiConfProps.COMBO_ABUNDANCE_TYPE,
        s,supplyRunEx("No matching abn_type value")).getValInUi());
  }

  private UiCombo uiComboAddRef;
  private UiCombo uiComboAbnType;
  private UiCombo uiComboNorm;
  private UiCombo uiComboIntensityExtractionTool;
  private UiCheck uiCheckMsstats;

  private static Supplier<? extends RuntimeException> supplyRunEx(String message) {
    return () -> new RuntimeException(message);
  }

  private static ComboValue findOrThrow(boolean toUi, List<ComboValue> cvs, String searchVal, Supplier<? extends RuntimeException> exceptionSupplier) {
    return cvs.stream()
        .filter(cv -> {
          if (toUi) {
            return cv.valInConfig.equalsIgnoreCase(searchVal);
          } else {
            return cv.valInUi.equalsIgnoreCase(searchVal);
          }
        }).findFirst()
        .orElseThrow(exceptionSupplier);
  }

  @Override
  protected ItemSelectable getRunCheckbox() {
    return checkRun;
  }

  /** The run checkbox, which the Quant tab moves to the top of this step's page, above this panel. */
  public UiCheck getCheckRun() {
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

  @Override
  protected void initMore() {
    super.initMore();
    Bus.post(new MessageLcmsFilesList(MessageType.REQUEST, null));
  }

  /**
   * The panel's card, with no title, as the run checkbox above it, "Run TMT-Integrator", names the tool: the
   * sample/channel annotation table, as wide as the card; Basic options, the intensity extraction tool first, beside
   * PTMs, Hyperplexing and Ratio to abundance conversion, in two columns; then Advanced options, as wide as the card.
   * On a 1280x720 screen, everything above Advanced options is in view without scrolling the page. The run checkbox
   * enables {@link #pContent}, which holds the card and so every setting, as it held them before; the Quant tab takes
   * the checkbox out of this panel into a slim bar above it.
   */
  @Override
  protected void init() {
    // On its own at the top until the Quant tab takes it out, which leaves the card alone in the panel.
    checkRun = new UiCheck(RUN_LABEL, null, false);
    checkRun.setName("run-tmtintegrator");
    checkRun.setToolTipText(RUN_TOOLTIP);

    final FormGroup annotation = createGroupAnnotation();
    final FormGroup basic = createGroupBasic();
    final FormGroup ptms = createGroupPtms();
    final FormGroup hyperplexing = createGroupHyperplexing();
    final FormGroup ratio = createGroupRatio();
    final FormGroup advanced = createGroupAdvanced();
    // one label column down the left side of the card, and one down its right column
    FormGroup.alignLabels(basic, advanced);
    FormGroup.alignLabels(ptms, hyperplexing, ratio);

    final Card card = new Card();
    card.add(annotation);
    card.add(FormLayouts.columns(basic, FormLayouts.stack(ptms, hyperplexing, ratio)));
    card.add(advanced);

    // The run checkbox's target, around the card, so that the card greys out with the settings.
    pContent = new JPanel();
    pContent.setOpaque(false);
    FormLayouts.fill(pContent, card);
    FormLayouts.fill(this, checkRun, pContent);

    // The whole panel is the body: with input other than DDA, isobaric quantification cannot run at all.
    gate = new EngineGate(this, checkRun, this, EngineGate::tooltipWithReason);
  }

  /** The sample/channel annotation table, as wide as the card, with its Browse and Edit/Create buttons in its rows. */
  private FormGroup createGroupAnnotation() {
    tmtAnnotationTable = new TmtAnnotationTable();
    actionBrowse = new AbstractAction() {
      @Override
      public void actionPerformed(ActionEvent e) {
        TmtiPanel.this.actionBrowse(e);
      }
    };
    actionCreate = new AbstractAction() {
      @Override
      public void actionPerformed(ActionEvent e) {
        TmtiPanel.this.actionEditCreate(e);
      }
    };
    // the table sizes its columns itself: the buttons whole, the experiment by its names, the path the rest
    colBrowse = new ButtonColumn(tmtAnnotationTable, actionBrowse, TmtAnnotationTable.COL_BROWSE);
    colCreate = new ButtonColumn(tmtAnnotationTable, actionCreate, TmtAnnotationTable.COL_CREATE);

    final Note note = new Note("Rows will be filled when you assign LC-MS files to experiments. To ignore certain "
        + "channel, set the <b>sample name</b> to <b>NA</b>.",
        "Sample/Channel Annotation (rows will be filled when you assign LC-MS files to experiments).\n"
            + "To ignore certain channel, set the sample name to NA.");
    tmtAnnotationTable.fireInitialization();
    tmtAnnotationTable.setFillsViewportHeight(false);
    // A few rows in view, then it scrolls. As wide as the card, it asks for no more than its columns at their
    // narrowest, so that long paths never widen the card or the window.
    tmtAnnotationTable.setPreferredScrollableViewportSize(new Dimension(tmtAnnotationTable.narrowestWidth(),
        ANNOTATION_ROWS_SHOWN * tmtAnnotationTable.getRowHeight()));
    scrollPaneTmtTable = new JScrollPane();
    scrollPaneTmtTable.setViewportView(tmtAnnotationTable);

    final FormGroup g = new FormGroup("Sample/channel annotation");
    g.span(note);
    g.span(scrollPaneTmtTable);
    return g;
  }

  /**
   * Basic options, the left column under the table, in the label column of the left side of the card: the intensity
   * extraction tool first, and Define reference and Ref sample tag, which only that reference uses, on one row.
   */
  private FormGroup createGroupBasic() {
    List<String> tt = new ArrayList<>(3);
    tt.add("IonQuant");
    tt.add("Philosopher");
    tt.add("Skip extraction. Run TMT-Integrator only");
    uiComboIntensityExtractionTool = UiUtils.createUiCombo(tt);
    FormEntry feIntensityExtractionTool = fe("extraction_tool", "Intensity extraction tool", uiComboIntensityExtractionTool, "MS1 and reporter ion intensity extraction tool");

    uiComboLabelNames = UiUtils.createUiCombo(
        QuantLabel.LABELS.stream().map(QuantLabel::getName).collect(Collectors.toList()));
    FormEntry feLabelType = fe(TmtiConfProps.PROP_channel_num,
        "Label type", uiComboLabelNames, null);

    uiComboQuantLevel = UiUtils.createUiCombo(new String[]{"MS2", "MS3", "ZOOM-HR"});
    FormEntry feQuantLevel = fe("quant_level", "Quant level", uiComboQuantLevel, "MS level of quantification");

    uiSpinnerTolerance = UiUtils.spinnerInt(20, 1, 9999, 1).create();
    FormEntry feTolerance = fe("tolerance", "Mass tolerance (ppm)", uiSpinnerTolerance, "Reporter ions mass tolerance in PPM");

    UiCombo uiComboGroupBy = UiUtils.createUiCombo(TmtiConfProps.COMBO_GROUP_BY.stream()
        .map(ComboValue::getValInUi).collect(Collectors.toList()));
    FormEntry feGroupBy = fe(TmtiConfProps.PROP_groupby,
        "Group by", uiComboGroupBy,
        "<html>Level of summarization <br/>\n"
            + "0: PSM aggregation to the gene level <br/>\n"
            + "1: protein <br/>\n"
            + "2: peptide sequence <br/>\n"
            + "3: multiple PTM sites <br/>\n"
            + "4: single PTM sites <br/>\n"
            + "-1: generate reports at all levels");

    uiComboNorm = UiUtils.createUiCombo(TmtiConfProps.COMBO_NORM.stream()
        .map(ComboValue::getValInUi).collect(Collectors.toList()));
    FormEntry feProtNorm = fe(TmtiConfProps.PROP_prot_norm,
        "Normalization", uiComboNorm,
        "<html>Normalization <br/>\n"
            + "0: None <br/>\n"
            + "1: MD (median centering) <br/>\n"
            + "2: GN (median centering variance scaling) <br/>\n"
            + "-1: generate reports with all normalization options)");

    UiCheck uiCheckLog2Transformed = UiCheck.of("Log2 transform the intensity", true);
    FormEntry feLog2Transformed = fe(TmtiConfProps.PROP_log2transformed, "", uiCheckLog2Transformed, "<html>Transform the intensity using log2");

    uiCheckMsstats = new UiCheck("Generate MSstats files (using Philosopher)", null, false);
    FormEntry feCheckMSstats = new FormEntry("philosopher-msstats", "", uiCheckMsstats, "<html>Option to generate an MSstats-compatible report with Philosopher.<br>Require selecting <b>Philosopher</b> as the \"intensity extraction tool\".");

    uiComboAddRef = UiUtils.createUiCombo(TmtiConfProps.COMBO_ADD_REF.stream()
        .map(ComboValue::getValInUi).collect(Collectors.toList()));
    FormEntry feAddRef = fe(TmtiConfProps.PROP_add_Ref,
        "Define reference", uiComboAddRef,
        "<html>Add an artificial reference channel if<br/>\n"
            + "there is no reference channel in the sample.<br/><br/>\n"
            + "When using <b>Reference sample</b>, annotation sample names<br/>\n"
            + "must contain the <b>Ref sample tag</b> (plus <b>D</b> suffix for TMT-35).<br/>\n"
            + "For hyperplexing, subplex names are derived as<br/>\n"
            + "<b>light</b>/<b>medium</b>/<b>heavy</b> + <b>Ref sample tag</b>.");

    uiTextRefTag = UiUtils.uiTextBuilder().cols(10).filter(disallowedPattern.toString()).text("Bridge").create();
    FormEntry feRefTag = fe(TmtiConfProps.PROP_ref_tag,
        "Ref sample tag", uiTextRefTag,
        "<html>Unique tag to identify reference (bridge) channel(s) in annotation files.<br/>\n"
            + "Example with tag set to <b>Bridge</b>:<br/>\n"
            + " - Non-hyperplex, non-TMT-35: reference sample name contains <b>Bridge</b>.<br/>\n"
            + " - TMT-35: reference sample names contain <b>Bridge</b> (non-D) and <b>BridgeD</b> (D subplex).<br/>\n"
            + " - Hyperplexing: reference sample names contain <b>lightBridge</b>, <b>mediumBridge</b>, <b>heavyBridge</b>.<br/>\n"
            + " - Hyperplexing + TMT-35: also <b>lightBridgeD</b>, <b>mediumBridgeD</b>, <b>heavyBridgeD</b>.<br/>\n"
            + "Only used when 'Define reference' is set to <b>Reference sample</b>.");

    uiComboAddRef.setSelectedItem(null);
    uiComboAddRef.setSelectedItem(TmtiConfProps.COMBO_ADD_REF_CHANNEL);

    uiComboAbnType = UiUtils.createUiCombo(TmtiConfProps.COMBO_ABUNDANCE_TYPE.stream()
            .map(ComboValue::getValInUi).collect(Collectors.toList()));
    FormEntry feAbnType = fe(TmtiConfProps.PROP_abundance_type,
            "Analysis Type", uiComboAbnType,
            "<html>Data aggregation method <br/>\n"
                    + "0: Ratio (default). PSM ratios are computed prior to aggregation<br/>\n"
                    + "1: Raw Abundance. No ratios are computed, summed abundances are used for all calculations<br/>\n");

    // The Analysis Type combo box (feAbnType) has never been on the panel: not saved, and not in the config.
    final FormGroup g = new FormGroup("Basic options");
    g.row(feIntensityExtractionTool);
    g.row(feLabelType);
    g.row(feQuantLevel);
    g.row(feTolerance);
    // Ref sample tag 16 px after the Define reference combo box, as a control of its pair, not a pair of its own
    final JLabel labelRefTag = feRefTag.label();
    g.row(feAddRef, labelRefTag, feRefTag.comp);
    g.gapBefore(labelRefTag, "para");
    g.row(feGroupBy);
    g.row(feProtNorm);
    // the check boxes at the label column, without the empty labels they had
    g.row(feLog2Transformed.comp);
    g.row(feCheckMSstats.comp);
    return g;
  }

  public String getDefineReference() {
    return (String)uiComboAddRef.getSelectedItem();
  }

  public String getNormMethod() {
    return (String) uiComboNorm.getSelectedItem();
  }

  public boolean isMsstats() {
    return uiCheckMsstats.isSelected();
  }

  /**
   * Advanced options, as wide as the card, four label/control pairs to a row: what was its "Filtering and
   * normalization" box. Its "Ratio to abundance conversion" box is a group of its own, {@link #createGroupRatio()}.
   */
  private FormGroup createGroupAdvanced() {
    UiCombo uiComboUniqueGene = UiUtils.createUiCombo(TmtiConfProps.COMBO_UNIQUE_GENE.stream()
        .map(ComboValue::getValInUi).collect(Collectors.toList()));
    FormEntry feUniqueGene = fe(TmtiConfProps.PROP_unique_gene,
        "Peptide-gene uniqueness", uiComboUniqueGene,
        "<html>0: allow all PSMs <br/>"
            + "1: remove PSMs mapping to more than one gene with evidence of expression in the dataset <br/>\n"
            + "2: remove all PSMs mapping to more than one gene in the FASTA database\n");

    DecimalFormat df2 = new DecimalFormat("#.##");
    DecimalFormat df3 = new DecimalFormat("#.###");

    uiSpinnerMinPsmProb = UiSpinnerDouble
        .builder(0.9, 0.0, 1.0, 0.05).setFormat(df3).setCols(5).create();
    FormEntry feMinPsmProb = fe(TmtiConfProps.PROP_min_pep_prob,
        "Min PSM probability", uiSpinnerMinPsmProb,
        "<html>Minimum PSM probability threshold <br/>\n"
            + "(on top of FDR filtering by Philosopher)");

    uiSpinnerMinPurity = UiSpinnerDouble
        .builder(0.5, 0.0, 1.0, 0.05).setFormat(df3).setCols(5).create();
    FormEntry feMinPurity = fe(TmtiConfProps.PROP_min_purity,
        "Min purity", uiSpinnerMinPurity,
        "<html>Ion purity score threshold");

    uiSpinnerMinPercent = UiSpinnerDouble
        .builder(0.05, 0.0, 1.0, 0.05).setFormat(df3).setCols(5).create();
    FormEntry feMinPercent = fe(TmtiConfProps.PROP_min_percent,
        "Min intensity (percent)", uiSpinnerMinPercent,
        "<html>Remove low intensity PSMs (e.g. value of 0.05 indicates removal <br/>\n"
            + "of PSMs with the summed TMT reporter ions intensity in the lowest 5% of <br/>\n"
            + "all PSMs)");

    uiSpinnerMinResolution = UiUtils.spinnerInt(45000, 0, Integer.MAX_VALUE, 1000).setCols(5).create();
    FormEntry feMinResolution = fe(TmtiConfProps.PROP_min_resolution,
        "Min resolution", uiSpinnerMinResolution,
        "<html>Remove the PSM if there are any channels having resolution less than the min resolution and SNR greater than or equal to 1.<br/>\n"
            + "(only for RAW file formats)");

    uiSpinnerMinSnr = UiSpinnerDouble
        .builder(1000.0, 0.0, Integer.MAX_VALUE, 1).setFormat(df2).setCols(5).create();
    FormEntry feMinSnr = fe(TmtiConfProps.PROP_min_snr,
        "Min SNR", uiSpinnerMinSnr,
        "<html>Remove the PSM if all channels' summed SNR is less than the min SNR<br/>\n"
            + "(only for RAW file formats)");

    UiSpinnerInt uiSpinnerMinNtt = UiUtils.spinnerInt(0, 0, 1000, 1).setCols(5).create();
    FormEntry feMinNtt = mu.feb(uiSpinnerMinNtt).name(TmtiConfProps.PROP_min_ntt).label("Min NTT")
        .tooltip("Minimum allowed number of enzymatic termini").create();

    UiText uiTextProtExclude = UiUtils.uiTextBuilder().cols(10).text("none").create();
    FormEntry feProtExclude = fe(TmtiConfProps.PROP_prot_exclude,
        "Exclude proteins", uiTextProtExclude,
        "<html>Exclude proteins with the specified tag(s) at the beginning of the accession <br/>\n"
            + "number (e.g. none: no exclusion; sp|,tr| : exclude protein with sp| or tr|)");

    UiCombo uiComboUniquePep = UiUtils.createUiCombo(TmtiConfProps.COMBO_PEPTIDE_PROTEIN_UNIQUENESS.stream()
        .map(ComboValue::getValInUi).collect(Collectors.toList()));
    FormEntry feUniquePep = fe(TmtiConfProps.PROP_unique_pep,
        "Peptide-protein uniqueness", uiComboUniquePep,
        "<html>Unique only: use peptides that are unique or confidently assigned to a<br/>\n"
            + "single protein (or a single indistinguishable protein group) <br/>\n"
            + "<br/>\n"
            + "Unique+Razor: use 'unique plus razor' approach, with each shared <br/>\n"
            + "peptide assigned as razor to one protein (as classified by Philosopher <br/>\n"
            + "and defined in psm.tsv file) <br/>\n");

    UiCombo uiComboAggregationMethod = UiUtils.createUiCombo(TmtiConfProps.COMBO_AGGREGATION_METHOD.stream().map(ComboValue::getValInUi).collect(Collectors.toList()));
    FormEntry feAggregationMethod = fe(TmtiConfProps.PROP_aggregation_method, 
        "Aggregation method", uiComboAggregationMethod,
        "<html>Method to aggregate PSM abundances<br/>\n"
            + "Median: use median<br/>\n"
            + "Weighted: use precursor intensity-weighted abundances <br/>\n");

    UiCheck uiCheckBestPsm = new UiCheck("Best PSM", null, true);
    FormEntry feBestPsm = fe(TmtiConfProps.PROP_best_psm,
        "not-shown", uiCheckBestPsm,
        "<html>Keep the best PSM only (highest summed TMT intensity) among all <br/>\n"
            + "redundant PSMs within the same LC-MS run");

    UiCheck uiCheckPsmNorm = new UiCheck("PSM norm", null, false);
    FormEntry fePsmNorm = fe(TmtiConfProps.PROP_psm_norm, "not-shown", uiCheckPsmNorm,
        "Perform additional retention time-based normalization at the PSM level");

    UiCheck uiCheckOutlierRemoval = UiCheck.of("Outlier removal", true);
    FormEntry feOutlierRemoval = fe(TmtiConfProps.PROP_outlier_removal,
        "not-shown", uiCheckOutlierRemoval,
        // TMT-Integrator's PsmProcessor.removeOutlier, before the PSMs are collapsed
        "<html>Remove outlier PSM ratios before the PSMs are combined: in each channel, among the PSMs of one gene,<br/>\n"
            + "protein, peptide or site in one experiment (when there are at least 4), drop the ratios more than 1.5 times<br/>\n"
            + "the interquartile range below the first quartile or above the third quartile");

    UiCheck uiCheckAllowOverlabel = UiCheck.of("Allow overlabel", true);
    FormEntry feAllowOverlabel = fe(TmtiConfProps.PROP_allow_overlabel,
        "not-shown", uiCheckAllowOverlabel,
        "<html>Allow PSMs with TMT on S (when overlabeling on S was allowed in the database search)");

    UiCheck uiCheckAllowUnlabeled = UiCheck.of("Allow unlabeled", true);
    FormEntry feAllowUnlabeled = fe(TmtiConfProps.PROP_allow_unlabeled,
        "not-shown", uiCheckAllowUnlabeled,
        "<html>Allow peptides with unlabeled n-term (i.e. no TMT/iTRAQ label and no Acetyl at n-terminus)");

    UiSpinnerDouble uiSpinnerMinBestPepProb = UiSpinnerDouble
        .builder(0, 0, 1.0, 0.1).setFormat(df2).setCols(5).create();
    FormEntry feMaxPepProb = mu
        .feb(TmtiConfProps.PROP_max_pep_prob_thres, uiSpinnerMinBestPepProb)
        .label("Min best peptide probability").create();

    final FormGroup g = new FormGroup("Advanced options", 4);
    // The two uniqueness combo boxes are wide: Peptide-protein uniqueness follows the first, 16 px after it, so
    // that neither widens the number columns under them, and Exclude proteins, another filter on what counts,
    // follows them the same way.
    final JLabel labelUniquePep = feUniquePep.label();
    final JLabel labelProtExclude = feProtExclude.label();
    g.row(feUniqueGene, labelUniquePep, feUniquePep.comp, labelProtExclude, feProtExclude.comp);
    g.gapBefore(labelUniquePep, "para");
    g.gapBefore(labelProtExclude, "para");
    g.row(feMinPsmProb, feMinPurity, feMinPercent, feMinResolution);
    g.row(feMaxPepProb, feMinNtt, feAggregationMethod, feMinSnr);
    g.row(feBestPsm, fePsmNorm, feAllowOverlabel, feAllowUnlabeled, feOutlierRemoval);
    for (FormEntry fe : List.of(fePsmNorm, feAllowOverlabel, feAllowUnlabeled, feOutlierRemoval)) {
      g.gapBefore(fe.comp, "para");
    }
    return g;
  }

  /**
   * Ratio to abundance conversion, a box inside Advanced options before: the last group of the right column under the
   * table, under Hyperplexing and sharing its label column, with Use in it.
   */
  private FormGroup createGroupRatio() {
    JLabel labelUse = new JLabel("Use");
    UiRadio uiRadioMs1 = new UiRadio("MS1", null, true);
    UiRadio uiRadioMs2 = new UiRadio("MS2", null, false);
    uiRadioMs1.setToolTipText("Use MS1 precursor ion intensity in ratios to abundances conversion");
    uiRadioMs2.setToolTipText("Use MS2 summed TMT reporter ion intensity in ratios to abundances conversion");
    ButtonGroup bgMs = new ButtonGroup();
    bgMs.add(uiRadioMs1);
    bgMs.add(uiRadioMs2);
    uiRadioMs1.setName(TmtiConfProps.PROP_ms1_int);

    UiCheck uiCheckPrintRef = UiCheck.of("Print reference intensity", false);
    FormEntry fePrintRefInt = fe(TmtiConfProps.PROP_print_RefInt,
        "not-shown", uiCheckPrintRef,
        "<html>Print individual reference sample intensities");

    final FormGroup g = new FormGroup("Ratio to abundance conversion");
    g.row(FormGroup.label(labelUse), uiRadioMs1, uiRadioMs2, fePrintRefInt.comp);
    g.gapBefore(fePrintRefInt.comp, "para");
    return g;
  }

  /** PTMs, at the top of the right column under the table. */
  private FormGroup createGroupPtms() {
    DecimalFormat df2 = new DecimalFormat("#.##");

    uiSpinnerMinSiteProb = UiSpinnerDouble
        .builder(-1, -1, 1.0, 0.1).setFormat(df2).setCols(5).create();
    FormEntry feMinSiteProb = fe(TmtiConfProps.PROP_min_site_prob,
        "Min site probability", uiSpinnerMinSiteProb,
        "<html>site localization confidence threshold <br/>\n"
            + "-1: global <br/>\n"
            + "0: as determined by the search engine <br/>\n"
            + "above 0 (e.g., 0.75): min PTMProphet-rs site probability; a site is localized at or above it");

    // A list of mod tags, which fills the column: five built-in workflows set S(79.9663),T(79.9663),Y(79.9663).
    uiTextModTag = FieldWidth.set(UiUtils.uiTextBuilder().cols(10).text("none").create(), FieldWidth.FILL);
    FormEntry feModTag = fe(TmtiConfProps.PROP_mod_tag,
        "Mod tag", uiTextModTag,
        "<html>PTM tag for generating PTM-specific reports <br/>\n"
            + "none: global data<br/>\n"
            + "S(79.9663),T(79.9663),Y(79.9663): phospho<br/>\n"
            + "K(114.0429),K(343.2059): ubiquitin<br/>\n"
            + "On a residue with a fixed mod, the whole mass psm.tsv reports, e.g. K(343.2059) for GG on TMT-labelled K");

    UiCheck uiCheckGlycanComposition = new UiCheck("Use Glycan compositions", null, false);
    FormEntry feGlycoComposition = fe(TmtiConfProps.PROP_use_glycan_composition,
            "not-shown", uiCheckGlycanComposition,
            "<html>For multi-mass report, index by glycan composition instead of mass to separate<br/>\n"
                    + "isomeric glycan compositions. Requires glycan assignment from PTM-Shepherd. <br/>\n");

    final FormGroup g = new FormGroup("PTMs");
    // the mod tag editor's button right after the field it fills
    g.row(feModTag, ModTagButton.forField(ModTagTool.TMT_INTEGRATOR, uiTextModTag));
    // the check box at the label column, as Basic options' check boxes are
    g.row(feGlycoComposition.comp);
    g.row(feMinSiteProb);
    return g;
  }

  /**
   * Hyperplexing, under PTMs, sharing their label column: the light, medium and heavy mass deltas, each a free-text
   * list that fills the row, as the "Multiplexed DIA" labels of FragDIA's panel do.
   */
  private FormGroup createGroupHyperplexing() {
    String massDeltaTooltip = "String description of mass deltas. A-Z for amino acids, n for N-terminus, c for C-terminus, and * for any amino acids.";

    uiTextHyperLight = FieldWidth.set(UiUtils.uiTextBuilder().cols(40).create(), FieldWidth.FILL);
    uiTextHyperMedium = FieldWidth.set(UiUtils.uiTextBuilder().cols(40).create(), FieldWidth.FILL);
    uiTextHyperHeavy = FieldWidth.set(UiUtils.uiTextBuilder().cols(40).create(), FieldWidth.FILL);

    FormEntry feLight = fe("tmtintegrator.hyper_light", "Light", uiTextHyperLight, massDeltaTooltip);
    FormEntry feMedium = fe("tmtintegrator.hyper_medium", "Medium", uiTextHyperMedium, massDeltaTooltip);
    FormEntry feHeavy = fe("tmtintegrator.hyper_heavy", "Heavy", uiTextHyperHeavy, massDeltaTooltip);

    final FormGroup g = new FormGroup("Hyperplexing");
    g.row(feLight);
    g.row(feMedium);
    g.row(feHeavy);
    return g;
  }

  public int getHyperplexLabelCount() {
    int count = 0;
    if (!getHyperLight().isEmpty()) count++;
    if (!getHyperMedium().isEmpty()) count++;
    if (!getHyperHeavy().isEmpty()) count++;
    return count;
  }

  public boolean isHyperplexing() {
    return getHyperplexLabelCount() >= 2;
  }

  public String getHyperLight() {
    return uiTextHyperLight.getNonGhostText().trim();
  }

  public String getHyperMedium() {
    return uiTextHyperMedium.getNonGhostText().trim();
  }

  public String getHyperHeavy() {
    return uiTextHyperHeavy.getNonGhostText().trim();
  }

  public String getRefTag() {
    return unifyAnnotationSampleName(uiTextRefTag.getNonGhostText());
  }

  private static FormEntry fe(String name, String label, JComponent comp, String tooltip) {
    return new FormEntry(name, label, comp, tooltip);
  }

  public QuantLabel getSelectedLabel() {
    String name  = (String) uiComboLabelNames.getSelectedItem();
    Optional<QuantLabel> label = QuantLabel.LABELS.stream()
        .filter(ql -> ql.getName().equalsIgnoreCase(name)).findFirst();
    if (!label.isPresent()) {
      throw new IllegalStateException("Unknown label name in combo box: " + name);
    }
    return label.get();
  }

  private void updateUiOnCheckRunStateChange(boolean isRun) {
    enablementMapping.put(pContent, isRun);
    updateEnabledStatus(pContent, isRun);
  }

  public int getNumChannels() {
    return getSelectedLabel().getReagentNames().size();
  }

  public Map<LcmsFileGroup, Path> getAnnotations(Path wd, boolean isDryRun) {
    ArrayList<ExpNameToAnnotationFile> annotations = tmtAnnotationTable.fetchModel()
        .dataCopy();
    List<String> hyperplexLabels = getHyperplexingLabels();
    Map<LcmsFileGroup, Path> map = new TreeMap<>();
    for (ExpNameToAnnotationFile row : annotations) {
      Path p;
      if (row.getPath().contentEquals(STRING_NO_PATH_SET)) {
        try {
          p = generateDummyAnnotationFile(wd, row.expName, getSelectedLabel(), isDryRun, hyperplexLabels);
        } catch (Exception ex) {
          SwingUtils.showErrorDialogWithStacktrace(ex, this);
          return new TreeMap<>();
        }
      } else {
        p = Paths.get(row.getPath());
        if (!Files.exists(p) || !Files.isRegularFile(p) || !Files.isReadable(p)) {
          SwingUtils.showErrorDialog(this, "Annotation file not found or not readable: " + p, "Annotation file not found");
          return new TreeMap<>();
        }
      }

      row.setPath(p.toAbsolutePath().normalize().toString());
      map.put(new LcmsFileGroup(row.expName, new ArrayList<>(row.lcmsFiles)), p);
    }

    return map;
  }

  private List<String> getHyperplexingLabels() {
    List<String> labels = new ArrayList<>();
    if (isHyperplexing()) {
      if (!getHyperLight().isEmpty()) {
        labels.add("light");
      }
      if (!getHyperMedium().isEmpty()) {
        labels.add("medium");
      }
      if (!getHyperHeavy().isEmpty()) {
        labels.add("heavy");
      }
    }
    return labels;
  }

  private Path generateDummyAnnotationFile(Path outDir, String experimentName, QuantLabel quantLabel, boolean isDryRun, List<String> hyperplexLabels) throws Exception {
    Path p = outDir.resolve(experimentName).resolve(experimentName + "_annotation.txt");

    if (!isDryRun) {
      Files.createDirectories(outDir.resolve(experimentName));
      BufferedWriter bw = Files.newBufferedWriter(p);
      if (hyperplexLabels.isEmpty()) {
        for (String s : quantLabel.getReagentNames()) {
          bw.write(String.format("%s %s_%s\n", s, experimentName, s));
        }
      } else {
        for (String label : hyperplexLabels) {
          for (String s : quantLabel.getReagentNames()) {
            bw.write(String.format("%s_%s %s_%s_%s\n", label, s, label, experimentName, s));
          }
        }
      }
      bw.close();
    }

    return p;
  }

  public String getQuantLevel() {
    return uiComboQuantLevel.asString();
  }

  public int getTolerance() {
    return uiSpinnerTolerance.getActualValue();
  }

  public double getMinprob() {
    return uiSpinnerMinPsmProb.getActualValue();
  }

  public double getPurity() {
    return uiSpinnerMinPurity.getActualValue();
  }
  public String getModTag() { return uiTextModTag.getNonGhostText(); }

  public double getMinSiteProb() { return uiSpinnerMinSiteProb.getActualValue(); }

  public double getMinIntensityPercent() {
    return uiSpinnerMinPercent.getActualValue();
  }

  public int getMinResolution() {
    return uiSpinnerMinResolution.getActualValue();
  }

  public double getMinSnr() {
    return uiSpinnerMinSnr.getActualValue();
  }

  public static class TmtAnnotationValidationException extends Exception {

    public TmtAnnotationValidationException(String message) {
      super(message);
    }

    public TmtAnnotationValidationException(String message, Throwable cause) {
      super(message, cause);
    }

    public TmtAnnotationValidationException(Throwable cause) {
      super(cause);
    }
  }

  public static List<QuantLabelAnnotation> parseTmtAnnotationFile(File file)
      throws IOException {
    String encoding = UniversalDetector.detectCharset(file);
    if (encoding == null) {
      throw new IOException("Cannot detect the encoding of " + file.getAbsolutePath());
    }

    Charset charset;
    try {
      charset = Charset.forName(encoding);
    } catch (Exception ex) {
      throw new IOException("Do not support the encoding (" + encoding + ") of  " + file.getAbsolutePath());
    }

    List<String> lines = Files.readAllLines(file.toPath(), charset).stream()
        .filter(l -> !StringUtils.isNullOrWhitespace(l)).collect(Collectors.toList());

    List<QuantLabelAnnotation> annotations = new ArrayList<>();
    for (String line : lines) {
      line = line.trim();
      if (StringUtils.isNullOrWhitespace(line))
        continue;
      String[] split = line.split("\\s+");
      if (split.length == 2) {
        annotations.add(new QuantLabelAnnotation(split[0].trim(), split[1]));
      } else {
        throw new RuntimeException("Invalid line in annotation file " + file.getAbsoluteFile() + ": " + line);
      }
    }
    return annotations;
  }

  // Same as the hyperplexing prefixes that IonQuant accepts in annotation files, e.g. light_126.
  private static final String[] HYPERPLEX_ANNOTATION_PREFIXES = {"light_", "medium_", "heavy_"};

  private static String getHyperplexAnnotationPrefix(String label) {
    for (String prefix : HYPERPLEX_ANNOTATION_PREFIXES) {
      if (label.toLowerCase().startsWith(prefix)) {
        return prefix;
      }
    }
    return "";
  }

  // TMT-Integrator takes the first 18 channels of a TMT-35 plex as TMTpro, the other 17 as deuterated (see TmtiConfig.write).
  private static final int TMT35_TMTPRO_CHANNELS = 18;

  /**
   * Finds reference tags that more than one sample name contains within one subplex of an
   * annotation file, which makes TMT-Integrator stop with "There are more than one ...".
   * As in TMT-Integrator, a subplex has the tag light, medium or heavy (with hyperplexing),
   * then the ref tag, then D for the deuterated TMT-35 channels; matching is case-sensitive.
   *
   * @param reagentNames the reagent names of the selected label type, in channel order
   * @return each repeated tag, mapped to the annotations whose sample names contain it
   */
  public static Map<String, List<QuantLabelAnnotation>> findRepeatedRefTags(
      List<QuantLabelAnnotation> annotations, List<String> reagentNames, String refTag, boolean isTmt35) {
    Map<String, List<QuantLabelAnnotation>> matches = new LinkedHashMap<>();
    for (QuantLabelAnnotation a : annotations) {
      String prefix = getHyperplexAnnotationPrefix(a.getLabel());
      String hyperplexLabel = prefix.isEmpty() ? "" : prefix.substring(0, prefix.length() - 1);
      String reagent = a.getLabel().substring(prefix.length());
      // IonQuant places each channel by its reagent name, ignoring case, so psm.tsv follows reagentNames.
      boolean deuterated = isTmt35 && IntStream.range(TMT35_TMTPRO_CHANNELS, reagentNames.size())
          .anyMatch(i -> reagentNames.get(i).equalsIgnoreCase(reagent));
      String tag = hyperplexLabel + refTag + (deuterated ? TmtiConfig.REF_D_SUFFIX : "");
      if (a.getSample().contains(tag)) {
        matches.computeIfAbsent(tag, k -> new ArrayList<>()).add(a);
      }
    }
    matches.values().removeIf(matching -> matching.size() < 2);
    return matches;
  }

  static QuantLabel validateAnnotations(List<QuantLabelAnnotation> annoations)
      throws TmtAnnotationValidationException {

    // A hyperplexing annotation file has the reagent names of one label type once for each of light_, medium_, and heavy_.
    Map<String, List<String>> reagentNamesByPrefix = new LinkedHashMap<>();
    for (QuantLabelAnnotation qla : annoations) {
      String prefix = getHyperplexAnnotationPrefix(qla.getLabel());
      reagentNamesByPrefix.computeIfAbsent(prefix, k -> new ArrayList<>()).add(qla.getLabel().substring(prefix.length()));
    }
    if (reagentNamesByPrefix.size() > 1 && reagentNamesByPrefix.containsKey("")) {
      throw new TmtAnnotationValidationException("Some labeling reagent names in given annotations have\n"
          + "a hyperplexing prefix (light_, medium_, or heavy_), but these do not:\n"
          + String.join(", ", reagentNamesByPrefix.get("")));
    }
    if (reagentNamesByPrefix.size() == 1 && !reagentNamesByPrefix.containsKey("")) {
      throw new TmtAnnotationValidationException("Hyperplexing needs annotations for at least two of\n"
          + "light_, medium_, and heavy_, but given annotations only have " + reagentNamesByPrefix.keySet().iterator().next() + ".");
    }

    List<QuantLabel> matching = QuantLabel.LABELS.stream()
        .filter(ql -> !reagentNamesByPrefix.isEmpty() && reagentNamesByPrefix.values().stream()
            .allMatch(reagentNames -> ql.getReagentNames().size() == reagentNames.size() && ql.getReagentNames().containsAll(reagentNames)))
        .collect(Collectors.toList());
    if (matching.isEmpty()) {
      Set<String> knownLabelNames = QuantLabel.LABELS.stream()
          .flatMap(ql -> ql.getReagentNames().stream())
          .collect(Collectors.toSet());
      String unknownLabelNames = annoations.stream()
          .filter(qla -> !knownLabelNames.contains(qla.getLabel().substring(getHyperplexAnnotationPrefix(qla.getLabel()).length())))
          .map(QuantLabelAnnotation::getLabel).distinct().collect(Collectors.joining(", "));
      boolean isHyperplexing = !reagentNamesByPrefix.isEmpty() && !reagentNamesByPrefix.containsKey("");
      throw new TmtAnnotationValidationException("No known quant label types match labeling\n"
          + "reagent names in given annotations."
          + (isHyperplexing ? ("\nFor hyperplexing, each of " + String.join(", ", reagentNamesByPrefix.keySet()) + "\nneeds all reagent names of the same label type.") : "")
          + (unknownLabelNames.isEmpty() ? "" : ("\nUnknown label names: " + unknownLabelNames)));
    }
    if (matching.size() > 1) {
      log.warn("Multiple known quant label types match labeling\n"
          + "reagent names in given annotations:\n" + matching.stream()
          .map(QuantLabel::getName).collect(Collectors.joining(", ")));
    }
    return matching.get(0);
  }

  /** Whether isobaric quantification runs: checked, and not ruled out by input other than DDA. */
  public boolean isRun() {
    return SwingUtils.isEnabledAndChecked(checkRun) && gate.problem() == null;
  }

  public int getIntensityExtractionTool() {
    return uiComboIntensityExtractionTool.getSelectedIndex();
  }

  @Subscribe(sticky = true, threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigTmtI m) {
    gate.setProblem(m.isValid() ? null : UNAVAILABLE_WITHOUT_DDA);
  }

  @Subscribe(threadMode =  ThreadMode.MAIN_ORDERED)
  public void on(MessageLcmsFilesList m) {
    if (m.type == MessageType.REQUEST)
      return;

    final Map<String, ExpNameToAnnotationFile> oldRows = tmtAnnotationTable.fetchModel().dataCopy().stream()
        .collect(Collectors.toMap(row -> row.expName, row -> row));

    // newly added files need to be added to corresponding rows
    Map<String, List<InputLcmsFile>> filesByExp = m.files.stream()
        .collect(Collectors.groupingBy(InputLcmsFile::getGroup));
    List<ExpNameToAnnotationFile> newRows = new ArrayList<>();

    try {
      for (Entry<String, List<InputLcmsFile>> e : filesByExp.entrySet()) {
        String expName = e.getKey();
        List<InputLcmsFile> files = e.getValue();
        ExpNameToAnnotationFile newRow = new ExpNameToAnnotationFile(expName, files,
            STRING_NO_PATH_SET);
        ExpNameToAnnotationFile oldRow = oldRows.get(expName);
        if (oldRow != null) {
          newRow.setPath(oldRow.getPath());
        } else {
          // maybe there already is annotation.txt file?
          List<Path> fileDirs = Seq.seq(e.getValue())
              .map(lcms -> lcms.getPath().toAbsolutePath().getParent()).distinct().toList();
          if (fileDirs.size() == 1) {
            // only if all files are in the same directory, we'll try to auto-detect annotations file
            List<Path> annotations = Files.list(fileDirs.get(0))
                .filter(p -> p.getFileName().toString().endsWith("annotation.txt"))
                .collect(Collectors.toList());
            if (annotations.size()
                == 1) {// this is in case the predicate is changed such that it can match multiple files
              newRow.setPath(annotations.get(0).toString());
            }
          }
        }
        newRows.add(newRow);
      }
    } catch (Exception e) {
      log.debug("Something happened while processing LCMS files events in TMTi", e);
    }

    tmtAnnotationTable.fetchModel().dataClear();
    tmtAnnotationTable.fetchModel().dataAddAll(newRows);

  }

  private Path computePlexDir(String expName, Set<InputLcmsFile> lcmsFiles) {
    List<Path> dirs = lcmsFiles.stream().map(f -> f.getPath().toAbsolutePath().getParent()).distinct()
        .collect(Collectors.toList());
    if (dirs.size() > 1) {
      String m = String
          .format("Not all LCMS files in experiment '%s' are in the same folder.\n"
                  + "All LCMS files from the same plex should be in one directory:\n"
                  + "%s",
              expName,
              lcmsFiles.stream().map(f -> f.getPath().toString()).collect(Collectors.joining("\n")));
      SwingUtils.showWarningDialog(this, m, "Not all LCMS files in same dir");
      return null;
    }
    Path saveDir = null;
    if (dirs.size() == 1) {
      saveDir = dirs.get(0);
    } else {
      log.error("There were no LCMS files in the experiment for TMT annotation file selection. Should not happen, report to developers.");
      return null;
    }
    return saveDir;
  }

  public void actionBrowse(ActionEvent e) {
    int modelRow = Integer.parseInt( e.getActionCommand() );
    log.debug("Browse action running in TMT, model row number: {}", modelRow);
    final ExpNameToAnnotationFile row = tmtAnnotationTable.fetchModel().dataGet(modelRow);

    Path expDir = computePlexDir(row.getExpName(), row.lcmsFiles);
    if (expDir == null) {
      log.error("No LCMS files in experiment '{}' when browsing for TMT annotation file. Should not happen", row.getExpName());
      return;
    }

    JFileChooser fc = new JFileChooser();
    fc.setAcceptAllFileFilterUsed(true);
    fc.setMultiSelectionEnabled(false);
    Optional<Path> exisitngFile = Stream
        .of(row.path,
            expDir.toString(),
            ThisAppProps.load(PROP_LAST_ANNOTATION_PATH),
            ThisAppProps.load(ThisAppProps.PROP_LCMS_FILES_IN))
        .map(path -> {
          try {
            return StringUtils.isNullOrWhitespace(path) ? null : Paths.get(path);
          } catch (Exception ignore) {
            return null;
          }
        })
        .filter(Objects::nonNull).filter(path -> Files.exists(path))
        .findFirst();

    exisitngFile.ifPresent(path -> fc.setCurrentDirectory(path.toFile()));
    if (exisitngFile.isPresent() && Files.isRegularFile(exisitngFile.get())) {
      fc.setSelectedFile(exisitngFile.get().toFile());
    }

    fc.setFileFilter(new javax.swing.filechooser.FileFilter() {
      @Override
      public boolean accept(File f) {
        try {
          return Files.isDirectory(f.toPath()) || f.toPath().getFileName().toString().endsWith("annotation.txt");
        } catch (Exception ignore) {
          return false;
        }
      }

      @Override
      public String getDescription() {
        return "Only *annotation.txt files are allowed";
      }
    });

    final int answer = fc.showDialog(TmtiPanel.this.scrollPaneTmtTable, "Select");
    if (JOptionPane.OK_OPTION == answer) {
      File selectedFile = fc.getSelectedFile();
      List<QuantLabelAnnotation> annotations;
      QuantLabel matchingLabel;
      try {
        annotations = parseTmtAnnotationFile(selectedFile);
        // skip validation if "custom" label has been selected, as it is allowed not to match the hardcoded channel names and plex
        String labelName = (String) uiComboLabelNames.getSelectedItem();
        if (labelName.equals(QuantLabel.CUSTOM_LABEL_NAME)) {
          matchingLabel = QuantLabel.getCustomQuantLabel(QuantLabel.LABELS);
          if (matchingLabel == null) {
            throw new TmtAnnotationValidationException("Error getting Custom label internally, please contact the developers.");
          }
        }
        else {
          matchingLabel = validateAnnotations(annotations);
        }
      } catch (TmtAnnotationValidationException | IOException ex) {
        SwingUtils.showErrorDialogWithStacktrace(ex, TmtiPanel.this.scrollPaneTmtTable, false);
        return;
      }

      if (getIntensityExtractionTool() == 1 && !expDir.equals(selectedFile.toPath().toAbsolutePath().getParent())) {
        String m = String.format(
            "Philosopher requires the annotation file to be\n"
                + "in the same directory as corresponding LCMS files.\n"
                + "Please select or create a file in: %s\n or switch to IonQuant for the intensity extraction method", expDir);
        SwingUtils.showWarningDialog(this, m, "Bad annotation file path");
        return;
      }

      // maybe update selected Label Type (aka number of channels)?
      if (!getSelectedLabel().getName().equalsIgnoreCase(matchingLabel.getName())) {
        int confirmation = SwingUtils.showConfirmDialog(TmtiPanel.this,
            new JLabel(String.format("<html>Loaded file looks to be for %s.<br/>\n"
                + "Load configuration preset for that label?", matchingLabel.getName())));
        if (JOptionPane.OK_OPTION == confirmation) {
          log.debug("User selected to load config preset for known label");
          uiComboLabelNames.setSelectedItem(matchingLabel.getName());
        }
      }

      // copy the file
      Path selectedPath = selectedFile.toPath();
      Path dest = expDir.resolve(selectedPath.getFileName());
      if (!selectedPath.toAbsolutePath().getParent().equals(expDir)) {
        try {
          Files.copy(selectedPath, dest, StandardCopyOption.REPLACE_EXISTING);
        } catch (IOException ex) {
          throw new IllegalStateException(ex);
        }
      }

      // save the path
      ThisAppProps.save(PROP_LAST_ANNOTATION_PATH, selectedFile);

      row.setPath(dest.toString());
      tmtAnnotationTable.fetchModel().fireTableDataChanged();
    }
  }

  /**
   * The file an annotation chosen to be saved as {@code selected} is written to: {@code selected} itself when its name
   * ends in annotation.txt, which the file chooser and the search for annotation files accept, else with .txt or
   * _annotation.txt added.
   */
  static Path annotationFile(Path selected) {
    final String name = selected.getFileName().toString();
    if (name.endsWith("annotation.txt")) {
      return selected;
    }
    return Paths.get(selected.toAbsolutePath() + (name.endsWith("annotation") ? ".txt" : "_annotation.txt"));
  }

  public void actionEditCreate(ActionEvent e) {
    int modelRowIndex = Integer.parseInt( e.getActionCommand() );
    log.debug("Create action running in TMT, model row number: {}", modelRowIndex);
    ExpNameToAnnotationFile row = tmtAnnotationTable.fetchModel().dataGet(modelRowIndex);
    String pathInRow = row.getPath();

    Path saveDir = computePlexDir(row.getExpName(), row.lcmsFiles);
    if (saveDir == null) {
      log.error("computePlexDir returned null");
      return;
    }

    Path existingPath = null;
    try {
      if (Files.exists(Paths.get(pathInRow))) existingPath = Paths.get(pathInRow);
    } catch (Exception ignore) {}

    List<QuantLabelAnnotation> quantLabelAnnotations = null;
    if (existingPath != null) {
      try {
        quantLabelAnnotations = parseTmtAnnotationFile(existingPath.toFile());
      } catch (IOException ex) {
        log.warn("Could not parse annotation file", ex);
      }
    }

    JFrame parent = SwingUtils.findParentFrame(TmtiPanel.this);
    String labelName = (String) uiComboLabelNames.getSelectedItem();
    QuantLabelAnnotationDialog d = new QuantLabelAnnotationDialog(parent, row, labelName, quantLabelAnnotations);
    log.debug("Dialog table model:\n{}", d.getModel().dataCopy().stream()
        .map(QuantLabelAnnotation::toString).collect(Collectors.joining("\n")));
    d.setVisible(true);
    if (d.getDialogResult() != JOptionPane.OK_OPTION) {
      return;
    }

    // get new data
    ArrayList<QuantLabelAnnotation> userAnnotations = d.getModel().dataCopy();

    // select path to save file to
    Path selectedPath = null;
    Path savePath = null;

    // ask user
    while (selectedPath == null) {
      JFileChooser fc = new JFileChooser();
      fc.setDialogTitle("Save annotation to a file");
      String suggestedPath = Stream
          .of(existingPath != null ? saveDir.resolve(existingPath.getFileName()).toString() : saveDir.toString(),
              ThisAppProps.load(TmtiPanel.PROP_LAST_ANNOTATION_PATH),
              ThisAppProps.load(ThisAppProps.PROP_LCMS_FILES_IN))
          .filter(Objects::nonNull).findFirst().orElse(null);
      FileChooserUtils.setPath(fc, suggestedPath);
      fc.setCurrentDirectory(Paths.get(suggestedPath).toFile());

      fc.setFileFilter(new javax.swing.filechooser.FileFilter() {
        @Override
        public boolean accept(File f) {
          return Files.isDirectory(f.toPath()) || f.toPath().getFileName().toString().endsWith("annotation.txt");
        }

        @Override
        public String getDescription() {
          return "Only *annotation.txt files are allowed";
        }
      });

      int userSelection = fc.showSaveDialog(parent);
      if (JFileChooser.APPROVE_OPTION == userSelection) {
        selectedPath = fc.getSelectedFile().toPath();
        if (getIntensityExtractionTool() == 1 && !selectedPath.toAbsolutePath().getParent().equals(saveDir)) {
          String msg = "<html>Philosopher requires annotation files to be saved<br/>\n"
              + "in the same directory as LCMS files for that plex. Please save the file in:<br/>\n<br/>\n" + saveDir + "\n"
              + "or switch to IonQuant for the intensity extraction method.";
          String htmlMsg = SwingUtils.makeHtml(msg);

          SwingUtils.showWarningDialog(this,
              htmlMsg,
              "Select different location");
          selectedPath = null;
          continue;
        }
        log.debug("User selected to save annotattion in file: {}", selectedPath);
      } else {
        log.debug("User selected NOT to save annotattion in file");
        return; // user chose not to save file
      }

      selectedPath = annotationFile(selectedPath);

      // ask about overwriting
      if (Files.exists(selectedPath)) {
        int answer = SwingUtils.showConfirmDialog(parent, new JLabel("<html>Overwrite existing file?<br/>\n"
            + selectedPath));
        if (JOptionPane.NO_OPTION == answer) {
          continue;
        }
        if (JOptionPane.CANCEL_OPTION == answer) {
          break;
        }
        if (JOptionPane.OK_OPTION == answer) {
          try {
            Files.deleteIfExists(selectedPath);
            savePath = selectedPath;
          } catch (IOException ex) {
            SwingUtils.showErrorDialogWithStacktrace(ex, parent);
            log.warn("Something happened while deleting file", ex);
          }

        }
      } else {
        savePath = selectedPath;
      }
    }

    if (savePath == null) {
      log.debug("User chose not to select or not to overwrite annotation file");
      return;
    }

    // write file
    List<String> userAnnotationsList = userAnnotations.stream()
        .map(qla -> qla.getLabel() + " " + qla.getSample())
        .collect(Collectors.toList());
    try {
      Files.write(savePath, userAnnotationsList, StandardOpenOption.CREATE_NEW);
      ThisAppProps.save(PROP_LAST_ANNOTATION_PATH, savePath.toFile());
    } catch (IOException ex) {
      SwingUtils.showErrorDialogWithStacktrace(ex, parent);
    }

    row.setPath(savePath.toString());
    //tmtAnnotationTable.fetchModel().dataSet(modelRowIndex, row);
    tmtAnnotationTable.fetchModel().fireTableDataChanged();
  }

  private static List<String> tryReadFileFully(String path) {
    try {
      return Files.readAllLines(Paths.get(path), StandardCharsets.UTF_8);
    } catch (Exception e) {
      log.warn("Could not fully read file", e);
    }
    return null;
  }

  public Map<String, String> formToConfig(String pathOutput, QuantLabel quantLabel) {
    Map<String, String> map = SwingUtils.valuesGet(this, null);
    final TreeMap<String, String> mapConv = new TreeMap<>();
    map.forEach((k, v) ->
    {
      String prop = StringUtils.afterLastDot(k);
      if (!TmtiConfProps.PROPS.contains(prop)) {
        return; // skip values that are not officially supported in config file
      }
      if (prop.contentEquals("mod_tag")) {
        String t = CONVERT_TO_FILE.getOrDefault(prop, Function.identity()).apply(v);
        mapConv.put(prop, t.isEmpty() ? "none" : t);
      } else if (prop.contentEquals(TmtiConfProps.PROP_ref_tag)) {
        mapConv.put(prop, unifyAnnotationSampleName(CONVERT_TO_FILE.getOrDefault(prop, Function.identity()).apply(v)));
      } else if (prop.contentEquals(TmtiConfProps.PROP_channel_num)) {
        // TMT-I only needs the channel_num, but multiple tags may have the same number so we save the label_type to workflow file instead
        // of channel num. Get the channel num from the QuantLabel for the TMT-I config
        mapConv.put(TmtiConfProps.PROP_channel_num, String.format("%d", quantLabel.getReagentNames().size()));
        mapConv.put(TmtiConfProps.PROP_label_masses, labelModMap.containsKey(quantLabel.getName()) ? Joiner.on(",").join(labelModMap.get(quantLabel.getName())) : "0");
      } else {
        mapConv.put(prop, CONVERT_TO_FILE.getOrDefault(prop, Function.identity()).apply(v));
      }
    });

    mapConv.put("output", pathOutput);
    if (getSelectedLabel().getName().contentEquals("TMT-35")) {
      mapConv.put("is_tmt_35", "true");
    } else {
      mapConv.put("is_tmt_35", "false");
    }

    if (isHyperplexing()) {
      mapConv.put("is_hyperplexing", "true");
      mapConv.put("hyper_light_active", !getHyperLight().isEmpty() ? "true" : "false");
      mapConv.put("hyper_medium_active", !getHyperMedium().isEmpty() ? "true" : "false");
      mapConv.put("hyper_heavy_active", !getHyperHeavy().isEmpty() ? "true" : "false");
    } else {
      mapConv.put("is_hyperplexing", "false");
    }

    return mapConv;
  }

  public void writeConfig(Writer w, Map<String, String> map) {
    try {
      TmtiConfig.write(map, w);
    } catch (IOException e) {
      log.error("Error writing TMT-Integrator config", e);
      throw new IllegalStateException(e);
    }
  }
}
