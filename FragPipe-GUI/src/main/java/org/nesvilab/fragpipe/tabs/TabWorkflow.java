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

package org.nesvilab.fragpipe.tabs;

import com.formdev.flatlaf.ui.FlatUIUtils;
import com.formdev.flatlaf.util.UIScale;
import net.miginfocom.layout.CC;
import org.apache.commons.io.FileUtils;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.HeadlessStep.BadInputException;
import org.nesvilab.fragpipe.Version;
import org.nesvilab.fragpipe.api.*;
import org.nesvilab.fragpipe.cmd.CmdMsfragger;
import org.nesvilab.fragpipe.dialogs.SetExpDialog;
import org.nesvilab.fragpipe.dialogs.SetRepDialog;
import org.nesvilab.fragpipe.messages.*;
import org.nesvilab.fragpipe.messages.MessageLcmsGroupAction.Type;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.tools.diann.DiannPanel;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracerOutput;
import org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabel;
import org.nesvilab.fragpipe.util.SDRFtable;
import org.nesvilab.utils.*;
import org.nesvilab.utils.swing.*;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import javax.swing.*;
import javax.swing.event.PopupMenuEvent;
import javax.swing.event.PopupMenuListener;
import javax.swing.event.TableModelEvent;
import javax.swing.filechooser.FileNameExtensionFilter;
import javax.swing.table.DefaultTableModel;
import javax.swing.table.TableColumn;
import java.awt.*;
import java.awt.event.ActionEvent;
import java.awt.event.ActionListener;
import java.awt.event.ComponentAdapter;
import java.awt.event.ComponentEvent;
import java.io.File;
import java.io.FileNotFoundException;
import java.io.IOError;
import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.Charset;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.nio.file.FileVisitResult;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.SimpleFileVisitor;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.*;
import java.util.List;
import java.util.Map.Entry;
import java.util.concurrent.ConcurrentLinkedDeque;
import java.util.function.BiFunction;
import java.util.function.Consumer;
import java.util.function.Predicate;
import java.util.function.Supplier;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.nesvilab.fragpipe.Fragpipe.*;
import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;

public class TabWorkflow extends JPanelWithEnablement {

  private static final Logger log = LoggerFactory.getLogger(TabWorkflow.class);
  private final MigUtils mu = MigUtils.get();
  private JButton btnFilesRemove;
  private JButton btnFilesClear;
  public static final String TAB_PREFIX = "workflow.";
  public static final String manifestExt = ".fp-manifest";
  public static final String sdrfExt = "sdrf.tsv";
  public static final String workflowExt = ".workflow";
  public static final int maxProcessors = 128;

  private SimpleETable tableRawFiles;
  private UniqueLcmsFilesTableModel tableModelRawFiles;
  private FileDrop tableRawFilesFileDrop;
  private JScrollPane scrollPaneRawFiles;
  private JButton btnGroupsConsecutiveExperiment;
  private JButton btnGroupsConsecutiveBioreplicate;
  private JButton btnGroupsConsecutiveBioreplicateByExperiment;
  private JButton btnGroupsByParentDir;
  private JButton btnGroupsByFilename;
  private JButton btnSetExp;
  private JButton btnSetRep;
  private JButton btnSetDda;
  private JButton btnSetDia;
  private JButton btnSetGpfDia;
  private JButton btnSetDiaQuant;
  private JButton btnSetDiaLib;
  private JButton btnSetDdaPlus;
  private JButton btnGroupsClearExperiment;
  private JButton btnGroupsClearBioreplicate;
  private JButton btnManifestSave;
  private JButton btnManifestLoad;
  private JLabel numSelectedFilesLabel;
  /** How the data types of the files last added were chosen ({@link #showDataTypeSummary}), after the count of files. */
  final JLabel dataTypeSummaryLabel = new JLabel() {
    @Override
    public Dimension getMinimumSize() { // cut at its end in a narrow window; its tooltip has the full text
      return new Dimension(0, super.getMinimumSize().height);
    }
  };
  /**
   * Whether files added in the GUI get their data types from their contents ({@link #detectDataTypes}). Unnamed, so
   * that no workflow and no UI cache holds it: it is saved on this computer ({@link #isDetectingDataTypes}).
   */
  final UiCheck checkDetectDataTypes = new UiCheck("Detect data types from file contents", null, isDetectingDataTypes());
  UiSpinnerInt uiSpinnerRam;
  UiSpinnerInt uiSpinnerThreads;
  public Map<String, PropsFile> workflows;
  private UiCombo uiComboWorkflows;
  public static final String PROP_WORKFLOW_DESC = "workflow.description";
  public static final String PROP_WORKFLOW_SAVED_WITH_VER = "workflow.saved-with-ver";
  public static final String PROP_WORKFLOW_SAVEDIR = "workflow.last-save-dir";
  private HtmlStyledJEditorPane epWorkflowsDesc;
  /** The groups of the three cards, which share one label column. */
  private FormGroup groupWorkflows;
  private FormGroup groupOptions;
  private FormGroup groupLcmsFiles;
  /**
   * The dropdown entry and description of the workflow the tabs last loaded, put back when the workflow picked after it
   * is not loaded: picking it has already shown its name and description. No entry until a workflow has loaded.
   */
  private Object loadedWorkflowItem;
  private String loadedWorkflowDesc = "";
  /** Set while the dropdown is put back to the loaded workflow, which loads nothing. */
  private boolean restoringLoadedWorkflow;

  private static final Set<String> builtInWorkflows = new HashSet<>(); // this list also include renamed and deleted ones.

  static {
    builtInWorkflows.add("common-mass-offsets");
    builtInWorkflows.add("Common-mass-offsets");
    builtInWorkflows.add("glyco-N-open-Hybrid");
    builtInWorkflows.add("Labile_phospho");
    builtInWorkflows.add("TMT10-MS3");
    builtInWorkflows.add("Default");
    builtInWorkflows.add("glyco-N-TMT");
    builtInWorkflows.add("LFQ");
    builtInWorkflows.add("TMT10-MS3-phospho");
    builtInWorkflows.add("DIA-MSFragger_SpecLib");
    builtInWorkflows.add("glyco-O-HCD");
    builtInWorkflows.add("LFQ-MBR");
    builtInWorkflows.add("TMT10-phospho");
    builtInWorkflows.add("DIA-Umpire_SpecLib");
    builtInWorkflows.add("glyco-O-Hybrid");
    builtInWorkflows.add("Nonspecific-HLA");
    builtInWorkflows.add("TMT10-phospho-bridge");
    builtInWorkflows.add("glyco-N-HCD");
    builtInWorkflows.add("glyco-O-open-HCD");
    builtInWorkflows.add("Nonspecific-peptidome");
    builtInWorkflows.add("TMT16");
    builtInWorkflows.add("glyco-N-Hybrid");
    builtInWorkflows.add("glyco-O-open-Hybrid");
    builtInWorkflows.add("Open");
    builtInWorkflows.add("Diagnostic-ion-mining");
    builtInWorkflows.add("TMT16-MS3");
    builtInWorkflows.add("glyco-N-LFQ");
    builtInWorkflows.add("iTRAQ4");
    builtInWorkflows.add("TMT10");
    builtInWorkflows.add("glyco-N-open-HCD");
    builtInWorkflows.add("Labile_ADP-ribosylation");
    builtInWorkflows.add("TMT10-bridge");
    builtInWorkflows.add("glyco-N-quant-HCD");
    builtInWorkflows.add("DIA-Umpire");
    builtInWorkflows.add("SILAC3");
    builtInWorkflows.add("SILAC3-phospho");
    builtInWorkflows.add("SpecLib");
    builtInWorkflows.add("TMT10-ubiquitin");
    builtInWorkflows.add("Mass-Offset-CommonPTMs");
    builtInWorkflows.add("isoDTB");
    builtInWorkflows.add("isoDTB-ABPP");
    builtInWorkflows.add("MSFragger-DIA-narrow-window-SpecLib");
    builtInWorkflows.add("MSFragger-DIA-wide-window-SpecLib");
    builtInWorkflows.add("DIA_DIA-Umpire_SpecLib_Quant");
    builtInWorkflows.add("DIA_SpecLib_Quant");
    builtInWorkflows.add("isoTOP-ABPP");
    builtInWorkflows.add("SLC-ABPP");
    builtInWorkflows.add("TMT10-acetyl");
    builtInWorkflows.add("TMT16-acetyl");
    builtInWorkflows.add("XRNAX-MassOffset");
    builtInWorkflows.add("LFQ-phospho");
    builtInWorkflows.add("TMT16-phospho");
    builtInWorkflows.add("ipIAA-ABPP");
    builtInWorkflows.add("Custom");
    builtInWorkflows.add("Nonspecific-HLA-C57");
    builtInWorkflows.add("diaTOP_ABPP");
    builtInWorkflows.add("LFQ-ubiquitin");
    builtInWorkflows.add("Nonspecific-HLA-DIA");
    builtInWorkflows.add("TMT10-Open");
    builtInWorkflows.add("Nonspecific-HLA-glyco");
    builtInWorkflows.add("Nonspecific-HLA-phospho");
    builtInWorkflows.add("Nonspecific-HLA-TMT10");
    builtInWorkflows.add("glyco-O-Pair");
    builtInWorkflows.add("FPOP");
    builtInWorkflows.add("iTRAQ4-phospho");
    builtInWorkflows.add("TMT10-acetyl-noloc");
    builtInWorkflows.add("TMT16-acetyl-noloc");
    builtInWorkflows.add("TMT10-ubiquitination-K_tmt_or_ubiq");
    builtInWorkflows.add("TMT10-ubiquitination-K_tmt_plus_ubiq");
    builtInWorkflows.add("Open-quickscan");
    builtInWorkflows.add("WWA");
    builtInWorkflows.add("DIA_SpecLib_Quant_Phospho");
    builtInWorkflows.add("TMT16-ubiquitination-K_tmt_or_ubiq");
    builtInWorkflows.add("TMT16-ubiquitination-K_tmt_plus_ubiq");
    builtInWorkflows.add("glyco-O-DIA-OPair");
    builtInWorkflows.add("glyco-O-DIA-HCD");
    builtInWorkflows.add("DIA_SpecLib_Quant_Phospho_diaPASEF");
    builtInWorkflows.add("DIA_SpecLib_Quant_diaPASEF");
    builtInWorkflows.add("Nonspecific-HLA-diaPASEF");
    builtInWorkflows.add("PAL");
    builtInWorkflows.add("glyco-N-DIA");
    builtInWorkflows.add("Nonspecific-HLA-DIA-Astral");
    builtInWorkflows.add("Stellar-DDA");
    builtInWorkflows.add("Stellar-GPFDIA");
    builtInWorkflows.add("DIA_SpecLib_Quant_Ubiq");
    builtInWorkflows.add("DIA_SpecLib_Quant_SILAC3");
    builtInWorkflows.add("TMT18-Astral");
    builtInWorkflows.add("TMT35");
    builtInWorkflows.add("TMT35-Astral-HR");
    builtInWorkflows.add("chemprot-ABPP-diaTOP");
    builtInWorkflows.add("chemprot-ABPP-IADTB-diaPASEF");
    builtInWorkflows.add("chemprot-ABPP-IADTB-TMT16");
    builtInWorkflows.add("chemprot-ABPP-ipIAA");
    builtInWorkflows.add("chemprot-ABPP-isoDTB");
    builtInWorkflows.add("chemprot-ABPP-isoTOP");
    builtInWorkflows.add("chemprot-PAL");
    builtInWorkflows.add("Nonspecific-HLA-customDB-groupFDR");
    builtInWorkflows.add("citrullination");
    builtInWorkflows.add("Basic-Search");
    builtInWorkflows.add("DIA-EmpLib");
    builtInWorkflows.add("DIA-EmpLib_Phospho");
    builtInWorkflows.add("DIA-TL-PredLib_Phospho");
    builtInWorkflows.add("DIA-EmpLib_Ubiq");
    builtInWorkflows.add("DIAplex-EmpLib");
    builtInWorkflows.add("Nonspecific-HLA_DIA-EmpLib");
    builtInWorkflows.add("Nonspecific-HLA_DIA-Astral-EmpLib");
    builtInWorkflows.add("chemprot-ABPP-IADTB_DIA-EmpLib");
    builtInWorkflows.add("chemprot-ABPP-IADTB_DIA-TL-PredLib");
    builtInWorkflows.add("chemprot-ABPP-isoDTB_DIA-EmpLib");
    builtInWorkflows.add("chemprot-ABPP-isoDTB_DIA-TL-PredLib");
    builtInWorkflows.add("DIA-PredLib");
    builtInWorkflows.add("Nonspecific-HLA_DIA");
    builtInWorkflows.add("DIA-ScreenedPredLib");
    builtInWorkflows.add("MultiplexedDIA-EmpLib");
    builtInWorkflows.add("MultiplexedDIA-TL-PredLib");
    builtInWorkflows.add("HiP-Frag");
    builtInWorkflows.add("Nonspecific-HLA-denovo");
  }

  /**
   * The built-in workflows {@code builtIns} in the order of the dropdown, where they come after the user's own. Edit
   * this to change the order: the pinned workflows first, in the order written here, then the rest alphabetically, then
   * the moves. A pinned workflow is listed even without a workflow file, as Custom has none. The moves put DIA-PredLib
   * just before DIA-EmpLib, DIA-TL-PredLib_Phospho just after DIA-EmpLib_Phospho, MultiplexedDIA-EmpLib just after the
   * last workflow named DIA-..., at the end of the DIA workflows, and MultiplexedDIA-TL-PredLib just after it.
   */
  static List<String> orderBuiltInWorkflows(Collection<String> builtIns) {
    final List<String> pinned = List.of("Basic-Search", "Custom", "Open", "Mass-Offset-CommonPTMs", "LFQ-MBR",
        "DIA-EmpLib");
    final List<String> order = new ArrayList<>(pinned);
    order.addAll(Seq.seq(builtIns).filter(name -> !pinned.contains(name)).sorted().toList());

    moveBefore(order, "DIA-PredLib", "DIA-EmpLib");
    moveAfter(order, "DIA-TL-PredLib_Phospho", "DIA-EmpLib_Phospho");
    moveAfterLast(order, "MultiplexedDIA-EmpLib", "DIA-");
    moveAfterLast(order, "MultiplexedDIA-TL-PredLib", "MultiplexedDIA-");
    return order;
  }

  /** Moves the workflow {@code name} to just before the workflow {@code anchor}, when {@code order} lists both. */
  private static void moveBefore(List<String> order, String name, String anchor) {
    if (!name.equals(anchor) && order.contains(anchor) && order.remove(name)) {
      order.add(order.indexOf(anchor), name);
    }
  }

  /** Moves the workflow {@code name} to just after the workflow {@code anchor}, when {@code order} lists both. */
  private static void moveAfter(List<String> order, String name, String anchor) {
    if (!name.equals(anchor) && order.contains(anchor) && order.remove(name)) {
      order.add(order.indexOf(anchor) + 1, name);
    }
  }

  /**
   * Moves the workflow {@code name} to just after the last other workflow in {@code order} whose name starts with
   * {@code prefix}, when {@code order} lists {@code name} and such a workflow.
   */
  private static void moveAfterLast(List<String> order, String name, String prefix) {
    final int at = order.indexOf(name);
    int last = -1;
    for (int i = 0; i < order.size(); i++) {
      if (i != at && order.get(i).startsWith(prefix)) {
        last = i;
      }
    }
    if (at >= 0 && last >= 0) {
      order.remove(at);
      order.add(at < last ? last : last + 1, name);
    }
  }

  public TabWorkflow() {
    init();
    initMore();
  }

  public static UniqueLcmsFilesTableModel createTableModelRawFiles() {
    List<TableModelColumn<InputLcmsFile, ?>> cols = new ArrayList<>();

    TableModelColumn<InputLcmsFile, String> colPath = new TableModelColumn<>(
        "Path (can drag & drop from Explorer)",
        String.class, false, data -> data.getPath().toString());
    TableModelColumn<InputLcmsFile, String> colExp = new TableModelColumn<>(
        "Experiment (can be empty, alphanumeric, and _)", String.class, true, InputLcmsFile::getExperiment);
    TableModelColumn<InputLcmsFile, Integer> colRep = new TableModelColumn<>(
        "Bioreplicate (can be empty and integer)", Integer.class, true, InputLcmsFile::getReplicate);
    TableModelColumn<InputLcmsFile, String> colDataType = new TableModelColumn<>(
        "Data type (DDA, DDA+, DIA, DIA-Quant, DIA-Lib, GPF-DIA)", String.class, true, InputLcmsFile::getDataType);

    cols.add(colPath);
    cols.add(colExp);
    cols.add(colRep);
    cols.add(colDataType);

    UniqueLcmsFilesTableModel m = new UniqueLcmsFilesTableModel(cols, 0);

    return m;
  }

  public static void processAddedLcmsPaths(LcmsFileAddition files, Component parent) {
    final JPanel panel = createBadPathsPanel(files.paths);
    if (panel != null) {
      JOptionPane.showMessageDialog(parent, panel, "Cannot add these files", JOptionPane.WARNING_MESSAGE);
      files.toAdd.clear();
    }
  }

  /**
   * The panel "Cannot add these files" shows: that none of the {@code paths} is added, wrapped at a message's width,
   * then those whose folder or file name has a character or a dot the tools may not read, and why, in a table of up to
   * {@value #SKIPPED_FILES_ROWS} rows, which scrolls, is capped to the screen's work area and takes the room the window
   * gains. Null when no path has one.
   */
  static JPanel createBadPathsPanel(List<Path> paths) {
    final HashMap<Path, Set<String>> reasonsDir = new HashMap<>();
    final HashMap<Path, Set<String>> reasonsFn = new HashMap<>();

    for (Path path : paths) {
      Set<String> why = InputLcmsFile.validatePath(path.toAbsolutePath().getParent().toString());
      if (!why.isEmpty()) {
        reasonsDir.put(path, why);
      }
    }

    for (Path path : paths) {
      Set<String> why = InputLcmsFile.validateFilename(path.getFileName().toString());
      if (!why.isEmpty()) {
        reasonsFn.put(path, why);
      }
    }

    // in case there were suspicious paths
    if (!reasonsDir.isEmpty() || !reasonsFn.isEmpty()) {
      HashMap<Path, String> path2reasons = new HashMap<>();
      for (Entry<Path, Set<String>> kv : reasonsDir.entrySet()) {
        for (String reason : kv.getValue()) {
          path2reasons.compute(kv.getKey(), (path, s) -> s == null ? "Directory " + reason : s.concat(", Directory " + reason));
        }
      }
      for (Entry<Path, Set<String>> kv : reasonsFn.entrySet()) {
        for (String reason : kv.getValue()) {
          path2reasons.compute(kv.getKey(), (path, s) -> s == null ? "File name " + reason : s.concat(", File name " + reason));
        }
      }
      String[] columns = {"Reasons", "Path"};
      String[][] data = new String[path2reasons.size()][2];
      int index = -1;
      for (Entry<Path, String> kv : path2reasons.entrySet()) {
        data[++index][0] = kv.getValue();
        data[index][1] = kv.getKey().toString();
      }

      DefaultTableModel model = new DefaultTableModel(data, columns);
      JTable table = new JTable(model);
      table.setAutoResizeMode(JTable.AUTO_RESIZE_ALL_COLUMNS);
      final FormGroup panel = new FormGroup(1);
      panel.span(Dialogs.message("Found problems with some files (" + path2reasons.size() + " of " + paths.size()
          + "). This <b>will likely cause trouble</b> with some of the processing tools, so "
          + (paths.size() == 1 ? "the file was not added." : "none of the " + paths.size() + " files were added.")),
          false);
      final JScrollPane scroll = skippedFilesScroll(table, path2reasons.size());
      // a window too narrow for the paths cuts the paths, not the reasons: the table gives way down to their width
      final TableColumn reasons = table.getColumnModel().getColumn(0);
      reasons.setMinWidth(reasons.getPreferredWidth());
      panel.unrel().spanToBottom(scroll);
      Dialogs.resizable(panel); // the table of files takes the room the window gains
      return panel;
    }
    return null;
  }

  private void initMore() {
    SwingUtils.renameDeep(this, false, TAB_PREFIX, null);
    tableRawFilesFileDrop = makeFileDrop(); // file drop is registered after all components are created
    Bus.register(this);
    Bus.postSticky(this);

    // Load the selected workflow (Basic-Search by default) after all initialization is complete.
    // Using invokeLater so this runs after Fragpipe.initMore() registers the MessageLoadUi handler.
    // Skip in headless mode: the user's workflow is loaded explicitly via --workflow flag,
    // and firing this on the EDT concurrently with the main thread's MessageLoadUi processing
    // causes race conditions that can corrupt parameter values in the saved fragpipe.workflow file.
    if (!Fragpipe.headless) {
      javax.swing.SwingUtilities.invokeLater(() ->
          actionLoadSelectedWorkflow(new java.awt.event.ActionEvent(uiComboWorkflows, java.awt.event.ActionEvent.ACTION_PERFORMED, "comboBoxChanged"))
      );
    }
  }

  /** Three cards: Workflows, Global settings, and Input LC-MS files, whose table takes the height left. */
  private void init() {
    setLayout(FormLayouts.page());

    add(createPanelWorkflows());
    add(createPanelOptions());
    // the file table takes the height a tall window has to spare; in a short one, the tab scrolls
    add(createPanelLcmsFiles(), new CC().grow().push());
    // one label column down the three stacked cards
    FormGroup.alignLabels(groupWorkflows, groupOptions, groupLcmsFiles);
  }

  private FormEntry.Builder fe(JComponent comp, String name) {
    return Fragpipe.fe(comp, name, TAB_PREFIX);
  }

  /** The Global settings card: RAM and Parallelism, two number pairs on one row. */
  private JPanel createPanelOptions() {
    uiSpinnerRam = new UiSpinnerInt(0, 0, 1024, 1, 3);
    FormEntry feRam = fe(uiSpinnerRam, "ram").label("RAM (GB, 0=auto)").tooltip("Leave at zero to automatically use a reasonable amount of memory").create();
    uiSpinnerThreads = new UiSpinnerInt(Math.max(1, Math.min(OsUtils.logicalProcessors() - 1, maxProcessors)), 1, maxProcessors, 1);
    FormEntry feThreads = fe(uiSpinnerThreads, "threads").label("Parallelism").create();

    final FormGroup g = new FormGroup(2);
    g.row(feRam, feThreads);
    groupOptions = g;
    final Card card = new Card("Global settings");
    card.add(g);
    return card;
  }

  public int getRamGb() {
    return uiSpinnerRam.getActualValue() > 0 ? uiSpinnerRam.getActualValue() : OsUtils.getDefaultXmx();
  }

  public int getThreads() {
    return uiSpinnerThreads.getActualValue() > 0 ? uiSpinnerThreads.getActualValue() : Math.max(1, Math.min(OsUtils.logicalProcessors(), maxProcessors));
  }

  public enum InputDataType {RegularMs, ImMsTimsTof}

  /** Ion mobility (timsTOF) when any input is a Bruker {@code .d}; regular MS otherwise, mzML from a timsTOF included. */
  public InputDataType getInputDataType() {
    for (int i = 0; i < tableModelRawFiles.getRowCount(); ++i) {
      if (tableModelRawFiles.getValueAt(i, 0).toString().toLowerCase().endsWith(".d")) {
        return InputDataType.ImMsTimsTof;
      }
    }
    return InputDataType.RegularMs;
  }

  /**
   * The workflow files under {@code startDir}, by name. A file that vanishes during the walk is skipped rather than
   * ending it: the long-term storage folder also holds the UI cache, whose temporary file is there only while another
   * FragPipe saves the cache ({@link PropsFile#saveReplacing}). A missing {@code startDir} still throws.
   */
  static Map<String, PropsFile> findPropsFiles(Path startDir) throws IOException {
    final PropsFileCollector collector = new PropsFileCollector(startDir);
    Files.walkFileTree(startDir, collector);
    return collector.files;
  }

  /** Collects the workflow files of a walk for {@link #findPropsFiles}, by name. */
  static final class PropsFileCollector extends SimpleFileVisitor<Path> {

    private final Path startDir;
    final Map<String, PropsFile> files = new HashMap<>();

    PropsFileCollector(Path startDir) {
      this.startDir = startDir;
    }

    /** A regular file, or a link to one, named *.workflow and holding settings, is collected. */
    @Override
    public FileVisitResult visitFile(Path path, BasicFileAttributes attrs) {
      final boolean regular = attrs.isRegularFile() || (attrs.isSymbolicLink() && Files.isRegularFile(path));
      if (regular && "workflow".equalsIgnoreCase(StringUtils.afterLastDot(path.getFileName().toString()))) {
        try {
          PropsFile f = new PropsFile(path, "Loaded from: " + path.toString());
          f.load();
          if (f.size() > 0) {
            String s = f.getPath().getFileName().toString();
            String name = StringUtils.upToLastDot(s);
            files.put(StringUtils.isBlank(name) ? s : name, f);
          }
        } catch (IOException | RuntimeException ex) {
          log.error("Error while reading alleged workflow file", ex);
        }
      }
      return FileVisitResult.CONTINUE;
    }

    /** An entry that vanished is skipped, another that cannot be read is logged and skipped; the start folder throws. */
    @Override
    public FileVisitResult visitFileFailed(Path path, IOException ex) throws IOException {
      if (path.equals(startDir)) {
        throw ex;
      }
      if (!(ex instanceof NoSuchFileException)) {
        log.error("Error while reading alleged workflow file", ex);
      }
      return FileVisitResult.CONTINUE;
    }
  }

  private Map<String, PropsFile> loadWorkflowFiles() {
    try {
      Map<String, PropsFile> files;
      Path dirWorkflows = FragpipeLocations.get().getDirWorkflows();
      Path dirLongTermStorage = FragpipeLocations.get().getPathLongTermStorage();
      Map<String, PropsFile> filesLocal = findPropsFiles(dirWorkflows);
      Map<String, PropsFile> filesStored = findPropsFiles(dirLongTermStorage);

      for (String builtInWorkflow : builtInWorkflows) {
        filesStored.remove(builtInWorkflow);
      }

      files = filesLocal;
      List<String> diffNames = MapUtils.keysDiffRight(filesLocal, filesStored).collect(Collectors.toList());
      List<PropsFile> diffPropFiles = Seq.seq(filesStored).filter(kv -> diffNames.contains(kv.v1)).map(kv -> kv.v2).toList();

      if (!diffNames.isEmpty()) {
        JLabel message = new JLabel(SwingUtils.makeHtml("Found workflows from previous " + PROGRAM_TITLE + " sessions:\n - "+Seq.seq(diffNames).sorted().toString("\n - ")));
        final String[] choices = {"Copy", "Ignore", "Delete"};
        final int choice = Fragpipe.headless ? JOptionPane.CLOSED_OPTION : SwingUtils.showChoiceDialog(this, "Load workflows?", message, choices, 0);
        switch (choice) {
          case 0:
            for (PropsFile propsFile : diffPropFiles) {
              Path p = dirWorkflows.resolve(propsFile.getPath().getFileName());
              propsFile.setPath(p);
              propsFile.save();
            }
            files = findPropsFiles(FragpipeLocations.get().getDirWorkflows());
            break;

          case 1:
          case JOptionPane.CLOSED_OPTION:
            break; // do nothing

          case 2:
            if (SwingUtils.showConfirmDialogShort(this, "Are you sure you want to delete stored workflows?")) {
              for (PropsFile diffPropFile : diffPropFiles) {
                Files.deleteIfExists(diffPropFile.getPath());
              }
            }
            break;
          default:
            throw new IllegalStateException("Unknown option [" + choice + "], probably forgot to add code branch for a newly added option");
        }
      }
      files.put("Custom", null);
      return files;
    } catch (IOException e) {
      SwingUtils.showErrorDialogWithStacktrace(e, this);
      return Collections.emptyMap();
    }
  }

  /**
   * The Workflows card: the note on workflows, with its tutorial link; the workflow to load, then the buttons that save
   * the settings as one; {@code unrel} under them the loaded workflow's description, read-only, on a tint as wide as
   * the card and as tall as its text, and nothing while there is none.
   */
  private JPanel createPanelWorkflows() {
    final String link = Fragpipe.propsFix().getProperty("fragpipe.workflow-tutorial.url", "https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html");
    final String info = "Select and load an option from the dropdown menu below to configure "
        + "all the tools. Workflows can be customized, saved, and shared. ";
    final Note noteInfo = new Note(info + String.format("<a href=\"%s\">See the tutorial</a>.", link),
        info + "See the tutorial: " + link).followLinks();

    workflows = loadWorkflowFiles();
    List<String> names = createNamesForWorkflowsCombo(workflows);
    uiComboWorkflows = UiUtils.createUiCombo(names);
    epWorkflowsDesc = new HtmlStyledJEditorPane() {
      /** As wide as a note asks to be at most, so that a long description wraps to the card instead of widening it. */
      @Override
      public Dimension getPreferredSize() {
        final Dimension d = super.getPreferredSize();
        return isPreferredSizeSet() ? d : new Dimension(Math.min(d.width, UIScale.scale(WrappingLabel.NOTE_WIDTH)), d.height);
      }

      /** The theme's tint behind the text, with a button's rounded corners. Without the theme, none. */
      @Override
      protected void paintComponent(Graphics g) {
        final Color tint = FragPipeTheme.noteBackground(null);
        if (tint != null) {
          final Graphics2D g2 = (Graphics2D) g.create();
          try {
            FlatUIUtils.setRenderingHints(g2);
            g2.setColor(tint);
            FlatUIUtils.paintComponentBackground(g2, 0, 0, getWidth(), getHeight(), 0,
                UIScale.scale((float) FlatUIUtils.getUIInt("Button.arc", 6)));
          } finally {
            g2.dispose();
          }
        }
        super.paintComponent(g);
      }
    };
    // The room between the tint and the text is the margins of the HTML body, and the pane has no insets (margin 0):
    // MigLayout measures the height of the text at the card's width before it is first laid out by making the pane
    // that wide and 1 px tall (SwingComponentWrapper.getPreferredHeight), and Swing wraps the text only where the pane
    // is taller than its insets. The first and last blocks lose their own outer margins (flushEnds), so the room is
    // the same above and below, whether the text starts with a paragraph or not; one with a background or border of
    // its own keeps them.
    epWorkflowsDesc.setStyleRules(descriptionParagraphRules() + " body { "
        + "margin-top: " + UIScale.scale(DESCRIPTION_PAD_Y) + "; margin-bottom: " + UIScale.scale(DESCRIPTION_PAD_Y)
        + "; margin-left: " + UIScale.scale(DESCRIPTION_PAD_X) + "; margin-right: " + UIScale.scale(DESCRIPTION_PAD_X)
        + " }", true);
    epWorkflowsDesc.setMargin(new Insets(0, 0, 0, 0));
    // read-only: its text is changed in "Assign workflow description" when the workflow is saved; its links open
    epWorkflowsDesc.setEditable(false);
    // Laid out again when a new width wraps the text to another height, as WrappingLabel is: MigLayout measures the
    // height at the width the pane had before, so a wider window left a blank band at the bottom of the tint, and a
    // narrower one could cut the last line.
    epWorkflowsDesc.addComponentListener(new ComponentAdapter() {
      @Override
      public void componentResized(ComponentEvent e) {
        if (epWorkflowsDesc.isVisible() && epWorkflowsDesc.getPreferredSize().height != epWorkflowsDesc.getHeight()) {
          FormLayouts.relayout(epWorkflowsDesc);
        }
      }
    });
    epWorkflowsDesc.setVisible(false); // no description yet
    uiComboWorkflows.addItemListener(e -> {
      String name = (String) uiComboWorkflows.getSelectedItem();
      PropsFile propsFile = workflows.get(name);
      if (propsFile != null) {
        setWorkflowDescription(propsFile.getProperty(PROP_WORKFLOW_DESC, "Description not present"));
      } else {
        setWorkflowDescription("");
      }
    });
    uiComboWorkflows.addActionListener(this::actionLoadSelectedWorkflow);

    FormEntry feComboWorkflow = Fragpipe.feNoCache(uiComboWorkflows, "workflow-option").label("Select a workflow").tooltip("Conveniently loads appropriate defaults for various standard workflows\n").create();
    JButton btnOpenInExplorer = SwingUtils.createButtonOpenInFileManager(this, "Open built-in folder", () -> FragpipeLocations.get().getDirWorkflows());

    final JLabel labelSave = new JLabel("or save current settings as workflow");
    final List<Object> row = new ArrayList<>(List.of(feComboWorkflow, labelSave,
        UiUtils.createButton("Save to built-in folder", e -> Bus.post(new MessageSaveAsWorkflow(false))),
        UiUtils.createButton("Save to custom folder", e -> Bus.post(new MessageSaveAsWorkflow(true)))));
    if (false && Version.isDevBuild()) {
      row.add(UiUtils.createButton("Save Dev", e -> Bus.post(new MessageSaveAsWorkflow(false, true))));
    }
    row.add(btnOpenInExplorer);

    final FormGroup g = new FormGroup(1);
    g.span(noteInfo);
    g.row(row.toArray());
    g.gapBefore(labelSave, "para");
    g.unrel().span(epWorkflowsDesc);
    groupWorkflows = g;

    final Card card = new Card("Workflows");
    card.add(g);
    return card;
  }

  /**
   * Shows {@code description}, the loaded workflow's, under the workflow row, and hides the line while it says nothing.
   * The page is laid out again when the text changes, as a description takes as many lines as its text needs.
   */
  void setWorkflowDescription(String description) {
    final String before = epWorkflowsDesc.getText();
    epWorkflowsDesc.setText(description);
    final boolean changed = !before.equals(epWorkflowsDesc.getText());
    final boolean shown = StringUtils.isNotBlank(epWorkflowsDesc.getTextLessHtml());
    if (epWorkflowsDesc.isVisible() != shown) {
      FormLayouts.setShown(epWorkflowsDesc, shown);
    } else if (changed && shown) {
      FormLayouts.relayout(epWorkflowsDesc);
    }
  }

  /** The pane that shows the workflow's description. */
  HtmlStyledJEditorPane workflowDescriptionPane() {
    return epWorkflowsDesc;
  }

  /** Room above a paragraph of a workflow's description, before scaling: Swing's is 15 px, nearly a line. */
  static final int DESCRIPTION_PARAGRAPH_GAP = 6;
  /** Room above and below the text of the description on the Workflow tab, inside its tint, before scaling. */
  static final int DESCRIPTION_PAD_Y = 6;
  /** Room left and right of the text of the description on the Workflow tab, inside its tint, before scaling. */
  static final int DESCRIPTION_PAD_X = 8;

  /**
   * The CSS rules that put {@value #DESCRIPTION_PARAGRAPH_GAP} px (scaled) above each paragraph of a workflow's
   * description, on the Workflow tab and in "Assign workflow description" ({@link HtmlStyledJEditorPane#setStyleRules}).
   * They win over all of Swing's default.css, so they restate its rules for paragraphs that have no room above them:
   * those in a list item, a table cell, a definition and preformatted text. Their lengths, as the body's margins on the
   * Workflow tab, are bare numbers, which Swing takes as pixels, as in its own default.css: it takes {@code px} as 1.3
   * pixels unless the pane has W3C length units ({@code CSS.lengthMapping}).
   */
  static String descriptionParagraphRules() {
    return "p { margin-top: " + UIScale.scale(DESCRIPTION_PARAGRAPH_GAP) + " }"
        + " li p { margin-top: 0 } td p { margin-top: 0 } dd p { margin-top: 0 } pre p { margin-top: 0 }";
  }

  private void logObjectType(Object m) {
    log.debug("Got {}", m.getClass().getSimpleName());
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageLcmsAddFiles m) {
    logObjectType(m);

    final javax.swing.filechooser.FileFilter ff = CmdMsfragger.getFileChooserFilter();
    Predicate<File> supportedFilePredicate = CmdMsfragger.getSupportedFilePredicate();
    final var fc = new JFileChooser() {
      @Override
      public boolean isTraversable(final File f) {
        return f.isDirectory() && !f.toString().endsWith(".d");
      }
    };
    FileChooserUtils.create(fc, "Choose raw data files", "Select", true, FcMode.ANY, true, ff);
    fc.setFileFilter(ff);
    tableModelRawFiles.dataCopy();
    File cwd = null;
    File[] sf;
    do {
      if (cwd == null)
        FileChooserUtils.setPath(fc, Stream.of(ThisAppProps.load(ThisAppProps.PROP_LCMS_FILES_IN)));
      else
        fc.setCurrentDirectory(cwd);
      int result = fc.showDialog(this, "Select");
      if (JFileChooser.APPROVE_OPTION != result) {
        return;
      }
      sf = fc.getSelectedFiles();
      cwd = sf[0];
    } while (sf.length == 1 && sf[0].isDirectory() && !sf[0].toString().endsWith(".d"));
    final List<Path> paths = Arrays.stream(fc.getSelectedFiles()).filter(supportedFilePredicate).map(File::toPath).collect(Collectors.toList());
    if (paths.isEmpty()) {
      JOptionPane.showMessageDialog(this, "None of the selected files or folders are supported.\n"
          + "Add mzML, mzXML, MGF or Thermo .raw files, or Bruker .d folders.", "Warning", JOptionPane.WARNING_MESSAGE);
    } else {
      Bus.post(new MessageLcmsFilesAdded(paths));
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageLcmsFilesAdded m) {
    // save locations
    String saveDir = null;
    if (m.recursiveAdditionRoot != null) {
      saveDir = m.recursiveAdditionRoot.toString();
    } else if (!m.paths.isEmpty()) {
      saveDir = m.paths.get(0).toAbsolutePath().getParent().toString();
    }
    if (saveDir != null) {
      propsVarSet(ThisAppProps.PROP_LCMS_FILES_IN, saveDir);
    }

    showSkippedDiaTracerOutputs(m.paths.stream().filter(DiaTracerOutput::isOutput).collect(Collectors.toList()));
    final List<Path> paths = m.paths.stream().filter(p -> !DiaTracerOutput.isOutput(p)).collect(Collectors.toList());

    LcmsFileAddition lfa = new LcmsFileAddition(paths, new ArrayList<>(paths));
    processAddedLcmsPaths(lfa, this);

    // add the files; a file already in the list keeps its row
    final Set<Path> listed = new HashSet<>();
    for (InputLcmsFile f : tableModelRawFiles.dataCopy()) {
      listed.add(f.getPath().toAbsolutePath().normalize());
    }
    final List<InputLcmsFile> newFiles = new ArrayList<>();
    for (Path p : lfa.toAdd) {
      if (listed.add(p.toAbsolutePath().normalize())) {
        newFiles.add(new InputLcmsFile(p, ThisAppProps.DEFAULT_LCMS_EXP_NAME, null, null));
      }
    }
    final AddedFiles added = detectDataTypes(newFiles, checkDetectDataTypes.isSelected(), getThreads(), this);
    showDataTypeSummary(added.summary);
    if (!added.files.isEmpty()) {
      tableModelRawFiles.dataAddAll(added.files);
      postFileListUpdate();
      adjustToolsBasedOnDataTypes();
    }
  }

  /** Files to add, with their data types ({@link #detectDataTypes}). */
  static final class AddedFiles {

    final List<InputLcmsFile> files;
    /** How the data types FragPipe chose were chosen ({@link #dataTypeSummary}); null when it chose none. */
    final String summary;

    AddedFiles(List<InputLcmsFile> files, String summary) {
      this.files = files;
      this.summary = summary;
    }
  }

  /**
   * The files, with the data type their contents decide for each file whose type FragPipe chose, when {@code detect};
   * a file whose contents do not decide, or whose reading was stopped, keeps the type its file name gives. The files are
   * read {@code threads} at a time, Parallelism, but no more than 4. Reading that takes long shows its progress over
   * {@code parent} ({@link DataTypeProgress}). Without {@code detect}, and in a headless run, the file-name rule. Prints
   * nothing on the console, which shows the output of the run going on, if any.
   */
  static AddedFiles detectDataTypes(List<InputLcmsFile> files, boolean detect, int threads, Component parent) {
    if (headless || !detect) {
      return new AddedFiles(files, null);
    }
    final List<Path> chosen = files.stream().filter(InputLcmsFile::isDataTypeChosen).map(InputLcmsFile::getPath)
        .collect(Collectors.toList());
    if (chosen.isEmpty()) {
      return new AddedFiles(files, null);
    }
    final long t0 = System.nanoTime();
    final Map<Path, DataTypeDetector.Result> detected = DataTypeProgress.read(parent, chosen, threads);
    final long ms = (System.nanoTime() - t0) / 1_000_000;
    final List<InputLcmsFile> out = new ArrayList<>(files.size());
    for (InputLcmsFile f : files) {
      final DataTypeDetector.Result r = f.isDataTypeChosen() ? detected.get(f.getPath()) : null;
      out.add(r == null ? f : f.withDetected(r));
    }
    final String summary = dataTypeSummary(detected.values());
    log.info("{} Took {} ms.", summary, ms);
    return new AddedFiles(out, summary);
  }

  /** One line on how the data types of the added files were chosen. */
  static String dataTypeSummary(Collection<DataTypeDetector.Result> results) {
    final Map<String, Long> byType = results.stream().filter(DataTypeDetector.Result::isDecided)
        .collect(Collectors.groupingBy(r -> r.dataType, TreeMap::new, Collectors.counting()));
    final long decided = byType.values().stream().mapToLong(Long::longValue).sum();
    final long stopped = results.stream().filter(r -> DataTypeDetector.STOPPED.equals(r.evidence)).count();
    final StringBuilder sb = new StringBuilder(results.size() == 1 ? "Data type of the file last added: "
        : "Data type of the " + results.size() + " files last added: ").append(decided).append(" from contents");
    if (decided > 0) {
      sb.append(byType.entrySet().stream().map(e -> e.getValue() + " " + e.getKey()).collect(Collectors.joining(", ", " (", ")")));
    }
    if (decided < results.size()) {
      sb.append(", ").append(results.size() - decided).append(" from file names");
      if (stopped > 0) {
        sb.append(" (").append(stopped).append(" stopped)");
      }
    }
    return sb.append(". Point at a Data type cell to see how it was chosen.").toString();
  }

  /**
   * Adds {@code files} to the table with their data types ({@link #detectDataTypes}), and says after the count of files
   * how they were chosen.
   */
  private void addDetectingDataTypes(List<InputLcmsFile> files) {
    final AddedFiles added = detectDataTypes(files, checkDetectDataTypes.isSelected(), getThreads(), this);
    tableModelRawFiles.dataAddAll(added.files);
    showDataTypeSummary(added.summary);
  }

  /**
   * Shows after the count of files how the data types of the files last added were chosen, with the full text in its
   * tooltip, as the line may be cut at its end; null shows nothing.
   */
  void showDataTypeSummary(String summary) {
    dataTypeSummaryLabel.setText(summary == null ? "" : summary);
    dataTypeSummaryLabel.setToolTipText(summary);
    dataTypeSummaryLabel.setVisible(summary != null);
  }

  /**
   * Whether files added in the GUI get their data types from their contents, as the Detect data types box was left on
   * this computer ({@link ThisAppProps#PROP_DETECT_DATA_TYPES}): yes unless it was unchecked.
   */
  public static boolean isDetectingDataTypes() {
    try {
      return !Boolean.FALSE.toString().equals(propsVarGet(ThisAppProps.PROP_DETECT_DATA_TYPES));
    } catch (IllegalStateException e) { // no runtime cache loaded
      return true;
    }
  }

  /** The tooltip of the Detect data types box. */
  static final String DETECT_DATA_TYPES_TIP = "<html>Files added get DDA, DDA+ or DIA from their contents:<br/>"
      + "Bruker .d, Thermo .raw, mzML, mzXML and MGF. Adding many files shows their progress.<br/>"
      + "A data type you give, in the table, with a Set button or in a manifest, is kept.<br/>"
      + "Unchecked, or where the contents do not decide, the file name chooses it.<br/>"
      + "Files already listed keep their data types. Saved on this computer, not in workflows.";

  /** Saves the Detect data types box on this computer, as it is changed. */
  private void saveDetectDataTypes() {
    try {
      propsVarSet(ThisAppProps.PROP_DETECT_DATA_TYPES, Boolean.toString(checkDetectDataTypes.isSelected()));
    } catch (IllegalStateException e) { // no runtime cache loaded
      log.debug("The Detect data types box is not saved: no runtime cache", e);
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageLcmsAddFolder m) {
    logObjectType(m);
    List<Path> accepted = new ArrayList<>();

    JFileChooser fc = FileChooserUtils
        .builder("Select a folder with LC/MS files (searched recursively)")
        .approveButton("Select").mode(FcMode.DIRS_ONLY).multi(true)
        .acceptAll(true)
        .paths(Stream.of(propsVarGet(ThisAppProps.PROP_LCMS_FILES_IN)))
        .create();

    if (JFileChooser.APPROVE_OPTION != fc.showOpenDialog(this)) {
      return;
    }
    File[] selectedFiles = fc.getSelectedFiles();
    List<Path> inputPaths = Seq.of(selectedFiles).map(File::toPath).toList();

    if (inputPaths.isEmpty()) {
      log.warn("No input paths were given");
      return;
    }

    for (Path p : inputPaths) {
      final Predicate<File> pred = CmdMsfragger.getSupportedFilePredicate();
      PathUtils.traverseDirectoriesAcceptingFiles(p.toFile(), pred, accepted, false);
    }

    List<Path> lessGenerated = Seq.seq(accepted)
        .filter(p -> {
          final String fnLo = p.getFileName().toString().toLowerCase();
          if (fnLo.endsWith("_calibrated.mzml") || fnLo.endsWith("_uncalibrated.mzml") || fnLo.endsWith("_calibrated.mgf") || fnLo.endsWith("_uncalibrated.mgf") || DiaTracerOutput.isOutput(p)) {
            return false;
          } else {
            return true;
          }
        }).toList();

    if (!accepted.isEmpty()) {
      Bus.post(new MessageLcmsFilesAdded(lessGenerated, inputPaths.get(0)));
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageLcmsRemoveSelected m) {
    logObjectType(m);

    final List<InputLcmsFile> toRemove = new ArrayList<>();
    Arrays.stream(this.tableRawFiles.getSelectedRows())
        .map(tableRawFiles::convertRowIndexToModel)
        .boxed()
        .forEach(i -> toRemove.add(tableModelRawFiles.dataGet(i)));
    tableRawFiles.getSelectionModel().clearSelection();

    if (!toRemove.isEmpty()) {
      tableModelRawFiles.dataRemoveAll(toRemove);
      postFileListUpdate();
      adjustToolsBasedOnDataTypes();
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageLcmsClearFiles m) {
    logObjectType(m);
    tableModelRawFiles.dataClear();
    showDataTypeSummary(null);
    postFileListUpdate();
    adjustToolsBasedOnDataTypes();
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageLcmsFilesList m) {
    if (m.type == MessageType.REQUEST) {
      Bus.post(new MessageLcmsFilesList(MessageType.RESPONSE, tableModelRawFiles.dataCopy()));
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageSaveAsWorkflow m) throws IOException {
    Fragpipe fp0 = getStickyStrict(Fragpipe.class);
    final javax.swing.JFrame fp = fp0.toJFrame();
    Properties uiProps = workflowPropsFromUi(fp0.tabs, m.saveWithFieldTypes);

    FileNameEndingFilter workflowEndingFilter = new FileNameEndingFilter("workflow files", workflowExt);

    Path saveDir;
    Path savePath = null;
    Path fpWorkflowsDir = FragpipeLocations.get().getDirWorkflows();
    if (!m.toCustomDir) {
      saveDir = fpWorkflowsDir;
    } else {
      // save to custom dir. Allow direct selection of file path to save
      final String propWorkflowDir = "workflow.last-save-dir";
      savePath = getSaveFilePath(null, propWorkflowDir, workflowEndingFilter, workflowExt, false, this);
      if (savePath == null) {
        return;
      }
      saveDir = savePath.toAbsolutePath().getParent();
      propsVarSet(PROP_WORKFLOW_SAVEDIR, saveDir.toString());
    }

    // ask about name and description
    String curName = savePath == null? (String)uiComboWorkflows.getSelectedItem() : savePath.getFileName().toString();
    String curDesc = epWorkflowsDesc.getText();

    final SaveWorkflowForm form = createSaveWorkflowForm(curName, curDesc, savePath == null);
    // shown again after a name it refuses: its window each time gets FragPipe's icons, stays on top, and is modal and
    // resizable
    final JPanel p = Dialogs.asMessage(form.panel(), true);
    UiText uiTextName = form.name();
    final HtmlStyledJEditorPane ep = form.description();

    while (true) {
      int answer = JOptionPane.showConfirmDialog(fp, p, SAVE_WORKFLOW_TITLE, JOptionPane.OK_CANCEL_OPTION);
      if (JOptionPane.OK_OPTION != answer) {
        return;
      }
      String text = uiTextName.getNonGhostText().trim();
      if (StringUtils.isBlank(text)) {
        SwingUtils.showErrorDialog(fp, "Workflow name can't be left empty", "Error saving workflow");
        return;
      }
      final String fn = StringUtils.appendOnce(text, workflowExt);
      if (saveDir.equals(fpWorkflowsDir) && builtInWorkflows.stream().anyMatch(path -> path.equalsIgnoreCase(text))) {
        SwingUtils.showInfoDialog(this,
            "Name can't be the same as one of default ones",
            "Please choose another file name");
        continue;
      }
      try {
        savePath = saveDir.resolve(fn).normalize().toAbsolutePath();
      } catch (Exception e) {
        SwingUtils.showErrorDialog(fp, "Not a valid path", "Error saving workflow");
        continue;
      }
      break;
    }

    if (PathUtils.existing(savePath.toString()) != null) {
      int ans = SwingUtils.showConfirmDialog(fp, new JLabel(SwingUtils.makeHtml("Overwrite existing file?\n" + savePath)), "Overwrite?");
      if (JOptionPane.OK_OPTION != ans) {
        log.debug("user chose not to overwrite file");
        return;
      }
    }

    // save workflow
    String desc = SwingUtils.tryExtractHtmlBody(ep.getText());
    saveWorkflow(savePath, desc, uiProps);
    SwingUtils.showInfoDialog(fp, "Saved to: " + savePath, "Workflow saved");

    setWorkflowDescription(desc);
    loadedWorkflowDesc = desc;

    if (FragpipeLocations.get().getDirWorkflows().equals(saveDir)) {
      Bus.post(new MessageUpdateWorkflows());
    }
  }

  /** The title of the dialog that asks a saved workflow's name and description. */
  static final String SAVE_WORKFLOW_TITLE = "Assign workflow description";
  /** The characters of a line of a saved workflow's description that show before it wraps: a message's width. */
  static final int DESCRIPTION_CHARS = Dialogs.MESSAGE_CHARS;
  /** The lines of a saved workflow's description that show before it scrolls (fewer where the screen is small). */
  static final int DESCRIPTION_ROWS = 12;

  /** The panel "Assign workflow description" shows, and its name and description fields. */
  record SaveWorkflowForm(JPanel panel, UiText name, HtmlStyledJEditorPane description) {
  }

  /**
   * The form of "Assign workflow description", filled with {@code curName} and {@code curDesc}, for a resizable option
   * pane: "Name" and its field, then "Description (optional)" over its editor, {@value #DESCRIPTION_ROWS} lines of
   * {@value #DESCRIPTION_CHARS} characters in its own scroll pane, capped to the screen's work area, which takes the
   * room the window gains. The name row shows only with {@code askName}: a workflow saved to the built-in folder,
   * whose file name it gives. The editor's paragraphs are as far apart as on the Workflow tab
   * ({@link #descriptionParagraphRules}).
   */
  static SaveWorkflowForm createSaveWorkflowForm(String curName, String curDesc, boolean askName) {
    UiText uiTextName = UiUtils.uiTextBuilder().cols(20).ghost("Name is required").text(curName).create();
    uiTextName.setName("file-name");
    FieldWidth.set(uiTextName, FieldWidth.FILL); // a file name, as wide as the description under it
    final HtmlStyledJEditorPane ep = new HtmlStyledJEditorPane();
    ep.setStyleRules(descriptionParagraphRules());
    // a text to type in: the theme's colours of an editor, behind its text too
    ep.setBackground(UIManager.getColor("EditorPane.background"));
    ep.setOpaque(true);
    ep.setText(curDesc);
    ep.setName("file-desc");
    final FormGroup g = new FormGroup(1);
    if (askName) {
      g.row("Name", uiTextName);
    }
    g.span(new JLabel("Description (optional)"), false);
    g.spanToBottom(WorkArea.capScroll(Dialogs.scrollEditor(ep, DESCRIPTION_CHARS, DESCRIPTION_ROWS)));
    return new SaveWorkflowForm(g, uiTextName, ep);
  }

  /**
   * The current UI state as workflow properties, plus what a workflow carries that no UI control
   * holds: the glycan definitions added beyond the built-in defaults, when a glyco tool is run.
   * Not for the UI cache, which must not re-add definitions the user has since removed.
   */
  public static Properties workflowPropsFromUi(JTabbedPane tabs, boolean saveFieldTypes) {
    Properties props = FragpipeCacheUtils.tabsSave0(tabs, saveFieldTypes);
    props.putAll(getStickyStrict(TabGlyco.class).getAddedGlycanDefinitionProps());
    return props;
  }

  public static void saveWorkflow(Path savePath, String desc, Properties props) {
    Map<String, String> vetted = Seq.seq(PropertiesUtils.toMap(props)).filter(kv -> filterPropsForWorkflow(kv.v1())).toMap(kv -> kv.v1, kv -> kv.v2);
    if (StringUtils.isNotBlank(desc)) {
      vetted.put(PROP_WORKFLOW_DESC, desc);
    }
    vetted.put(PROP_WORKFLOW_SAVED_WITH_VER, Version.version());
    FragpipeCacheUtils.saveToFileSorted(PropertiesUtils.from(vetted), savePath, "Workflow: " + StringUtils.upToLastDot(savePath.getFileName().toString()));
  }

  /**
   * Whether a saved workflow holds the setting {@code k0}. Not the work directory, RAM, threads, the Config tab, or the
   * DIA-NN executable ({@link DiannPanel#KEY_EXECUTABLE_PATH}): they belong to this computer, and live in its UI cache.
   */
  public static boolean filterPropsForWorkflow(final String k0) {
    final String k = k0.toLowerCase();
    return filterPropsForUi(k) && !k.contentEquals("workdir") && !k.endsWith(".ram") && !k.endsWith(".threads") && !k.startsWith(TabConfig.TAB_PREFIX)
        && !k.contentEquals(DiannPanel.KEY_EXECUTABLE_PATH);
  }

  /**
   * Removes the DIA-NN executable ({@link DiannPanel#KEY_EXECUTABLE_PATH}) from a workflow loaded in the GUI, so that
   * the DIA panel of the Quant tab keeps the one set on this computer. A saved workflow leaves it
   * out, but one written by a run (fragpipe.workflow) or by hand may name a DIA-NN on another computer. A headless run
   * loads it, so that its workflow file can set the DIA-NN to run.
   */
  static void removeDiannExecutable(Properties workflow) {
    workflow.remove(DiannPanel.KEY_EXECUTABLE_PATH);
  }

  public static boolean filterPropsForUi(final String k0) {
    final String k = k0.toLowerCase();
    if (k.contains("workflow-option")) {
      return true;
    }
    return !k.contains(PROP_NOCACHE);
  }

  /**
   * The entries of the workflow dropdown, from the names of the workflows found: the user's own alphabetically, then the
   * built-in ones in the order of {@link #orderBuiltInWorkflows}.
   */
  static List<String> createNamesForWorkflowsCombo(Map<String, PropsFile> fileMap) {
    final Set<String> builtInWorkflowsCurrent = new HashSet<>(fileMap.keySet());
    builtInWorkflowsCurrent.retainAll(builtInWorkflows);
    final Set<String> userWorkflows = new HashSet<>(fileMap.keySet());
    userWorkflows.removeAll(builtInWorkflows);
    return Seq.seq(userWorkflows).sorted()
            .append(orderBuiltInWorkflows(builtInWorkflowsCurrent))
            .toList();
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageUpdateWorkflows m) {
    String previouslySelected = (String) uiComboWorkflows.getSelectedItem();
    List<String> previousOptions = new ArrayList<>();
    for (int i = 0; i < uiComboWorkflows.getModel().getSize(); i++) {
      previousOptions.add(uiComboWorkflows.getModel().getElementAt(i));
    }
    log.debug("Previously selected: {}, Previous options: {}", previouslySelected, previousOptions);

    workflows = loadWorkflowFiles();
    List<String> names = createNamesForWorkflowsCombo(workflows);
    uiComboWorkflows.setModel(new DefaultComboBoxModel<>(names.toArray(new String[0])));
    Optional<String> newName = names.stream().filter(name -> !previousOptions.contains(name))
        .findFirst();
    if (newName.isPresent()) {
      log.debug("Figured that '{}' workflow was added", newName.get());
      uiComboWorkflows.setSelectedItem(newName.get());
    } else {
      log.debug("Cant figure which workflow name was added. Use the previously selected one.");
      uiComboWorkflows.setSelectedItem(previouslySelected);
    }
  }

  private void postFileListUpdate() {
    ArrayList<InputLcmsFile> data = tableModelRawFiles.dataCopy();
    if (!data.isEmpty()) {
      ThisAppProps.save(ThisAppProps.PROP_LCMS_FILES_IN, data.get(0).getPath().toString());
    }
    Bus.post(new MessageLcmsFilesList(MessageType.UPDATE, data));
  }

  /**
   * The Input LC-MS files card: the buttons that add, remove and keep files, with the Detect data types box at the right
   * of their row; the group that assigns them to experiments, bioreplicates and data types, the data type buttons at the
   * right of its rows; the count of files; then the table of files, which takes the height left.
   */
  private JPanel createPanelLcmsFiles() {

    JButton btnFilesAddFiles = button("Add files", MessageLcmsAddFiles::new);
    JButton btnFilesAddFolder = button("Add folder recursively", MessageLcmsAddFolder::new);
    btnFilesRemove = button("Remove selected files", MessageLcmsRemoveSelected::new);
    btnFilesRemove.setEnabled(false);
    btnFilesClear = button("Clear files", MessageLcmsClearFiles::new);
    btnFilesClear.setEnabled(false);

    btnGroupsConsecutiveExperiment = button("Consecutive",
        () -> new MessageLcmsGroupAction(Type.CONSECUTIVE_EXP));
    btnGroupsConsecutiveBioreplicate = button("Consecutive",
        () -> new MessageLcmsGroupAction(Type.CONSECUTIVE_REP));
    btnGroupsConsecutiveBioreplicateByExperiment = button("Consecutive by experiment",
        () -> new MessageLcmsGroupAction(Type.CONSECUTIVE_REP_BY_EXP));
    btnGroupsByParentDir = button("By parent directory",
        () -> new MessageLcmsGroupAction(Type.BY_PARENT_DIR));
    btnGroupsByFilename = button("By file name",
        () -> new MessageLcmsGroupAction(Type.BY_FILE_NAME));
    btnSetExp = button("Custom",
        () -> new MessageLcmsGroupAction(Type.SET_EXP));
    btnSetRep = button("Custom",
        () -> new MessageLcmsGroupAction(Type.SET_REP));
    btnSetDda = button("Set DDA",
        () -> new MessageLcmsGroupAction(Type.SET_DDA));
    btnSetDia = button("Set DIA",
        () -> new MessageLcmsGroupAction(Type.SET_DIA));
    btnSetGpfDia = button("Set GPF-DIA",
        () -> new MessageLcmsGroupAction(Type.SET_GPF_DIA));
    btnSetDiaQuant = button("Set DIA-Quant",
        () -> new MessageLcmsGroupAction(Type.SET_DIA_QUANT));
    btnSetDiaLib = button("Set DIA-Lib",
        () -> new MessageLcmsGroupAction(Type.SET_DIA_LIB));
    btnSetDdaPlus = button("Set DDA+",
        () -> new MessageLcmsGroupAction(Type.SET_DDA_PLUS));
    btnGroupsClearExperiment = button("Clear", () -> new MessageLcmsGroupAction(Type.CLEAR_EXP));
    btnGroupsClearBioreplicate = button("Clear", () -> new MessageLcmsGroupAction(Type.CLEAR_REP));

    btnManifestSave = button("Save as manifest", MessageManifestSave::new);
    btnManifestLoad = button("Load manifest", MessageManifestLoad::new);

    checkDetectDataTypes.setToolTipText(DETECT_DATA_TYPES_TIP);
    checkDetectDataTypes.addItemListener(e -> saveDetectDataTypes());

    numSelectedFilesLabel = new JLabel();
    showDataTypeSummary(null);

    createFileTable();

    final FormGroup g = new FormGroup(1);
    // the Detect data types box at the right edge of the row, at least 16 px after the buttons before it
    g.row(btnFilesAddFiles, btnFilesAddFolder, btnFilesRemove, btnFilesClear, btnManifestSave, btnManifestLoad,
        checkDetectDataTypes);
    g.gapBefore(btnManifestSave, "para");
    g.gapBefore(checkDetectDataTypes, "para:push");

    g.para().span(new GroupHeader("Assign files to Experiments/Bioreplicates"));
    // the data type buttons at the right edge of the two rows, at least 16 px after the buttons before them
    g.row("Set experiments", btnGroupsConsecutiveExperiment, btnGroupsByParentDir, btnGroupsByFilename, btnSetExp,
        btnGroupsClearExperiment, btnSetDda, btnSetDdaPlus, btnSetDia);
    g.gapBefore(btnSetDda, "para:push");
    g.row("Set bioreplicates", btnGroupsConsecutiveBioreplicate, btnGroupsConsecutiveBioreplicateByExperiment, btnSetRep,
        btnGroupsClearBioreplicate, btnSetDiaQuant, btnSetDiaLib, btnSetGpfDia);
    g.gapBefore(btnSetDiaQuant, "para:push");
    g.row(numSelectedFilesLabel, dataTypeSummaryLabel);
    g.gapBefore(dataTypeSummaryLabel, "para");
    g.spanToBottom(scrollPaneRawFiles);
    groupLcmsFiles = g;

    final Card card = new Card("Input LC-MS files");
    card.add(g, new CC().grow().push());
    return card;
  }

  private JButton button(String text, Supplier<Object> message) {
    return UiUtils.createButton(text, e -> Bus.post(message.get()));
  }

  private void createFileTable() {
    tableModelRawFiles = createTableModelRawFiles();
    tableModelRawFiles.addTableModelListener(e -> {
      List<InputLcmsFile> files = tableModelRawFiles.dataCopy();
      Bus.post(new MessageLcmsFilesList(MessageType.UPDATE, files));
      // a data type typed into the table adjusts the tools as the Set buttons do
      if (e.getType() == TableModelEvent.UPDATE && e.getColumn() == UniqueLcmsFilesTableModel.COL_DATA_TYPE) {
        adjustToolsBasedOnDataTypes();
      }
      // adding files changes no selection, so the selection listener alone would leave the total behind
      if (tableRawFiles != null) {
        updateSelectedFilesTextField();
      }
    });
    tableRawFiles = new LcmsInputFileTable(tableModelRawFiles);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnFilesClear);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnGroupsConsecutiveExperiment);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnGroupsConsecutiveBioreplicate);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnGroupsConsecutiveBioreplicateByExperiment);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnGroupsByParentDir);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnGroupsByFilename);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnSetDda);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnSetDia);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnSetGpfDia);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnSetDiaQuant);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnSetDiaLib);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnSetDdaPlus);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnGroupsClearExperiment);
    tableRawFiles.addComponentsEnabledOnNonEmptyData(btnGroupsClearBioreplicate);
    tableRawFiles.getSelectionModel().addListSelectionListener(e -> {
      if (!e.getValueIsAdjusting()) { // This check ensures we handle only the final event in a series
        updateSelectedFilesTextField();
      }
    });
    updateSelectedFilesTextField();
    tableRawFiles.addComponentsEnabledOnNonEmptySelection(btnFilesRemove);
    tableRawFiles.addComponentsEnabledOnNonEmptySelection(btnSetExp);
    tableRawFiles.addComponentsEnabledOnNonEmptySelection(btnSetRep);
    tableRawFiles.fireInitialization();
    tableRawFiles.setFillsViewportHeight(true);
    // a few rows asked for: the table takes the height the page has left, and the tab fits a 1280x720 screen
    tableRawFiles.setPreferredScrollableViewportSize(new Dimension(UIScale.scale(450), 4 * tableRawFiles.getRowHeight()));
    tableRawFiles.setComponentPopupMenu(createLcmsTablePopup(tableRawFiles, tableModelRawFiles));
    scrollPaneRawFiles = new JScrollPane();
    scrollPaneRawFiles.setViewportView(tableRawFiles);
  }

  private JPopupMenu createLcmsTablePopup(final JTable table, UniqueLcmsFilesTableModel tableModelRawFiles) {
    BiFunction<String, ActionListener, JMenuItem> make = (s, l) -> {
      JMenuItem item = new JMenuItem(s);
      item.addActionListener(l);
      return item;
    };

    final JPopupMenu pop = new JPopupMenu();
    pop.add(make.apply("Remove Selected", e -> Bus.post(new MessageLcmsRemoveSelected())));
    pop.add(make.apply("Remove All", e -> Bus.post(new MessageLcmsClearFiles())));
    pop.add(make.apply("Add folder", e -> Bus.post(new MessageLcmsAddFolder())));
    pop.add(make.apply("Add files", e -> Bus.post(new MessageLcmsAddFiles())));
    pop.add(make.apply("Open in file manager", e -> {
      SwingUtilities.invokeLater(() -> {
        Point pointRel = SwingUtilities.convertPoint(pop, new Point(0, 0), table);
        log.debug("Attempt to get point rel: {}", pointRel);
        log.debug("Attempt to get point rel row: {}", table.rowAtPoint(pointRel));

        int indexTable = table.getSelectedRow();
        int indexModel = table.convertRowIndexToModel(indexTable);
        Path path = tableModelRawFiles.dataGet(indexModel).getPath();
        log.debug("User clicked on row #{} in table, #{} in mode,, mapping to file: {}", indexTable, indexModel, path);

        Path openLoc = path;
        while (openLoc != null && !Files.isDirectory(openLoc)) {
          openLoc = openLoc.toAbsolutePath().getParent();
        }
        if (openLoc == null) {
          SwingUtils.showInfoDialog(TabWorkflow.this, "Could not locate parent directory to open", "Error opening in file manager");
          return;
        }
        log.debug("Trying to open location in explorer: {}", openLoc);

        Bus.post(new MessageOpenInExplorer(openLoc));
      });
    }));

    final PopupMenuListener popListener = new PopupMenuListener() {
      @Override
      public void popupMenuWillBecomeVisible(PopupMenuEvent e) {
        SwingUtilities.invokeLater(() -> {
          Point pointRel = SwingUtilities.convertPoint(pop, new Point(0, 0), table);
          int rowAtPoint = table.rowAtPoint(pointRel);
          if (rowAtPoint > -1) {
            table.addRowSelectionInterval(rowAtPoint, rowAtPoint);
          }
        });
      }

      @Override
      public void popupMenuWillBecomeInvisible(PopupMenuEvent e) {
      }

      @Override
      public void popupMenuCanceled(PopupMenuEvent e) {
      }
    };
    pop.addPopupMenuListener(popListener);

    return pop;
  }

  private FileDrop makeFileDrop() {
    return new FileDrop(this, true, files -> {
      Predicate<File> pred = CmdMsfragger.getSupportedFilePredicate();
      List<Path> accepted = new ArrayList<>(files.length);
      for (File f : files) {
        PathUtils.traverseDirectoriesAcceptingFiles(f, pred, accepted, false);
      }
      if (!accepted.isEmpty()) {
        Bus.post(new MessageLcmsFilesAdded(accepted));
      }
    });
  }

  private static void sdrfSave(Path path, SDRFtable.SDRFtypes type, QuantLabel label, List<InputLcmsFile> files, ArrayList<String> enzymes, ArrayList<String> mods, String precTol, String prodTol, List<String> proteinHeaders, Map<String, String> instrumentMap) throws IOException {
    SDRFtable table = new SDRFtable(type, enzymes.size(), mods.size(), proteinHeaders);

    for (InputLcmsFile file : files) {
      if (label != null) {
        table.addSampleTMT(file.getPath().getFileName().toString(),
                file.getReplicate() != null ? file.getReplicate().toString() : "",
                enzymes, mods, label, precTol, prodTol, instrumentMap.get(file.getPath().getFileName().toString()));
      } else {
        table.addSampleLFQ(file.getPath().getFileName().toString(),
                file.getReplicate() != null ? file.getReplicate().toString() : "",
                enzymes, mods, precTol, prodTol, instrumentMap.get(file.getPath().getFileName().toString().trim()));
      }
    }

    table.printTable(path);
  }

  public void manifestSave(Path path) throws IOException {
    ArrayList<InputLcmsFile> files = tableModelRawFiles.dataCopy();
    String manifest = files.stream().map(f -> String.format("%s\t%s\t%s\t%s",
        f.getPath().toAbsolutePath().normalize(),
        (f.getExperiment() != null ? f.getExperiment() : ""),
        (f.getReplicate() != null ? f.getReplicate().toString() : ""),
        (f.getDataType() != null ? f.getDataType() : "")))
    .collect(Collectors.joining("\n"));
    FileUtils.write(path.toFile(), manifest, StandardCharsets.UTF_8, false);
  }

  /**
   * The lines of a manifest file, read as UTF-8 without the byte order mark that Notepad and Windows
   * PowerShell write in front of it. A file that starts with a UTF-16 byte order mark, as Windows
   * PowerShell's {@code >} writes it, is read as UTF-16.
   *
   * @throws BadInputException if the file is not text in that encoding
   */
  static List<String> readManifestLines(Path manifestPath) throws IOException {
    final byte[] bytes = Files.readAllBytes(manifestPath);
    Charset charset = StandardCharsets.UTF_8;
    int bom = 0;
    if (bytes.length >= 3 && (bytes[0] & 0xFF) == 0xEF && (bytes[1] & 0xFF) == 0xBB && (bytes[2] & 0xFF) == 0xBF) {
      bom = 3;
    } else if (bytes.length >= 2 && (bytes[0] & 0xFF) == 0xFF && (bytes[1] & 0xFF) == 0xFE) {
      charset = StandardCharsets.UTF_16LE;
      bom = 2;
    } else if (bytes.length >= 2 && (bytes[0] & 0xFF) == 0xFE && (bytes[1] & 0xFF) == 0xFF) {
      charset = StandardCharsets.UTF_16BE;
      bom = 2;
    }
    final String text;
    try {
      text = charset.newDecoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT)
          .decode(ByteBuffer.wrap(bytes, bom, bytes.length - bom))
          .toString();
    } catch (CharacterCodingException e) {
      throw new BadInputException("it is not " + (bom == 0 ? "UTF-8" : charset.name()) + " text (" + e + "); save it as UTF-8", e);
    }
    return text.lines().collect(Collectors.toList());
  }

  /**
   * The LC-MS files that the lines of a manifest list, skipping blank lines (also those of control
   * characters only, such as the Ctrl-Z that {@code copy a+b c} appends) and comments ({@code //} or
   * {@code #}; so a UNC path must be written with backslashes). A line that cannot be read is added to
   * {@code badLines} instead: its path is not a path or names no file, such as {@code C:\}, or its
   * replicate is not a whole number.
   */
  static List<InputLcmsFile> parseManifestLines(List<String> lines, Collection<String> badLines) {
    return lines.stream()
        .filter(line -> !line.trim().isEmpty()) // the same trim as the split below
        .filter(line -> !line.startsWith("//") && !line.startsWith("#"))
        .map(line -> {
          String[] split = line.trim().split("\t");
          Path p = null;
          String exp = null;
          Integer replicate = null;
          String dataType = null;
          try {
            if (split.length >= 1) {
              p = Paths.get(split[0]);
              // a root has no file name, and the checks below need the folder the file is in
              if (p.getFileName() == null || p.toAbsolutePath().getParent() == null) {
                badLines.add(line);
                return null;
              }
            }
            if (split.length >= 2) {
              exp = (split[1] == null || split[1].trim().isEmpty()) ? null : split[1].trim();
            }
            if (split.length >= 3) {
              replicate = (split[2] == null || split[2].trim().isEmpty()) ? null : Integer.parseInt(split[2].trim());
            }
            if (split.length >= 4) {
              dataType = (split[3] == null || split[3].trim().isEmpty()) ? null : split[3].trim();
            }
          } catch (Exception | IOError e) { // IOError: the working folder of a drive that does not exist
            badLines.add(line);
            return null;
          }
          return new InputLcmsFile(p, exp, replicate, dataType);
        }).filter(Objects::nonNull)
        .collect(Collectors.toList());
  }

  /** What a headless run stops with when lines of its manifest cannot be read. Lists at most 10 of them. */
  static BadInputException badManifestLines(Collection<String> badLines) {
    final int shown = 10;
    final String listed = badLines.stream().limit(shown).map(line -> "'" + line + "'").collect(Collectors.joining(", "));
    return new BadInputException(badLines.size() + (badLines.size() == 1 ? " line" : " lines")
        + " could not be read (the path must name a file, the replicate must be a whole number): " + listed
        + (badLines.size() > shown ? " and " + (badLines.size() - shown) + " more" : ""));
  }

  static void manifestLoad(TabWorkflow tabWorkflow, Path manifestPath) throws IOException {
    ArrayList<InputLcmsFile> inTable = tabWorkflow.tableModelRawFiles.dataCopy();
    List<String> lines = readManifestLines(manifestPath);
    ConcurrentLinkedDeque<String> badLines = new ConcurrentLinkedDeque<>();
    List<InputLcmsFile> listed = parseManifestLines(lines, badLines);

    if (!badLines.isEmpty()) {
      if (headless) {
        // a headless run would otherwise go on without the files of these lines
        throw badManifestLines(badLines);
      }
      SwingUtils.showWarningDialog(tabWorkflow,
          "Manifest file contained some badly formatted lines\n\n" +
          Seq.seq(badLines).toString("\n"), "Malformed manifest");
    }

    tabWorkflow.showSkippedDiaTracerOutputs(Seq.seq(listed).map(InputLcmsFile::getPath).filter(DiaTracerOutput::isOutput).toList());
    List<InputLcmsFile> loaded = Seq.seq(listed).filter(f -> !DiaTracerOutput.isOutput(f.getPath())).toList();

    // Validate file and directory names for disallowed characters
    List<String> badPaths = new ArrayList<>();
    for (InputLcmsFile f : loaded) {
      Path p = f.getPath();
      Set<String> dirReasons = InputLcmsFile.validatePath(p.toAbsolutePath().getParent().toString());
      Set<String> fnReasons = InputLcmsFile.validateFilename(p.getFileName().toString());
      if (!dirReasons.isEmpty() || !fnReasons.isEmpty()) {
        badPaths.add(p + " (" + String.join(", ", dirReasons) + (dirReasons.isEmpty() || fnReasons.isEmpty() ? "" : ", ") + String.join(", ", fnReasons) + ")");
      }
    }

    if (!badPaths.isEmpty()) {
      String message = "The following files have disallowed characters in their file or directory names:\n" + String.join("\n", badPaths);
      SwingUtils.showWarningDialog(tabWorkflow, message, "Cannot load files with bad paths");
      if (headless) {
        System.exit(1);
      } else {
        return;
      }
    }

    List<Path> notExist = loaded.stream().map(InputLcmsFile::getPath).filter(p -> !Files.exists(p))
        .collect(Collectors.toList());
    Set<Path> inTablePaths = inTable.stream().map(InputLcmsFile::getPath).collect(Collectors.toSet());
    if (inTable.isEmpty()) {
      tabWorkflow.showSkippedFiles(notExist);
      tabWorkflow.addDetectingDataTypes(Seq.seq(loaded).filter(f -> !notExist.contains(f.getPath())).toList());
    } else {
      Set<Path> addedPaths = loaded.stream().map(f -> f.getPath().getFileName()).collect(Collectors.toSet());
      boolean hasMatchingPaths = inTable.stream().map(f -> f.getPath().getFileName()).anyMatch(addedPaths::contains);
      if (hasMatchingPaths) {
        String[] choices = {"Keep only from file", "Append new from file", "Keep current, but update exp/replicates"};
        String message = "Looks like the manifest you're adding contains\n"
            + "file names matching files already in the list.\n\n"
            + "What would you like to do with entries from the manifest?";
        int choice = SwingUtils.showChoiceDialog(tabWorkflow, "Action choice", message, choices, 0);
        if (choice == 0) {
          tabWorkflow.tableModelRawFiles.dataClear();
          tabWorkflow.showSkippedFiles(notExist);
          tabWorkflow.addDetectingDataTypes(Seq.seq(loaded).filter(f -> !notExist.contains(f.getPath())).toList());
        } else if (choice == 1) {
          tabWorkflow.showSkippedFiles(notExist);
          tabWorkflow.addDetectingDataTypes(Seq.seq(loaded)
              .filter(f -> !notExist.contains(f.getPath()))
              .filter(f -> !inTablePaths.contains(f.getPath()))
              .toList());
        } else {
          tabWorkflow.tableModelRawFiles.dataClear();
          List<InputLcmsFile> updated = new ArrayList<>();
          for (InputLcmsFile existing : inTable) {
            InputLcmsFile toCopyFrom = loaded.stream()
                .filter(f -> f.getPath().getFileName().equals(existing.getPath().getFileName()))
                .findFirst().orElse(existing);
            // a line without a data type keeps the one in the list
            updated.add(toCopyFrom == existing || toCopyFrom.isDataTypeChosen()
                ? existing.withGroup(toCopyFrom.getExperiment(), toCopyFrom.getReplicate())
                : new InputLcmsFile(existing.getPath(), toCopyFrom.getExperiment(), toCopyFrom.getReplicate(), toCopyFrom.getDataType()));
          }
          tabWorkflow.tableModelRawFiles.dataAddAll(updated);
          tabWorkflow.showDataTypeSummary(null); // no file added, and the manifest may have set data types
        }
      } else {
        tabWorkflow.showSkippedFiles(notExist);
        tabWorkflow.addDetectingDataTypes(Seq.seq(loaded)
            .filter(f -> !notExist.contains(f.getPath()))
            .filter(f -> !inTablePaths.contains(f.getPath()))
            .toList());
      }
    }
  }

  private void showSkippedFiles(List<Path> skipped) {
    if (skipped.isEmpty())
      return;
    if (Fragpipe.headless) {
      log.error("Some loaded files don't exist. Please double check.");
      for (Path p : skipped) {
        log.error(p.toAbsolutePath().normalize().toString());
      }
      System.exit(1);
    } else {
      JOptionPane.showMessageDialog(this, Dialogs.asMessage(createMissingFilesPanel(skipped), true),
          MISSING_FILES_TITLE, JOptionPane.INFORMATION_MESSAGE);
    }
  }

  /** The title of the message that the files a manifest lists do not exist. */
  static final String MISSING_FILES_TITLE = "Files not found";
  /** The title of the message that diaTracer output files are not loaded. */
  static final String DIATRACER_SKIPPED_TITLE = "diaTracer output not loaded";
  /** The most rows of files a message about files it does not add or load shows before its table scrolls. */
  static final int SKIPPED_FILES_ROWS = 10;

  /** The panel of the message that the files a manifest lists, {@code missing}, do not exist and are not loaded. */
  static JPanel createMissingFilesPanel(List<Path> missing) {
    return createSkippedFilesPanel("Some loaded files don't exist. Will be skipped.", "Missing files", missing);
  }

  /**
   * The panel of a message about files that are not loaded, for a resizable option pane: {@code html}, wrapped at a
   * message's width, then the files under {@code header} ({@link #skippedFilesScroll}).
   */
  private static JPanel createSkippedFilesPanel(String html, String header, List<Path> skipped) {
    final JTable table = SwingUtils.tableFromData(Arrays.asList(header),
        skipped.stream().map(Collections::singletonList).collect(Collectors.toList()));
    final FormGroup panel = new FormGroup(1);
    panel.span(Dialogs.message(html), false);
    panel.unrel().spanToBottom(skippedFilesScroll(table, skipped.size()));
    return panel;
  }

  /**
   * {@code table} of {@code rows} files in a scroll pane that shows up to {@value #SKIPPED_FILES_ROWS} of them, each
   * column as wide as its widest cell, capped to the screen's work area: a message's list of files.
   */
  private static JScrollPane skippedFilesScroll(JTable table, int rows) {
    return WorkArea.capScroll(new JScrollPane(Dialogs.visibleRows(table, Math.min(rows, SKIPPED_FILES_ROWS))));
  }

  /**
   * diaTracer output is never loaded as an input. Its .d is loaded instead, and the run reuses the
   * output next to it. A headless run stops: without these files it would not analyze what the
   * manifest lists.
   */
  private void showSkippedDiaTracerOutputs(List<Path> skipped) {
    if (skipped.isEmpty())
      return;
    if (Fragpipe.headless) {
      log.error(DIATRACER_NOT_LOADED + " " + DIATRACER_INSTEAD + " Please remove these files from the manifest:");
      for (Path p : skipped) {
        log.error(p.toAbsolutePath().normalize().toString());
      }
      System.exit(1);
    } else {
      JOptionPane.showMessageDialog(this, Dialogs.asMessage(createSkippedDiaTracerOutputsPanel(skipped), true),
          DIATRACER_SKIPPED_TITLE, JOptionPane.INFORMATION_MESSAGE);
    }
  }

  private static final String DIATRACER_NOT_LOADED = "diaTracer output (*" + DiaTracerOutput.SUFFIX + ") is not loaded.";
  private static final String DIATRACER_INSTEAD = "Load the .d next to it with data type DIA instead: the run reuses the "
      + "existing " + DiaTracerOutput.SUFFIX + " file.";

  /** The panel of the message that the {@code skipped} diaTracer output files are not loaded. */
  static JPanel createSkippedDiaTracerOutputsPanel(List<Path> skipped) {
    return createSkippedFilesPanel(DIATRACER_NOT_LOADED + " These files are skipped. " + DIATRACER_INSTEAD,
        "Skipped files", skipped);
  }

  private static final FileNameEndingFilter fileNameEndingFilter = new FileNameEndingFilter("Fragpipe manifest", manifestExt);

  @Subscribe(threadMode = ThreadMode.POSTING)
  public void on(MessageManifestSave m) {
    Path path = getSaveFilePath(m.path, ThisAppProps.CONFIG_SAVE_LOCATION, fileNameEndingFilter, manifestExt, m.quite, this);

    if (path != null) {
      propsVarSet(ThisAppProps.CONFIG_SAVE_LOCATION, path.toAbsolutePath().getParent().toString());
      try {
        manifestSave(path);
      } catch (IOException e) {
        SwingUtils.showErrorDialogWithStacktrace(e, this);
      }
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageManifestLoad m) {
    if (Fragpipe.headless) {
      Fragpipe.loadManifestStep.run(() -> loadManifestFile(Fragpipe.manifestFile == null ? null : Fragpipe.manifestFile.toFile()), this);
      return;
    }
    String loc = propsVarGet(ThisAppProps.CONFIG_SAVE_LOCATION);
    JFileChooser fc = FileChooserUtils.builder("Load manifest").paths(Stream.of(loc)).mode(FcMode.ANY).approveButton("Load").multi(false).acceptAll(true).filters(Collections.singletonList(fileNameEndingFilter)).create();
    fc.setFileFilter(fileNameEndingFilter);
    if (JFileChooser.APPROVE_OPTION == fc.showOpenDialog(this) && fc.getSelectedFile() != null) {
      final File f = fc.getSelectedFile();
      Fragpipe.loadManifestStep.run(() -> loadManifestFile(f), this);
    }
  }

  private void loadManifestFile(File f) throws IOException {
    if (f == null) {
      throw new FileNotFoundException("No manifest file was given");
    }
    propsVarSet(ThisAppProps.CONFIG_SAVE_LOCATION, f.getAbsoluteFile().getParent());
    manifestLoad(this, f.toPath());
    adjustToolsBasedOnDataTypes();
  }

  @Subscribe(threadMode = ThreadMode.POSTING)
  public void on(MessageSDRFsave m) {
    Path path = getSaveFilePath(m.path, ThisAppProps.CONFIG_SAVE_LOCATION, fileNameEndingFilter, sdrfExt, m.quiet, this);

    if (path != null) {
      propsVarSet(ThisAppProps.CONFIG_SAVE_LOCATION, path.toAbsolutePath().getParent().toString());
      // the run's files and settings as it was configured: the GUI's may be the next run's by now
      final List<InputLcmsFile> files = m.files != null ? m.files : tableModelRawFiles.dataCopy();
      final TabMsfragger.SdrfSearch search = m.search != null ? m.search : getStickyStrict(TabMsfragger.class).getSdrfSearch();
      try {
        Map<String, String> instrumentMap = TabMsfragger.getInstrumentMap(m.logText);
        sdrfSave(path, m.type, m.label, files, search.enzymes, search.mods, search.precTol, search.prodTolString(m.logText), m.proteinHeaders, instrumentMap);
      } catch (IOException e) {
        SwingUtils.showErrorDialogWithStacktrace(e, this);
      }
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageLcmsGroupAction m) {
    log.debug("Got MessageLcmsGroupAction of type: {}", m.type.toString());

    switch (m.type) {

      case CONSECUTIVE_EXP:
        this.actionConsecutiveExperiment();
        break;
      case CONSECUTIVE_REP:
        this.actionConsecutiveBioreplicate();
        break;
      case CONSECUTIVE_REP_BY_EXP:
        this.actionConsecutiveBioreplicateByExperiment();
        break;
      case BY_PARENT_DIR:
        this.actionByParentDir();
        break;
      case BY_FILE_NAME:
        this.actionByFileName();
        break;
      case SET_EXP:
        this.actionSetExt();
        break;
      case SET_REP:
        this.actionSetRep();
        break;
      case SET_DDA:
        this.actionSetDataType("DDA");
        break;
      case SET_DIA:
        this.actionSetDataType("DIA");
        break;
      case SET_GPF_DIA:
        this.actionSetDataType("GPF-DIA");
        break;
      case SET_DIA_QUANT:
        this.actionSetDataType("DIA-Quant");
        break;
      case SET_DIA_LIB:
        this.actionSetDataType("DIA-Lib");
        break;
      case SET_DDA_PLUS:
        this.actionSetDataType("DDA+");
        break;
      case CLEAR_EXP:
        this.actionClearGroupsExperiment();
        break;
      case CLEAR_REP:
        this.actionClearGroupsBioreplicate();
        break;
      default:
        throw new IllegalStateException("Unknown enum option: " + m.type);
    }

    postFileListUpdate();
    adjustToolsBasedOnDataTypes();
  }

  // Whether diaTracer runs is decided from the input files (DiaTracerPanel) and the steps that read
  // its output (FragpipeRun.isDiaTracerOutputRead), not here.
  // Package-private for TabRun's "Load previous job", which fills the table through manifestLoad.
  void adjustToolsBasedOnDataTypes() {
    // DIA-NN and FragDIA read only files typed DIA or DIA-Quant.
    Bus.post(new NoteConfigDiaQuant(hasDataType("DIA") || hasDataType("DIA-Quant")));

    if (hasDataType("DIA") || hasDataType("DIA-Lib") || hasDataType("GPF-DIA")) {
      Bus.post(new NoteConfigUmpire(true));
      Bus.post(new NoteConfigTmtI(false));
    } else if (hasDataType("DDA+")) {
      Bus.post(new NoteConfigUmpire(false));
      Bus.post(new NoteConfigTmtI(false));
    } else {
      Bus.post(new NoteConfigUmpire(false));
      Bus.post(new NoteConfigTmtI(true));
      // diaTracer and DIA-Umpire disable these for DIA input, and nothing else enables them again
      // once only DDA input is left, e.g. after a .d loaded as DIA is set to DDA. An empty list is
      // left as it is: the files added to it adjust the tools again.
      if (tableModelRawFiles.dataSize() > 0) {
        Bus.post(new NoteConfigPeptideProphet(true));
        Bus.post(new NoteConfigPtmShepherd(true));
      }
    }
  }

  private void actionClearGroupsExperiment() {
    UniqueLcmsFilesTableModel m = this.tableModelRawFiles;

    for (int i = 0, sz = m.dataSize(); i < sz; i++) {
      InputLcmsFile f = m.dataGet(i);
      m.dataSet(i, f.withGroup(ThisAppProps.DEFAULT_LCMS_EXP_NAME, f.getReplicate()));
    }
  }

  private void actionClearGroupsBioreplicate() {
    UniqueLcmsFilesTableModel m = this.tableModelRawFiles;

    for (int i = 0, sz = m.dataSize(); i < sz; i++) {
      InputLcmsFile f = m.dataGet(i);
      m.dataSet(i, f.withGroup(f.getExperiment(), null));
    }
  }

  private void actionSetExt() {
    final UniqueLcmsFilesTableModel m = this.tableModelRawFiles;
    List<Integer> selectedRows = Arrays.stream(this.tableRawFiles.getSelectedRows())
        .mapToObj(tableRawFiles::convertRowIndexToModel).collect(Collectors.toList());

    SetExpDialog setExpDialog = new SetExpDialog(SwingUtils.findParentFrame(this));
    setExpDialog.setVisible(true);
    if (setExpDialog.isOk()) {
      for (int i : selectedRows) {
        InputLcmsFile f = m.dataGet(i);
        m.dataSet(i, f.withGroup(setExpDialog.getExperimentName(), f.getReplicate()));
      }
    }
  }

  private void actionSetRep() {
    final UniqueLcmsFilesTableModel m = this.tableModelRawFiles;
    List<Integer> selectedRows = Arrays.stream(this.tableRawFiles.getSelectedRows())
        .mapToObj(tableRawFiles::convertRowIndexToModel).collect(Collectors.toList());

    SetRepDialog setRepDialog = new SetRepDialog(SwingUtils.findParentFrame(this));
    setRepDialog.setVisible(true);
    if (setRepDialog.isOk()) {
      for (int i : selectedRows) {
        InputLcmsFile f = m.dataGet(i);
        m.dataSet(i, f.withGroup(f.getExperiment(), setRepDialog.getReplicate()));
      }
    }
  }

  private void actionSetDataType(String dataType) {
    final UniqueLcmsFilesTableModel m = this.tableModelRawFiles;
    List<Integer> selectedRows = Arrays.stream(this.tableRawFiles.getSelectedRows()).mapToObj(tableRawFiles::convertRowIndexToModel).collect(Collectors.toList());
    if (selectedRows.isEmpty()) {
      for (int i = 0; i < m.dataSize(); ++i) {
        InputLcmsFile f = m.dataGet(i);
        m.dataSet(i, new InputLcmsFile(f.getPath(), f.getExperiment(), f.getReplicate(), dataType));
      }
    } else {
      for (int i : selectedRows) {
        InputLcmsFile f = m.dataGet(i);
        m.dataSet(i, new InputLcmsFile(f.getPath(), f.getExperiment(), f.getReplicate(), dataType));
      }
    }
  }

  private void actionByFileName() {
    UniqueLcmsFilesTableModel m = this.tableModelRawFiles;

    for (int i = 0, sz = m.dataSize(); i < sz; i++) {
      InputLcmsFile f = m.dataGet(i);
      String group = StringUtils.upToLastDot(f.getPath().getFileName().toString());
      m.dataSet(i, f.withGroup(group, null));
    }
  }

  private void actionByParentDir() {
    UniqueLcmsFilesTableModel m = this.tableModelRawFiles;

    for (int i = 0, sz = m.dataSize(); i < sz; i++) {
      InputLcmsFile f = m.dataGet(i);
      int count = f.getPath().getNameCount();
      String group = count - 2 >= 0
          ? f.getPath().getName(count - 2).toString()
          : f.getPath().getName(count - 1).toString();
      m.dataSet(i, f.withGroup(group, null));
    }
  }

  private void actionConsecutiveExperiment() {
    UniqueLcmsFilesTableModel m = this.tableModelRawFiles;
    for (int i = 0, sz = m.dataSize(); i < sz; i++) {
      InputLcmsFile f = m.dataGet(i);
      m.dataSet(i, f.withGroup(String.valueOf(i + 1), f.getReplicate()));
    }
  }

  private void actionConsecutiveBioreplicate() {
    UniqueLcmsFilesTableModel m = this.tableModelRawFiles;
    for (int i = 0, sz = m.dataSize(); i < sz; i++) {
      InputLcmsFile f = m.dataGet(i);
      m.dataSet(i, f.withGroup(f.getExperiment(), i + 1));
    }
  }

  private void actionConsecutiveBioreplicateByExperiment() {
    UniqueLcmsFilesTableModel m = this.tableModelRawFiles;
    Map<String, Integer> experimentReplicateMap = new HashMap<>();
    for (int i = 0, sz = m.dataSize(); i < sz; i++) {
      InputLcmsFile f = m.dataGet(i);
      String experiment = f.getExperiment();
      Integer replicate = experimentReplicateMap.get(experiment);
      if (replicate == null) {
        replicate = 1;
      } else {
        ++replicate;
      }
      experimentReplicateMap.put(experiment, replicate);
      m.dataSet(i, f.withGroup(f.getExperiment(), replicate));
    }
  }

  public Map<String, LcmsFileGroup> getLcmsFileGroups() {
    List<InputLcmsFile> lcmsInputs = tableModelRawFiles.dataCopy();
    Map<String, List<InputLcmsFile>> mapGroup2Files = lcmsInputs.stream()
        .collect(Collectors.groupingBy(InputLcmsFile::getGroup));

    Map<String, LcmsFileGroup> result = new TreeMap<>();
    for (Entry<String, List<InputLcmsFile>> e : mapGroup2Files.entrySet()) {
      result.put(e.getKey(), new LcmsFileGroup(e.getKey(), e.getValue()));
    }

    return result;
  }

  public Map<String, LcmsFileGroup> getLcmsFileGroups2() {
    List<InputLcmsFile> lcmsInputs = tableModelRawFiles.dataCopy();
    Map<String, List<InputLcmsFile>> mapGroup2Files = lcmsInputs.stream()
        .collect(Collectors.groupingBy(InputLcmsFile::getGroup2));

    Map<String, LcmsFileGroup> result = new TreeMap<>();
    for (Entry<String, List<InputLcmsFile>> e : mapGroup2Files.entrySet()) {
      result.put(e.getKey(), new LcmsFileGroup(e.getKey(), e.getValue()));
    }

    return result;
  }

  public List<InputLcmsFile> getLcmsFiles() {
    return tableModelRawFiles.dataCopy();
  }

  private void updateSelectedFilesTextField() {
    int totalRows = tableModelRawFiles.getRowCount();
    int selectedRows = tableRawFiles.getSelectedRows().length;
    numSelectedFilesLabel.setText("Total raw files: " + totalRows + ", Selected raw files: " + selectedRows);
  }

  public boolean hasDataType(String dataType) {
    for (InputLcmsFile inputLcmsFile : tableModelRawFiles.dataCopy()) {
      if (inputLcmsFile.getDataType().contentEquals(dataType)) {
        return true;
      }
    }
    return false;
  }

  public static Path getSaveFilePath(Path inputPath, String defaultSaveDir, FileNameEndingFilter filenameFilter, String fileExtension, boolean quiet, Component parent) {
    Path path = inputPath;
    if (path == null) {
      String loc = propsVarGet(defaultSaveDir);
      JFileChooser fc = FileChooserUtils.builder("Path to save file").paths(Stream.of(loc)).mode(FcMode.FILES_ONLY).approveButton("Save").multi(false).acceptAll(true).filters(Collections.singletonList(filenameFilter)).create();
      fc.setFileFilter(filenameFilter);
      if (JFileChooser.APPROVE_OPTION == fc.showSaveDialog(parent)) {
        String s = fc.getSelectedFile().getAbsolutePath();
        if (!s.endsWith(fileExtension)) {
          s += fileExtension;
        }
        path = Paths.get(s);
      }
    }

    if (path != null) {
      propsVarSet(defaultSaveDir, path.toAbsolutePath().getParent().toString());
      try {
        if (quiet) {
          Files.deleteIfExists(path);
        } else if (Files.exists(path)) {
          if (!SwingUtils.showConfirmDialogShort(parent, "File exists, overwrite?\n\n" + path)) {
            return null;
          } else {
            Files.deleteIfExists(path);
          }
        }
        return path;
      } catch (IOException e) {
        SwingUtils.showErrorDialogWithStacktrace(e, parent);
      }
    }
    return null;
  }

  private void actionLoadSelectedWorkflow(ActionEvent e) {
    if (restoringLoadedWorkflow) {
      return;
    }
    uiComboWorkflows.hidePopup(); // Make the popup disappear in case it is still open when loading the (custom) workflow
    String workflow = (String) uiComboWorkflows.getSelectedItem();
    log.debug("Load workflow button clicked: {}", workflow);
    if (workflow == null || workflow.equalsIgnoreCase("Custom")) {
      final String propWorkflowDir = "workflow.last-save-dir";
      JFileChooser fc = FileChooserUtils.builder("Select the Workflow file to load").multi(false).mode(FcMode.FILES_ONLY).acceptAll(true).approveButton("Select workflow").paths(Stream.of(propsVarGet(propWorkflowDir), FragpipeLocations.get().getDirWorkflows().toString())).create();
      fc.setFileFilter(new FileNameExtensionFilter("workflow files", "workflow"));
      if (fc.showOpenDialog(this) != JFileChooser.APPROVE_OPTION) {
        log.debug("User cancelled workflow loading");
        return;
      }

      log.debug("Loading workflow/ui state: {}", workflow);
      if (!loadCustomWorkflow(this, fc.getSelectedFile().toPath(), workflow)) {
        restoreLoadedWorkflow();
      }
    } else {
      log.debug("Loading workflow/ui state: {}", workflow);
      PropsFile propsFile = workflows.get(workflow);
      if (propsFile == null) {
        SwingUtils.showErrorDialog(this, "Couldn't load workflow file: " + workflow, "Workflow loading error");
        return;
      }

      // Read into a new copy, so that a line deleted from the file since it was last read is gone too.
      log.debug("Reloading file from disk, in case it has changed: {}", propsFile.getPath());
      if (propsFile.isBackingFileExists()) {
        final PropsFile reread = new PropsFile(propsFile.getPath(), propsFile.getComments()[0]);
        try {
          reread.load();
          propsFile = reread;
          workflows.put(workflow, reread);
        } catch (IOException ex) {
          SwingUtils.showErrorDialogWithStacktrace(ex, this, true);
          log.error("Error re-loading workflow file", ex);
        }
      }

      if (TabQuant.refuseWorkflow(this, propsFile, propsFile.getPath())) {
        restoreLoadedWorkflow();
        return;
      }
      if (propsFile.containsKey("workflow.workflow-option")) {
        propsFile.setProperty("workflow.workflow-option", workflow);
      }
      removeDiannExecutable(propsFile);
      rememberLoadedWorkflow(propsFile.getProperty(PROP_WORKFLOW_DESC, "Description not present"));
      Bus.post(new MessageLoadUi(propsFile, true, false));
    }
  }

  /** Records the workflow now loaded, whose dropdown entry is the selected one, with its description. */
  private void rememberLoadedWorkflow(String description) {
    loadedWorkflowItem = uiComboWorkflows.getSelectedItem();
    loadedWorkflowDesc = description;
  }

  /**
   * Puts the dropdown entry and description of the workflow the tabs hold back, after a workflow picked in the dropdown
   * was not loaded. Before any workflow has loaded there is nothing to put back.
   */
  private void restoreLoadedWorkflow() {
    if (loadedWorkflowItem == null) {
      return;
    }
    restoringLoadedWorkflow = true;
    try {
      uiComboWorkflows.setSelectedItem(loadedWorkflowItem);
    } finally {
      restoringLoadedWorkflow = false;
    }
    setWorkflowDescription(loadedWorkflowDesc);
  }

  /** As {@link #loadCustomWorkflow(Component, Consumer, Path, String)}, showing the description in the Workflow tab. */
  static boolean loadCustomWorkflow(TabWorkflow tabWorkflow, Path workflowPath, String workflowName) {
    return loadCustomWorkflow(tabWorkflow, description -> {
      tabWorkflow.setWorkflowDescription(description);
      tabWorkflow.rememberLoadedWorkflow(description);
    }, workflowPath, workflowName);
  }

  /**
   * Loads the workflow file {@code workflowPath} in the GUI as the workflow {@code workflowName}, and shows its
   * description with {@code showDescription}. The tools folder and the DIA-NN executable it may name are left out:
   * they are likely another computer's. A workflow that turns on more than one quantification step is not loaded,
   * and its description is not shown ({@link TabQuant#refuseWorkflow}).
   *
   * @return whether the workflow was loaded
   */
  static boolean loadCustomWorkflow(Component parent, Consumer<String> showDescription, Path workflowPath, String workflowName) {
    PropsFile propsFile = FragpipeLocations.get().tryLoadSilently(workflowPath, "user");
    if (propsFile == null) {
      SwingUtils.showErrorDialog(parent, "Couldn't load workflow file: " + workflowName, "Workflow loading error");
      return false;
    }
    if (TabQuant.refuseWorkflow(parent, propsFile, workflowPath)) {
      return false;
    }

    if (propsFile.containsKey("workflow.workflow-option")) {
      propsFile.setProperty("workflow.workflow-option", workflowName);
    }

    // Do not load the config paths from the workflow, which likely to be the paths in another user's computer.
    propsFile.remove(ToolsFolder.KEY);
    removeDiannExecutable(propsFile);

    showDescription.accept(propsFile.getProperty(PROP_WORKFLOW_DESC, "Description not present"));
    propsVarSet(PROP_WORKFLOW_SAVEDIR, propsFile.getPath().toAbsolutePath().getParent().toString());

    Bus.post(new MessageLoadUi(propsFile, true, false));
    return true;
  }

  public static class LcmsFileAddition {
    public List<Path> paths;
    public List<Path> toAdd;

    public LcmsFileAddition(List<Path> paths, List<Path> toAdd) {
      this.paths = paths;
      this.toAdd = toAdd;
    }
  }
}
