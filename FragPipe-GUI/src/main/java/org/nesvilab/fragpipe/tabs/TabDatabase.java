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

import static org.nesvilab.fragpipe.Fragpipe.philosopherBinPath;
import static org.nesvilab.fragpipe.Version.PROGRAM_TITLE;

import java.awt.event.ActionEvent;
import java.awt.event.ItemEvent;
import java.io.IOException;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.nio.file.AccessDeniedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JEditorPane;
import javax.swing.JFileChooser;
import javax.swing.JPanel;
import javax.swing.filechooser.FileNameExtensionFilter;
import org.greenrobot.eventbus.Subscribe;
import org.greenrobot.eventbus.ThreadMode;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.DownloadDbHelper;
import org.nesvilab.fragpipe.api.Notifications;
import org.nesvilab.fragpipe.cmd.CmdFragMeta;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.messages.MessageDbNewPath;
import org.nesvilab.fragpipe.messages.MessageDecoyTag;
import org.nesvilab.fragpipe.messages.MessageUiRevalidate;
import org.nesvilab.fragpipe.messages.NoteConfigDatabase;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.utils.FastaUtils;
import org.nesvilab.utils.FastaUtils.FastaContent;
import org.nesvilab.utils.FastaUtils.FastaDecoyPrefixSearchResult;
import org.nesvilab.utils.PathUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Card;
import org.nesvilab.utils.swing.ContentChangedFocusAdapter;
import org.nesvilab.utils.swing.FieldWidth;
import org.nesvilab.utils.swing.FileChooserUtils;
import org.nesvilab.utils.swing.FileChooserUtils.FcMode;
import org.nesvilab.utils.swing.FormEntry;
import org.nesvilab.utils.swing.FormGroup;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.JPanelWithEnablement;
import org.nesvilab.utils.swing.MigUtils;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.UiCheck;
import org.nesvilab.utils.swing.UiCombo;
import org.nesvilab.utils.swing.UiSpinnerDouble;
import org.nesvilab.utils.swing.UiSpinnerInt;
import org.nesvilab.utils.swing.UiText;
import org.nesvilab.utils.swing.UiUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class TabDatabase extends JPanelWithEnablement {
  private static final Logger log = LoggerFactory.getLogger(TabDatabase.class);
  private static final MigUtils mu = MigUtils.get();
  public static final String TAB_PREFIX = "database.";
  public static final String TIP_DB_PATH = "tip.db.path";
  public static final long databaseSizeLimit = 1 << 30L;
  private static final String TIP_DB_DOWNLOAD = "tip.db.download";
  public static final Pattern disallowedFastaPattern = Pattern.compile("[^A-Za-z0-9_:\\\\/.+-]");
  private static final String FRAGMETA_PREFIX = "fragmeta.";
  private static final String URL_CONTAMINANTS = "https://www.thegpm.org/crap/";
  private static final String URL_FORMAT_RULES =
      "https://github.com/Nesvilab/philosopher/wiki/How-to-Prepare-a-Protein-Database#header-formatting";
  /**
   * Where an MGnify catalogue's genomes-all_metadata.tsv is, in both FragMeta tooltips. A tooltip is HTML
   * that {@link SwingUtils#makeHtml} does not escape, so the placeholders' angle brackets are entities.
   */
  private static final String TIP_MGNIFY_METADATA = "For each available environment, it is at\n"
      + "https://ftp.ebi.ac.uk/pub/databases/metagenomics/mgnify_genomes/&lt;environment&gt;/&lt;version&gt;/genomes-all_metadata.tsv,\n"
      + "e.g. human-gut/v2.0.2. Use the environment and version that the FASTA file comes from.";

  private UiText uiTextDbPath;
  private UiText uiTextDecoyTag;
  private JEditorPane epDbInfo;
  /** The text last given to {@link #epDbInfo}, so that a refresh with the same text lays out nothing. */
  private String dbInfoText = "";
  private JButton btnDownload;
  private JButton btnUpdate;
  private UiCheck uiCheckRunFragMeta;
  private JPanel panelFragMeta;
  /** The FASTA card's group, whose label column the FragMeta card's first one lines up with. */
  private FormGroup groupFasta;
  private UiCombo uiComboDbType;
  private UiText uiTextTaxonomyFile;
  private JComponent[] taxonomyFileRow;
  private UiSpinnerInt uiSpinerMinUniqPeptCnt;
  private UiSpinnerDouble uiSpinnerMinDominanceRatio;
  private UiText uiTextHostName;
  private UiSpinnerInt uiSpinnerIterations;
  private UiText uiTextCmdLineOpts;

  public TabDatabase() {
    init();
    initMore();
  }

  private void initMore() {
    updateEnabledStatus(btnDownload, true);
    Bus.register(this);
    Bus.postSticky(this);
  }

  private void init() {
    this.setLayout(FormLayouts.page());

    add(createCardDbSelection());

    // the FragMeta card's title; it enables panelFragMeta, the card's content, which does not hold it
    uiCheckRunFragMeta = UiUtils.createUiCheck("Metaproteomics database preparation (FragMeta, beta)", false);
    uiCheckRunFragMeta.setToolTipText("Run FragMeta metaproteomics database preparation (beta)"); // its text until it titled the card
    uiCheckRunFragMeta.setName(FRAGMETA_PREFIX + "run-fragmeta");

    final FormGroup groupFragMeta = createPanelFragMeta();
    panelFragMeta = groupFragMeta;
    final Card cardFragMeta = new Card(uiCheckRunFragMeta);
    cardFragMeta.add(panelFragMeta);
    add(cardFragMeta);
    // one first label column down the two cards
    FormGroup.alignLabels(groupFasta, groupFragMeta);

    SwingUtils.setEnablementUpdater(this, panelFragMeta, uiCheckRunFragMeta);
  }

  private FormEntry.Builder fe(JComponent comp, String name) {
    return Fragpipe.fe(comp, name, TAB_PREFIX);
  }

  private Card createCardDbSelection() {

    uiTextDbPath = FieldWidth.set(UiUtils.uiTextBuilder().cols(5).create(), FieldWidth.FILL);
    Path defaultDbPath = FragpipeLocations.get().getOrMakeDirInRoot("databases");
    if (defaultDbPath != null) {
      uiTextDbPath.setText(defaultDbPath.toString());
      Bus.post(new MessageDbNewPath(defaultDbPath.toString()));
    }
    uiTextDbPath.addFocusListener(new ContentChangedFocusAdapter(uiTextDbPath, (s, s2) -> {
      Bus.post(new MessageDbNewPath(s2));
    }));
    FormEntry feDbPath = fe(uiTextDbPath, "db-path").label("FASTA file path").create();
    JButton btnBrowse = feDbPath.browseButton("Browse", "Select FASTA file",
        () -> createFilechooserFasta(uiTextDbPath),
        paths -> Bus.post(new MessageDbNewPath(paths.get(0).toString())));
    btnDownload = UiUtils.createButton("Download", this::actionDbDownload);
    btnUpdate = UiUtils.createButton("Add decoys", this::actionDbAddDecoys);

    String defaultTag = Fragpipe.propsFix().getProperty(ThisAppProps.PROP_TEXTFIELD_DECOY_TAG);
    uiTextDecoyTag = UiUtils.uiTextBuilder().cols(12).text(defaultTag).create();
    FormEntry feDecoyTag = fe(uiTextDecoyTag, "decoy-tag").label("Decoy protein prefix")
        .tooltip( "Decoys are used for FDR estimation.\n"
            + "Decoy proteins in the database are identified by this prefix in\n"
            + "their headers. If you're unsure what tag is used in your protein\n"
            + "database, use the Try auto-detect tag button to see what proportion\n"
            + "of sequences in the given database contain a decoy tag.").create();
    JButton btnDecoyDetect = feDecoyTag.button("Try auto-detect tag", "Input decoy tag",
        this::actionDetectDecoys);

    epDbInfo = SwingUtils.createClickableHtml(true, "");

    uiTextDecoyTag.addFocusListener(new ContentChangedFocusAdapter(uiTextDecoyTag, (s, s2) -> {
      validateFasta(getFastaPath());
    }));

    final FormGroup g = new FormGroup(1);
    g.row(feDbPath, btnBrowse, btnDownload, btnUpdate);
    g.row(feDecoyTag, btnDecoyDetect, epDbInfo);
    // the help pane that sat under the card, as two notes; their links open as the pane's did, and each icon's tooltip
    // holds the pane's wording with the addresses
    g.unrel().span(new Note("<b>Browse</b> for a FASTA file from an earlier " + PROGRAM_TITLE + " analysis, or "
        + "<b>Download</b> one from UniProt; for several organisms, list their proteome IDs separated by commas, "
        + "e.g. UP000005640,UP000464024 for human + COVID-19.",
        "\"Browse\" to select a FASTA file from a previous " + PROGRAM_TITLE + " analysis, or \"Download\" to "
            + "retrieve a new one from UniProt.\n"
            + "To download a database containing two or more organisms during 'Download', list all UniProt proteome "
            + "IDs separated by commas, e.g., UP000005640,UP000464024 to get a combined human + COVID-19 database."));
    g.span(new Note("<b>Important:</b> sequence headers must follow certain <a href=\"" + URL_FORMAT_RULES
        + "\">format rules</a>. <b>Add decoys</b> appends decoy sequences and/or common <a href=\""
        + URL_CONTAMINANTS + "\">contaminant sequences</a>.",
        "Use \"Add decoys\" to append decoy sequences and/or add common contaminant sequences ("
            + URL_CONTAMINANTS + ").\n"
            + "IMPORTANT: Sequence headers must follow certain format rules (" + URL_FORMAT_RULES + ").")
        .followLinks());
    groupFasta = g;

    final Card card = new Card("FASTA sequence database");
    card.add(g);
    return card;
  }

  private void actionDbAddDecoys(ActionEvent event) {
    String fasta = getFastaPath();
    if (StringUtils.isBlank(fasta)) {
      SwingUtils.showInfoDialog(this, "Select a FASTA file first.", "Select FASTA file");
      return;
    }
    Path fastaPath = PathUtils.existing(fasta);
    if (fastaPath == null) {
      SwingUtils.showInfoDialog(this, "FASTA file does not exist.", "Select FASTA file");
      return;
    }
    String[] opts = new String[]{"Add decoys", "Add decoys and contaminants", "Cancel"};
    int choice = SwingUtils.showChoiceDialog(this, "Update FASTA file", "What would you like to do?", opts, 2);
    if (choice < 0 || choice >= opts.length - 1) {
      log.debug("User cancelled db update action");
      return;
    }
    try {
      DownloadDbHelper.updateDb(this, philosopherBinPath, fastaPath, choice == 1);
    } catch (Exception e) {
      log.error("Database update command error", e);
    }

  }

  private FastaContent readFasta(Path p) throws ValidationException {
    FastaContent fasta;
    try {
      fasta = FastaUtils.readFasta(p);
    } catch (IOException e) {
      throw new ValidationException(e);
    }
    return fasta;
  }

  public String checkFastaPath() {
    Matcher matcher = disallowedFastaPattern.matcher(getFastaPath());
    if (matcher.find()) {
      return "FASTA file path contains disallowed characters: " + matcher.group() + "\nPlease rename them and try again.";
    } else {
      return null;
    }
  }

  public static JFileChooser createFilechooserFasta(UiText uiTextDbPath) {
    FileNameExtensionFilter exts = new FileNameExtensionFilter("FASTA", "fa", "fas", "fasta");
    JFileChooser fc = FileChooserUtils
        .create("Select FASTA file", false, FcMode.FILES_ONLY, exts);
    fc.setFileFilter(exts);
    FileChooserUtils.setPath(fc, Stream.of(uiTextDbPath.getNonGhostText(), ThisAppProps.load(ThisAppProps.PROP_DB_FILE_IN)));
    return fc;
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageDecoyTag m) {
    log.debug("Updating decoy tag text field to: {}", m.tag);
    uiTextDecoyTag.setText(m.tag);
    Path fasta = PathUtils.existing(getFastaPath());
    if (fasta != null) {
      validateFasta(fasta.toString());
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageDbNewPath m) {
    uiTextDbPath.setText(m.path);
    validateFasta(m.path);
  }

  public String getDecoyTag() {
    return uiTextDecoyTag.getNonGhostText();
  }

  public String getFastaPath() {
    return uiTextDbPath.getNonGhostText();
  }

  private void validateFasta(String path) {
    try {
      if (path == null) {
        throw new Exception("Invalid fasta file: " + path);
      }

      Path p = Paths.get(path);

      if (!Files.exists(p) || !Files.isRegularFile(p) || !Files.isReadable(p)) {
        throw new Exception("Invalid fasta file: " + path);
      }

      if (Files.size(p) < databaseSizeLimit) {
        FastaContent fasta = FastaUtils.readFasta(p);
        final String tag = getDecoyTag();
        int decoysCnt = (int)FastaUtils.getDecoysCnt(fasta.ordered.get(0), tag);
        int protsTotal = FastaUtils.getProtsTotal(fasta.ordered.get(0));
        Bus.postSticky(new NoteConfigDatabase(p, protsTotal, decoysCnt, false, true));
      } else {
        Bus.postSticky(new NoteConfigDatabase(p, Integer.MAX_VALUE, Integer.MAX_VALUE, true, true));
      }
    } catch (AccessDeniedException e) {
      log.warn("No access to FASTA file path: {}", path);
    } catch (Exception e) {
      log.debug("Got bad FASTA path: {}", path);
      Bus.postSticky(new NoteConfigDatabase());
    }
  }

  public void validateFastaForBatch(String path, String decoyTag) throws Exception {
      if (path == null) {
        throw new Exception("Null path provided for fasta file");
      }
      Path p = Paths.get(path);

      if (!Files.exists(p) || !Files.isRegularFile(p) || !Files.isReadable(p)) {
        throw new Exception("Invalid fasta file (does not exist or is not a readable file): " + path);
      }

      if (Files.size(p) < databaseSizeLimit) {
        FastaContent fasta = FastaUtils.readFasta(p);
        final String tag = decoyTag != null ? decoyTag : getDecoyTag();   // use decoy tag if provided, otherwise read from database tab
        try {
          int decoysCnt = (int) FastaUtils.getDecoysCnt(fasta.ordered.get(0), tag);
          int protsTotal = FastaUtils.getProtsTotal(fasta.ordered.get(0));
          if (protsTotal == 0) {
            throw new Exception("No proteins found in the FASTA file: " + path);
          }
          if (decoysCnt == 0) {
            throw new Exception("No decoys found in the FASTA file: " + path);
          }
        } catch (IndexOutOfBoundsException e) {
          throw new Exception("FASTA file not formatted correctly, could not count proteins or decoys: " + path);
        }
      }
  }


  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(NoteConfigDatabase m) {
    if (m.isValid) {
      uiTextDbPath.setText(m.path.toString());
      if (m.isBigDatabase) {
        setDbInfo("The file is very big. Do not check the target and decoy counts. Please make sure that the decoy tag is correct and the percentage is 50%.");
      } else {
        setDbInfo(String.format("File contains <b>%d entries (%d decoys: %.1f%%)", m.numEntries, m.decoysCnt, ((double)m.decoysCnt)/m.numEntries * 100.0));
      }
    } else {
      setDbInfo("");
    }

  }

  /**
   * Shows {@code text} after the decoy tag, and lays the page out again when the text is new, as it can take another
   * height: none, one line, or the long message of a big file wrapped.
   */
  private void setDbInfo(String text) {
    epDbInfo.setText(text);
    if (!text.equals(dbInfoText)) {
      dbInfoText = text;
      FormLayouts.relayout(epDbInfo);
    }
  }

  private void actionDetectDecoys(ActionEvent e) {
    Path path = PathUtils.existing(getFastaPath());
    if (path == null) {
      SwingUtils.showInfoDialog(this, "Select a valid FASTA file first", "FASTA file missing");
      return;
    }

    FastaDecoyPrefixSearchResult fastaDecoyPrefixSearchResult = new FastaDecoyPrefixSearchResult(
        path, this)
        .invoke();
    if (fastaDecoyPrefixSearchResult.isError()) {
      return;
    }
    String tag = fastaDecoyPrefixSearchResult.getSelectedPrefix();
    if (tag != null) {
      Bus.post(new MessageDecoyTag(tag));
    }
  }

  private void actionDbDownload(ActionEvent e) {
    try {
      DownloadDbHelper.downloadDb(this, philosopherBinPath, getFastaPath());
    } catch (Exception ex) {
      Notifications.showException(TIP_DB_DOWNLOAD, btnDownload, ex, true);
    }
  }

  @Subscribe(threadMode = ThreadMode.MAIN_ORDERED)
  public void on(MessageUiRevalidate m) {
    if (m.validateFasta) {
      validateFasta(getFastaPath());
    }
  }

  private FormGroup createPanelFragMeta() {
    uiComboDbType = UiUtils.createUiCombo(CmdFragMeta.DB_TYPES);
    FormEntry feDbType = mu.feb(FRAGMETA_PREFIX + "db-type", uiComboDbType)
      .label("Database type")
      .tooltip("Where the FASTA file comes from, which sets how FragMeta reads each protein's taxonomy.\n"
          + "UniProt: UniProt headers with OS= and OX=, read against the NCBI taxonomy shipped with FragMeta.\n"
          + "MGnify: an MGnify genome catalogue. Select its genomes-all_metadata.tsv as the taxonomy file.\n"
          + TIP_MGNIFY_METADATA + "\n"
          + "Custom: any other database, such as HOMD. Select its tab-separated taxonomy table (.tsv, .txt or .xls)\n"
          + "as the taxonomy file.")
      .create();

    uiTextTaxonomyFile = FieldWidth.set(UiUtils.uiTextBuilder().cols(20).create(), FieldWidth.FILL);
    FormEntry feTaxonomyFile = mu.feb(FRAGMETA_PREFIX + "custom-taxonomy-file", uiTextTaxonomyFile)
      .label("Taxonomy file")
      .tooltip("Taxonomy table for the MGnify and Custom database types: a tab-separated file named .tsv, .txt or .xls.\n"
          + "For MGnify, the catalogue's genomes-all_metadata.tsv. " + TIP_MGNIFY_METADATA + "\n"
          + "For Custom, a table with per-rank columns (Domain to Species) or a GTDB-style Lineage column,\n"
          + "plus a leaf ID column that matches the FASTA headers.")
      .create();
    JButton btnTaxonomyFile = feTaxonomyFile.browseButton("Browse", "Select taxonomy file",
        () -> taxonomyFileChooser(uiTextTaxonomyFile.getNonGhostText()),
        paths -> paths.stream().findFirst().ifPresent(path -> uiTextTaxonomyFile.setText(path.toString())));
    taxonomyFileRow = new JComponent[]{feTaxonomyFile.label(), uiTextTaxonomyFile, btnTaxonomyFile};
    uiComboDbType.addItemListener(e -> {
      if (e.getStateChange() == ItemEvent.SELECTED) {
        updateTaxonomyFileEnablement();
      }
    });
    updateTaxonomyFileEnablement();

    uiSpinerMinUniqPeptCnt = new UiSpinnerInt(3, 0, 100, 1, 3);
    FormEntry feMinUniqPeptCnt = mu.feb(FRAGMETA_PREFIX + "min-uniq-pept-cnt", uiSpinerMinUniqPeptCnt)
      .label("Min unique peptides")
      .tooltip("Minimum unique peptide count for each organism")
      .create();

    uiSpinnerMinDominanceRatio = UiSpinnerDouble.builder(0.1, 0.0, 1.0, 0.01)
        .setFormat("0.00")
        .setCols(3)
        .create();
    FormEntry feMinDominanceRatio = mu.feb(FRAGMETA_PREFIX + "min-dominance-ratio", uiSpinnerMinDominanceRatio)
      .label("Min dominance ratio")
      .tooltip("Minimum sibling dominance ratio, which removes \"shadow species\".\n"
          + "A species is removed when its unique peptide count is below this fraction of the count\n"
          + "of the strongest species in its genus. Genera, families, orders, and classes are\n"
          + "screened the same way against their parent rank. 0 turns the filter off.")
      .create();

    uiTextHostName = UiUtils.uiTextBuilder().cols(20).text("Homo sapiens").create();
    FormEntry feHostName = mu.feb(FRAGMETA_PREFIX + "host-name", uiTextHostName)
      .label("Host name")
      .tooltip("The taxonomy name of host to exclude once specified, e.g. 'Homo sapiens' or 'Mus musculus'")
      .create();

    uiSpinnerIterations = new UiSpinnerInt(3, 1, 100, 1, 3);
    FormEntry feIterations = mu.feb(FRAGMETA_PREFIX + "iterations", uiSpinnerIterations)
      .label("Iterations")
      .tooltip("Number of iterations for organism pruning")
      .create();

    uiTextCmdLineOpts = FieldWidth.set(UiUtils.uiTextBuilder().cols(20).text("").create(), FieldWidth.FILL);
    FormEntry feCmdLineOpts = mu.feb(FRAGMETA_PREFIX + "cmd-line-opts", uiTextCmdLineOpts)
      .label("Command line options (optional)")
      .tooltip("Additional command line options")
      .create();

    // a left-aligned label column for each pair. The taxonomy file row keeps its own label, the one its enablement
    // greys (FormEntry.label() makes a new label on each call)
    final FormGroup p = new FormGroup(3);
    p.row(feDbType, FormGroup.label(taxonomyFileRow[0]), uiTextTaxonomyFile, btnTaxonomyFile);
    p.row(feMinUniqPeptCnt, feMinDominanceRatio, feIterations);
    p.row(feHostName);
    p.row(FormGroup.label(feCmdLineOpts, "Cmd line opts"), feCmdLineOpts.comp);
    return p;
  }

  /**
   * The Browse button's taxonomy file chooser, one for MGnify and Custom. It shows tab-separated tables named
   * .tsv, .txt or .xls, and opens at {@code currentPath} when that exists.
   */
  static JFileChooser taxonomyFileChooser(String currentPath) {
    FileNameExtensionFilter filter = new FileNameExtensionFilter("Taxonomy table (tsv, txt, xls)", "tsv", "txt", "xls");
    JFileChooser fc = FileChooserUtils.create("Select taxonomy file", "Select", false, FcMode.FILES_ONLY, true, filter);
    fc.setFileFilter(filter);
    FileChooserUtils.setPath(fc, Stream.of(currentPath));
    return fc;
  }

  /**
   * Greys the taxonomy file row unless the database type needs one. The row goes through
   * {@code updateEnabledStatus} so the rule composes with the card's check box, "Metaproteomics
   * database preparation (FragMeta, beta)", that greys the whole panel: ticking that box does not
   * ungrey the row while UniProt is selected.
   */
  private void updateTaxonomyFileEnablement() {
    boolean needsFile = CmdFragMeta.needsTaxonomyFile(getFragMetaDbType());
    for (JComponent c : taxonomyFileRow) {
      updateEnabledStatus(c, needsFile);
    }
  }

  public boolean isRunFragMeta() {
    return uiCheckRunFragMeta.isEnabled() && uiCheckRunFragMeta.isSelected();
  }

  /** FragMeta's {@code --dbType} code, which is the index of the selected database type. */
  public int getFragMetaDbType() {
    return Math.max(uiComboDbType.getSelectedIndex(), 0);
  }

  public String getFragMetaTaxonomyFile() {
    return uiTextTaxonomyFile.getNonGhostText().trim();
  }

  public int getFragMetaMinUniqPeptCnt() {
    return uiSpinerMinUniqPeptCnt.getActualValue();
  }

  /**
   * The ratio as the workflow saves it, so stepping the spinner never passes FragMeta
   * 0.15000000000000002. The saved value is the spinner's "0.00" format, which rounds the exact
   * binary value half-even. {@code new BigDecimal(double)} rounds that same value, so a typed 0.025
   * is passed as the 0.03 saved for the run, where {@code BigDecimal.valueOf} would give 0.02.
   */
  public double getFragMetaMinDominanceRatio() {
    return new BigDecimal(uiSpinnerMinDominanceRatio.getActualValue()).setScale(2, RoundingMode.HALF_EVEN)
        .doubleValue();
  }

  public String getFragMetaHostName() {
    return uiTextHostName.getNonGhostText();
  }

  public int getFragMetaIterations() {
    return uiSpinnerIterations.getActualValue();
  }

  public String getFragMetaCmdLineOpts() {
    return uiTextCmdLineOpts.getNonGhostText();
  }
}
