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

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.io.File;
import java.io.Reader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.AbstractButton;
import javax.swing.JButton;
import javax.swing.JFileChooser;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import javax.swing.filechooser.FileFilter;
import org.junit.Assert;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.messages.NoteConfigPredictedLibraryDecoys;
import org.nesvilab.fragpipe.messages.NoteConfigTransferLearning;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * "Predicted Library" is now the panel's own run checkbox rather than a step under a
 * master, so it alone has to grey the prediction fields out and wake them, while the charge range
 * keeps following the peptide source through that sweep ("Keep decoys" applies to both sources).
 * The peptide source is two radios saved as the one value the dropdown before them saved.
 */
public class PredSpecLibPanelEnablementTest {

  private static final String FROM_SEARCH = "peptides-from-search.do-not-cache";
  private static final String FROM_FASTA = "peptides-from-fasta.do-not-cache";
  private static final String PEPTIDES_TO_PREDICT = "pred-spec-lib.peptides-to-predict";
  private static final String OUTPUT_PATH = "pred-spec-lib.output-path";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();
  private static final List<String> RANGES = List.of("min-charge", "max-charge", "min-precursor-mz", "max-precursor-mz");

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void startsOffWithEverythingGreyedOut() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    Assert.assertFalse(panel.isRun());
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, "model-path"));
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, "min-charge"));
  }

  @Test
  public void chargeRangeFollowsThePeptideSourceOnceRunning() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", true));
    Assert.assertTrue(panel.isRun());
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, "model-path"));
    Assert.assertTrue("the PredLib takes a charge range", PanelTestSupport.isEnabled(panel, "min-charge"));
    assertRanges(panel, true);
    Assert.assertTrue("decoys can enter the FASTA digest", PanelTestSupport.isEnabled(panel, "keep-decoys"));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, FROM_SEARCH, true));
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, "min-charge"));
    assertRanges(panel, false);
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, "keep-decoys"));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, FROM_FASTA, true));
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, "min-charge"));
    assertRanges(panel, true);
  }

  /** The charge and m/z ranges, ends and labels, are all available, or all greyed out. */
  private static void assertRanges(PredSpecLibPanel panel, boolean enabled) {
    for (String name : RANGES) {
      Assert.assertEquals(name, enabled, PanelTestSupport.isEnabled(panel, name));
      Assert.assertEquals(name + "'s label", enabled, PanelTestSupport.labelFor(panel, name).isEnabled());
    }
  }

  /** The run checkbox's sweep must not hand the charge range back for the Screened PredLib. */
  @Test
  public void runSweepHonoursThePeptideSourceCondition() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, FROM_SEARCH, true));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", true));
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, "min-charge"));
    assertRanges(panel, false);
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, "keep-decoys"));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", false));
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, "keep-decoys"));
  }

  /** The note the DIA-NN panel follows: "predicted library in use" whenever this step is on. */
  @Test
  public void postsItsStateForTheDiaEngines() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", true));
    NoteConfigTransferLearning note = Bus.getStickyEvent(NoteConfigTransferLearning.class);
    Assert.assertNotNull(note);
    Assert.assertTrue(note.isRunPrediction());
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_FASTA, note.peptidesToPredict);

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", false));
    Assert.assertFalse(Bus.getStickyEvent(NoteConfigTransferLearning.class).isRunPrediction());
  }

  /** Switching the radios posts the new source once, for the radio that won the selection. */
  @Test
  public void postsThePeptideSourceTheRadiosPick() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", true));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, FROM_SEARCH, true));
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_SEARCH, panel.getPeptidesToPredict());
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_SEARCH,
        Bus.getStickyEvent(NoteConfigTransferLearning.class).peptidesToPredict);

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, FROM_FASTA, true));
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_FASTA, panel.getPeptidesToPredict());
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_FASTA,
        Bus.getStickyEvent(NoteConfigTransferLearning.class).peptidesToPredict);
  }

  /** Two radios, in this order, with the PredLib picked when nothing says otherwise. */
  @Test
  public void offersBothSourcesAsRadiosWithThePredLibByDefault() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    final AbstractButton fromSearch = (AbstractButton) PanelTestSupport.find(panel, FROM_SEARCH);
    final AbstractButton fromFasta = (AbstractButton) PanelTestSupport.find(panel, FROM_FASTA);
    Assert.assertEquals("MSFragger-screened peptides", fromSearch.getText());
    Assert.assertEquals("All FASTA-derived peptides", fromFasta.getText());
    Assert.assertTrue(fromFasta.isSelected());
    Assert.assertFalse(fromSearch.isSelected());
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_FASTA, panel.getPeptidesToPredict());
  }

  /**
   * The radios save as the one key the dropdown before them did, with its two labels as the
   * values, and neither radio is saved under a key of its own.
   */
  @Test
  public void savesThePeptideSourceAsTheDropdownDid() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    final JTabbedPane pane = PanelTestSupport.build(() -> paneWith(panel));
    Map<String, String> saved = FragpipeCacheUtils.tabPaneToMap(pane, false);
    Assert.assertEquals("Whole FASTA file", saved.get(PEPTIDES_TO_PREDICT));
    Assert.assertTrue(saved.keySet().stream().noneMatch(k -> k.contains("peptides-from")));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, FROM_SEARCH, true));
    saved = FragpipeCacheUtils.tabPaneToMap(pane, false);
    Assert.assertEquals("MSFragger search results", saved.get(PEPTIDES_TO_PREDICT));
  }

  /** Either saved value loads its radio; a value that names neither leaves the choice alone. */
  @Test
  public void loadsEitherSavedPeptideSource() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    final JTabbedPane pane = PanelTestSupport.build(() -> paneWith(panel));

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(PEPTIDES_TO_PREDICT, "MSFragger search results"), pane));
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_SEARCH, panel.getPeptidesToPredict());
    Assert.assertTrue(((AbstractButton) PanelTestSupport.find(panel, FROM_SEARCH)).isSelected());

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(PEPTIDES_TO_PREDICT, "Whole FASTA file"), pane));
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_FASTA, panel.getPeptidesToPredict());
    Assert.assertTrue(((AbstractButton) PanelTestSupport.find(panel, FROM_FASTA)).isSelected());

    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(PEPTIDES_TO_PREDICT, "Something else"), pane));
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_FASTA, panel.getPeptidesToPredict());
  }

  /** Every built-in workflow still loads its peptide source, and saves it back unchanged. */
  @Test
  public void everyBuiltInWorkflowKeepsItsPeptideSource() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no workflows folder next to the GUI project", Files.isDirectory(dir));
    final List<Path> workflows;
    try (Stream<Path> s = Files.list(dir)) {
      workflows = s.filter(p -> p.toString().endsWith(".workflow")).sorted().collect(Collectors.toList());
    }
    Assert.assertFalse(workflows.isEmpty());

    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    final JTabbedPane pane = PanelTestSupport.build(() -> paneWith(panel));
    for (Path wf : workflows) {
      final Properties props = new Properties();
      try (Reader r = Files.newBufferedReader(wf, StandardCharsets.UTF_8)) {
        props.load(r);
      }
      final String stored = props.getProperty(PEPTIDES_TO_PREDICT);
      Assert.assertNotNull(wf + " names a peptide source", stored);
      final Map<String, String> map = new HashMap<>();
      props.stringPropertyNames().forEach(k -> map.put(k, props.getProperty(k)));
      // Start from the other source, so the load has to move the radios.
      final int other = "Whole FASTA file".equals(stored) ? PredSpecLibPanel.PEPTIDES_FROM_SEARCH : PredSpecLibPanel.PEPTIDES_FROM_FASTA;
      PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel,
          other == PredSpecLibPanel.PEPTIDES_FROM_SEARCH ? FROM_SEARCH : FROM_FASTA, true));
      PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(map, pane));
      Assert.assertNotEquals(wf.toString(), other, panel.getPeptidesToPredict());
      Assert.assertEquals(wf.toString(), stored, FragpipeCacheUtils.tabPaneToMap(pane, false).get(PEPTIDES_TO_PREDICT));
    }
  }

  private static JTabbedPane paneWith(PredSpecLibPanel panel) {
    final JTabbedPane pane = new JTabbedPane();
    pane.addTab("Predicted Library", panel);
    return pane;
  }

  /**
   * "Keep decoys" has a note of its own, the one FragDIA's "Use library decoys" follows, and
   * toggling it leaves the transfer-learning note alone, which would otherwise reset DIA-NN's MBR
   * and "Redo protein inference" boxes.
   */
  @Test
  public void postsWhetherThePredictedLibraryKeepsDecoys() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", true));
    final NoteConfigTransferLearning config = Bus.getStickyEvent(NoteConfigTransferLearning.class);

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "keep-decoys", true));
    Assert.assertTrue(Bus.getStickyEvent(NoteConfigPredictedLibraryDecoys.class).hasDecoys);
    Assert.assertSame(config, Bus.getStickyEvent(NoteConfigTransferLearning.class));

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", false));
    Assert.assertFalse("no predicted library, no decoys from it",
        Bus.getStickyEvent(NoteConfigPredictedLibraryDecoys.class).hasDecoys);

    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", true));
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "keep-decoys", false));
    Assert.assertFalse(Bus.getStickyEvent(NoteConfigPredictedLibraryDecoys.class).hasDecoys);
  }

  /** Its keys carry the panel's own prefix, which is what a workflow file reaches it through. */
  @Test
  public void loadsItsKeysFromAWorkflow() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of(
        "pred-spec-lib.run-pred-spec-lib", "true",
        "pred-spec-lib.output-format", "parquet",
        "pred-spec-lib.peptides-to-predict", "MSFragger search results",
        "pred-spec-lib.keep-decoys", "true",
        "pred-spec-lib.cmd-opts", " --max-memory 16 --no-im ",
        "pred-spec-lib.min-precursor-mz", "350.5",
        "pred-spec-lib.max-precursor-mz", "1600")));
    Assert.assertTrue(panel.isRun());
    Assert.assertEquals("parquet", panel.getOutputFormat());
    Assert.assertEquals(PredSpecLibPanel.PEPTIDES_FROM_SEARCH, panel.getPeptidesToPredict());
    Assert.assertTrue(panel.isKeepDecoys());
    Assert.assertEquals("--max-memory 16 --no-im", panel.getCmdOpts());
    Assert.assertEquals(350.5, panel.getMinPrecursorMz(), 0);
    Assert.assertEquals(1600, panel.getMaxPrecursorMz(), 0);
  }

  /**
   * "Save library as" is blank by default, saved and loaded as {@value #OUTPUT_PATH}, which every
   * built-in workflow carries, and greys out, label and all, with the run checkbox like every other
   * setting of the step.
   */
  @Test
  public void savesAndLoadsWhereTheLibraryIsSaved() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    Assert.assertFalse(PanelTestSupport.isEnabled(panel, "output-path"));
    Assert.assertFalse(PanelTestSupport.labelFor(panel, "output-path").isEnabled());
    PanelTestSupport.settle(() -> PanelTestSupport.setSelected(panel, "run-pred-spec-lib", true));
    Assert.assertTrue(PanelTestSupport.isEnabled(panel, "output-path"));
    Assert.assertTrue(PanelTestSupport.labelFor(panel, "output-path").isEnabled());
    Assert.assertEquals(PredSpecLibPanel.NAME_OUTPUT_PATH, PanelTestSupport.labelFor(panel, "output-path").getText());

    final JTabbedPane pane = PanelTestSupport.build(() -> paneWith(panel));
    Assert.assertEquals("", panel.getOutputPath());
    Assert.assertEquals("", FragpipeCacheUtils.tabPaneToMap(pane, false).get(OUTPUT_PATH));

    final String path = Paths.get("libs", "hela.parquet").toAbsolutePath().toString();
    PanelTestSupport.settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(OUTPUT_PATH, path), pane));
    Assert.assertEquals(path, panel.getOutputPath());
    Assert.assertEquals(path, PanelTestSupport.text(panel, "output-path").getText());
    Assert.assertEquals(path, FragpipeCacheUtils.tabPaneToMap(pane, false).get(OUTPUT_PATH));

    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of(OUTPUT_PATH, "")));
    Assert.assertEquals("", panel.getOutputPath());

    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no workflows folder next to the GUI project", Files.isDirectory(dir));
    try (Stream<Path> s = Files.list(dir)) {
      for (Path wf : s.filter(p -> p.toString().endsWith(".workflow")).collect(Collectors.toList())) {
        final Properties props = new Properties();
        try (Reader r = Files.newBufferedReader(wf, StandardCharsets.UTF_8)) {
          props.load(r);
        }
        Assert.assertEquals(wf.toString(), "", props.getProperty(OUTPUT_PATH));
      }
    }
  }

  /**
   * Browse opens a Save dialog for parquet and TSV libraries at the path in the box, its file name
   * filled in though the file does not exist yet; with no full path in the box, as with none.
   */
  @Test
  public void browseOpensASaveDialogAtThePathInTheBox() throws Exception {
    final Path home = tmp.newFolder("home").toPath();
    final Path dir = tmp.newFolder("libs").toPath();
    final Path file = dir.resolve("hela.parquet");
    final JFileChooser fc = PredSpecLibPanel.outputPathChooser("  " + file + " ", home);
    Assert.assertEquals(JFileChooser.SAVE_DIALOG, fc.getDialogType());
    Assert.assertEquals("Save", fc.getApproveButtonText());
    Assert.assertEquals(file.toFile(), fc.getSelectedFile());
    Assert.assertEquals(dir.toFile().getCanonicalFile(), fc.getCurrentDirectory().getCanonicalFile());
    final FileFilter filter = fc.getFileFilter();
    Assert.assertTrue(filter.accept(new File("a.parquet")));
    Assert.assertTrue(filter.accept(new File("a.TSV")));
    Assert.assertFalse(filter.accept(new File("a.zip")));
    Assert.assertNull(PredSpecLibPanel.outputPathChooser("hela.parquet", null).getSelectedFile());
    Assert.assertNull(PredSpecLibPanel.outputPathChooser("", null).getSelectedFile());
  }

  /**
   * With the box blank, or text that is no full path, Browse opens in the home folder with no file
   * name, and makes nothing; where Java opens it when there is no home folder.
   */
  @Test
  public void browseOpensInTheHomeFolderWhenTheBoxIsBlank() throws Exception {
    final Path home = tmp.newFolder("home").toPath();
    for (String text : new String[]{null, "", "  ", "hela.parquet"}) {
      final String which = "box [" + text + "]";
      final JFileChooser fc = PredSpecLibPanel.outputPathChooser(text, home);
      Assert.assertEquals(which, home.toFile().getCanonicalFile(),
          fc.getCurrentDirectory().getCanonicalFile());
      Assert.assertNull(which, fc.getSelectedFile());
    }
    try (Stream<Path> made = Files.list(home)) {
      Assert.assertEquals(0, made.count());
    }
    final File javaDefault = new JFileChooser().getCurrentDirectory();
    final Path missing = tmp.getRoot().toPath().resolve("no-home");
    for (Path noHome : new Path[]{null, missing}) {
      Assert.assertEquals("home [" + noHome + "]", javaDefault,
          PredSpecLibPanel.outputPathChooser("", noHome).getCurrentDirectory());
    }
    Assert.assertFalse(Files.exists(missing));
    Assert.assertTrue(PredSpecLibPanel.OUTPUT_PATH_TOOLTIP, PredSpecLibPanel.OUTPUT_PATH_TOOLTIP
        .contains("Browse starts in your home folder"));
  }

  /**
   * A path whose folder is gone, such as one in an install since deleted, opens at the nearest
   * folder above it that exists, its file name filled in, and not in the home folder.
   */
  @Test
  public void browseOpensAboveAPathWhoseFolderIsGone() throws Exception {
    final Path home = tmp.newFolder("home").toPath();
    final Path gone = tmp.getRoot().toPath().resolve("FragPipe-24.0").resolve("libraries")
        .resolve("hela.parquet");
    final JFileChooser fc = PredSpecLibPanel.outputPathChooser(gone.toString(), home);
    Assert.assertEquals(tmp.getRoot().getCanonicalFile(), fc.getCurrentDirectory().getCanonicalFile());
    Assert.assertEquals(gone.toFile(), fc.getSelectedFile());
  }

  /** "Save library as"'s Browse button shows the box's tooltip, as every Browse button does. */
  @Test
  public void browseShowsTheTooltipOfTheBox() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    final String tooltip = PanelTestSupport.text(panel, "output-path").getToolTipText();
    Assert.assertNotNull(tooltip);
    final List<String> browse = buttons(panel).stream()
        .filter(b -> "Browse".equals(b.getText()))
        .map(JButton::getToolTipText)
        .collect(Collectors.toList());
    Assert.assertTrue(browse.toString(), browse.contains(tooltip));
  }

  /** Every button under {@code c}. */
  private static List<JButton> buttons(Container c) {
    final List<JButton> found = new ArrayList<>();
    for (Component child : c.getComponents()) {
      if (child instanceof JButton) {
        found.add((JButton) child);
      }
      if (child instanceof Container) {
        found.addAll(buttons((Container) child));
      }
    }
    return found;
  }

  /**
   * "Save library as" has the row under Output format to itself, its box and its label in the
   * card's columns, above the peptides to predict.
   */
  @Test
  public void theSavePathSitsOnTheRowUnderTheOutputFormat() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    PanelTestSupport.settle(() -> {
      panel.setSize(1200, 900);
      layOutTree(panel);
    });
    final Component format = PanelTestSupport.find(panel, "output-format");
    final Component path = PanelTestSupport.find(panel, "output-path");
    final Component source = PanelTestSupport.find(panel, "peptides-to-predict");
    Assert.assertTrue(y(panel, path) > y(panel, format));
    Assert.assertTrue(y(panel, source) > y(panel, path));
    Assert.assertEquals(x(panel, format), x(panel, path));
    Assert.assertEquals(x(panel, PanelTestSupport.labelFor(panel, "output-format")),
        x(panel, PanelTestSupport.labelFor(panel, "output-path")));
  }

  /** 300-1800 Th, MSFragger's own default, also for a workflow saved before the range was added. */
  @Test
  public void thePrecursorMzRangeIs300To1800ByDefault() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    Assert.assertEquals(300, panel.getMinPrecursorMz(), 0);
    Assert.assertEquals(1800, panel.getMaxPrecursorMz(), 0);
    final JTabbedPane pane = PanelTestSupport.build(() -> paneWith(panel));
    final Map<String, String> saved = FragpipeCacheUtils.tabPaneToMap(pane, false);
    Assert.assertEquals("300", saved.get("pred-spec-lib.min-precursor-mz"));
    Assert.assertEquals("1800", saved.get("pred-spec-lib.max-precursor-mz"));
  }

  /**
   * The m/z range sits on the row under the charge range, each end in line with the same end of the
   * charge range: its labels start where theirs do, and so do its spinners.
   */
  @Test
  public void theMzRangeLinesUpUnderTheChargeRange() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    PanelTestSupport.settle(() -> {
      panel.setSize(1200, 900);
      layOutTree(panel);
    });
    for (String[] ends : new String[][] {{"min-charge", "min-precursor-mz"}, {"max-charge", "max-precursor-mz"}}) {
      final Component charge = PanelTestSupport.find(panel, ends[0]);
      final Component mz = PanelTestSupport.find(panel, ends[1]);
      Assert.assertEquals(ends[1], x(panel, charge), x(panel, mz));
      Assert.assertTrue(ends[1] + " is on the row under " + ends[0], y(panel, mz) > y(panel, charge));
      Assert.assertEquals(ends[1] + "'s label", x(panel, PanelTestSupport.labelFor(panel, ends[0])),
          x(panel, PanelTestSupport.labelFor(panel, ends[1])));
    }
  }

  private static void layOutTree(Container c) {
    c.doLayout();
    for (Component child : c.getComponents()) {
      if (child instanceof Container) {
        layOutTree((Container) child);
      }
    }
  }

  private static int x(Container root, Component c) {
    return SwingUtilities.convertPoint(c.getParent(), c.getLocation(), root).x;
  }

  private static int y(Container root, Component c) {
    return SwingUtilities.convertPoint(c.getParent(), c.getLocation(), root).y;
  }

  /** The binary .speclib format is gone: parquet is the default, and an older workflow's speclib loads as tsv. */
  @Test
  public void offersTsvAndParquetOnlyAndLoadsSpeclibAsTsv() throws Exception {
    final PredSpecLibPanel panel = PanelTestSupport.build(PredSpecLibPanel::new);
    Assert.assertEquals("parquet", panel.getOutputFormat());

    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of("pred-spec-lib.output-format", "tsv")));
    Assert.assertEquals("tsv", panel.getOutputFormat());

    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of("pred-spec-lib.output-format", "parquet")));
    Assert.assertEquals("parquet", panel.getOutputFormat());

    PanelTestSupport.settle(() -> SwingUtils.valuesSet(panel, Map.of("pred-spec-lib.output-format", "speclib")));
    Assert.assertEquals("tsv", panel.getOutputFormat());
  }
}
