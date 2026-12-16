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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.isEnabled;
import static org.nesvilab.utils.swing.PanelTestSupport.labelFor;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.GraphicsEnvironment;
import java.io.File;
import java.io.Reader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.JFileChooser;
import javax.swing.JTabbedPane;
import javax.swing.filechooser.FileFilter;
import org.junit.Assume;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * The Transfer Learning panel's "Save model as (optional)": saved as {@code transfer-learning.output-path}, blank by
 * default and in every shipped workflow, greyed out with the run checkbox, and browsed with a Save dialog for model
 * zips, which starts in the user's home folder while the box is blank. Where the model goes and the paths refused are
 * {@code CmdTransferLearningTest}'s. The chooser needs no display; the panel does.
 */
public class TransferLearningPanelOutputPathTest {

  private static final String KEY = TransferLearningPanel.PREFIX + "output-path";
  private static final String NAME = "output-path";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Test
  public void savesAndLoadsWhereTheModelIsSaved() throws Exception {
    requireDisplay();
    final TransferLearningPanel panel = build(TransferLearningPanel::new);
    assertEquals(TransferLearningPanel.NAME_OUTPUT_PATH, labelFor(panel, NAME).getText());
    assertEquals("Save model as (optional)", TransferLearningPanel.NAME_OUTPUT_PATH);
    assertFalse(isEnabled(panel, NAME));
    assertFalse(labelFor(panel, NAME).isEnabled());
    settle(() -> PanelTestSupport.setSelected(panel, "run-transfer-learning", true));
    assertTrue(isEnabled(panel, NAME));
    assertTrue(labelFor(panel, NAME).isEnabled());

    final JTabbedPane pane = build(() -> {
      final JTabbedPane p = new JTabbedPane();
      p.addTab("Transfer Learning", panel);
      return p;
    });
    assertEquals("", panel.getOutputPath());
    assertEquals("", FragpipeCacheUtils.tabPaneToMap(pane, false).get(KEY));

    final String path = Paths.get("models", "hela.zip").toAbsolutePath().toString();
    settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(KEY, path), pane));
    assertEquals(path, panel.getOutputPath());
    assertEquals(path, PanelTestSupport.text(panel, NAME).getText());
    assertEquals(path, FragpipeCacheUtils.tabPaneToMap(pane, false).get(KEY));

    settle(() -> SwingUtils.valuesSet(panel, Map.of(KEY, "")));
    assertEquals("", panel.getOutputPath());
  }

  /** Every shipped workflow that sets up transfer learning keeps the model in the output directory alone. */
  @Test
  public void everyShippedWorkflowLeavesItBlank() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no workflows folder next to the GUI project", Files.isDirectory(dir));
    final List<Path> workflows;
    try (Stream<Path> s = Files.list(dir)) {
      workflows = s.filter(p -> p.toString().endsWith(".workflow")).collect(Collectors.toList());
    }
    assertFalse(workflows.isEmpty());
    for (Path wf : workflows) {
      final Properties props = new Properties();
      try (Reader r = Files.newBufferedReader(wf, StandardCharsets.UTF_8)) {
        props.load(r);
      }
      if (props.getProperty(TransferLearningPanel.PREFIX + "run-transfer-learning") != null) {
        assertEquals(wf.toString(), "", props.getProperty(KEY));
      }
    }
  }

  /**
   * Browse opens a Save dialog for model zips at the path in the box, its file name filled in though the file does
   * not exist yet; with no full path in the box, as with none.
   */
  @Test
  public void browseOpensASaveDialogAtThePathInTheBox() throws Exception {
    final Path home = tmp.newFolder("home").toPath();
    final Path dir = tmp.newFolder("models").toPath();
    final Path file = dir.resolve("hela.zip");
    final JFileChooser fc = TransferLearningPanel.outputPathChooser("  " + file + " ", home);
    assertEquals(JFileChooser.SAVE_DIALOG, fc.getDialogType());
    assertEquals("Save", fc.getApproveButtonText());
    assertEquals(file.toFile(), fc.getSelectedFile());
    assertEquals(dir.toFile().getCanonicalFile(), fc.getCurrentDirectory().getCanonicalFile());
    final FileFilter filter = fc.getFileFilter();
    assertTrue(filter.accept(new File("a.zip")));
    assertTrue(filter.accept(new File("a.ZIP")));
    assertFalse(filter.accept(new File("a.parquet")));
    assertNull(TransferLearningPanel.outputPathChooser("hela.zip", null).getSelectedFile());
    assertNull(TransferLearningPanel.outputPathChooser("", null).getSelectedFile());
  }

  /**
   * With the box blank, or text that is no full path, Browse opens in the home folder with no file name, and makes
   * nothing; where Java opens it when there is no home folder.
   */
  @Test
  public void browseOpensInTheHomeFolderWhenTheBoxIsBlank() throws Exception {
    final Path home = tmp.newFolder("home").toPath();
    for (String text : new String[]{null, "", "  ", "hela.zip"}) {
      final String which = "box [" + text + "]";
      final JFileChooser fc = TransferLearningPanel.outputPathChooser(text, home);
      assertEquals(which, home.toFile().getCanonicalFile(), fc.getCurrentDirectory().getCanonicalFile());
      assertNull(which, fc.getSelectedFile());
    }
    try (Stream<Path> made = Files.list(home)) {
      assertEquals(0, made.count());
    }
    final File javaDefault = new JFileChooser().getCurrentDirectory();
    final Path missing = tmp.getRoot().toPath().resolve("no-home");
    for (Path noHome : new Path[]{null, missing}) {
      assertEquals("home [" + noHome + "]", javaDefault,
          TransferLearningPanel.outputPathChooser("", noHome).getCurrentDirectory());
    }
    assertFalse(Files.exists(missing));
    assertTrue(TransferLearningPanel.OUTPUT_PATH_TOOLTIP,
        TransferLearningPanel.OUTPUT_PATH_TOOLTIP.contains("Browse starts in your home folder"));
  }

  /**
   * A path whose folder is gone, such as one in an install since deleted, opens at the nearest folder above it that
   * exists, its file name filled in, and not in the home folder.
   */
  @Test
  public void browseOpensAboveAPathWhoseFolderIsGone() throws Exception {
    final Path home = tmp.newFolder("home").toPath();
    final Path gone = tmp.getRoot().toPath().resolve("FragPipe-24.0").resolve("models").resolve("hela.zip");
    final JFileChooser fc = TransferLearningPanel.outputPathChooser(gone.toString(), home);
    assertEquals(tmp.getRoot().getCanonicalFile(), fc.getCurrentDirectory().getCanonicalFile());
    assertEquals(gone.toFile(), fc.getSelectedFile());
  }
}
