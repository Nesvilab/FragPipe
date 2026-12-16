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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.awt.Component;
import java.awt.Container;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import javax.swing.JLabel;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.ClassRule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.messages.MessageLcmsClearFiles;
import org.nesvilab.fragpipe.messages.MessageLcmsFilesAdded;
import org.nesvilab.fragpipe.messages.MessagePrintToConsole;
import org.nesvilab.fragpipe.messages.NoteFragpipeCache;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.utils.swing.PanelTestSupport;

/**
 * How the data types of the files last added were chosen shows after the count of files on the Workflow tab, not on
 * the console: the console shows the output of the run going on, if any, and goes into that run's log. Each add
 * replaces it, an add where FragPipe chose no data type clears it, and so does Clear files.
 */
public class TabWorkflowDataTypeSummaryTest {

  private static final String TWO_MGF = "Data type of the 2 files last added: 2 from contents (2 DDA)."
      + " Point at a Data type cell to see how it was chosen.";

  @ClassRule
  public static final TemporaryFolder tmp = new TemporaryFolder();

  /** Where the tests' LC-MS files are: the test's folder by its long name ({@link #buildTheTab}). */
  private static Path folder;
  private static boolean remembered;
  private static String lcmsFolder;
  private static NoteFragpipeCache previousCache;
  private static boolean cachePosted;
  private static TabWorkflow tab;

  private final List<String> printed = Collections.synchronizedList(new ArrayList<>());

  /**
   * The tab as a headless run builds it, which loads no workflow. Adding files saves the folder FragPipe opens next, in
   * the FragPipe cache under the system's temporary folder, and in the runtime cache, which is one in the test's folder;
   * the values they had are put back after the tests.
   * <p>
   * The files are in the test's folder by its long name. The system's temporary folder can have an 8.3 short name,
   * such as C:\Users\RUNNER~1\AppData\Local\Temp on GitHub's Windows runners, and FragPipe refuses the "~" in the
   * folder of an LC-MS file: adding one opens "Cannot add these files", which no one closes in a test, so the build
   * waited on it until the job's time ran out. Where FragPipe refuses the long name too, such as a folder with a space,
   * the tests are skipped.
   */
  @BeforeClass
  public static void buildTheTab() throws Exception {
    folder = tmp.getRoot().toPath().toRealPath();
    Assume.assumeTrue("FragPipe does not add LC-MS files from " + folder,
        InputLcmsFile.validatePath(folder.toString()).isEmpty());
    lcmsFolder = ThisAppProps.load(ThisAppProps.PROP_LCMS_FILES_IN);
    remembered = true;
    previousCache = Bus.getStickyEvent(NoteFragpipeCache.class);
    Bus.postSticky(new NoteFragpipeCache(new PropsFile(tmp.getRoot().toPath().resolve("runtime.cache"), "test"),
        new PropsFile(tmp.getRoot().toPath().resolve("ui.cache"), "test")));
    cachePosted = true;
    tab = PanelTestSupport.build(() -> {
      final boolean wasHeadless = Fragpipe.headless;
      Fragpipe.headless = true;
      try {
        return new TabWorkflow();
      } finally {
        Fragpipe.headless = wasHeadless;
      }
    });
  }

  /** The tab and its panels register on the bus and post themselves there; they are taken off again. */
  @AfterClass
  public static void cleanUp() throws Exception {
    try {
      PanelTestSupport.settle(() -> {
        if (tab != null) {
          final List<Component> all = new ArrayList<>();
          all.add(tab);
          all.addAll(PanelTestSupport.descendants(tab));
          for (Component c : all) {
            if (Bus.isRegistered(c)) {
              Bus.unregister(c);
            }
            Bus.removeStickyEvent((Object) c);
          }
        }
      });
    } finally {
      if (remembered) {
        ThisAppProps.save(ThisAppProps.PROP_LCMS_FILES_IN, lcmsFolder);
      }
      if (cachePosted) {
        Bus.removeStickyEvent(NoteFragpipeCache.class);
        if (previousCache != null) {
          Bus.postSticky(previousCache);
        }
      }
    }
  }

  @Before
  public void startEmpty() throws Exception {
    Bus.register(this);
    PanelTestSupport.settle(() -> tab.on(new MessageLcmsClearFiles()));
  }

  @After
  public void stopListening() {
    Bus.unregister(this);
  }

  /** What is printed on any console while the test runs. */
  @Subscribe
  public void on(MessagePrintToConsole m) {
    printed.add(m.text);
  }

  @Test
  public void addedFilesSayHowTheirDataTypesWereChosenAfterTheCountNotOnTheConsole() throws Exception {
    final List<Path> paths = Arrays.asList(newFile("DIA_a.mgf"), newFile("b.mgf"));
    PanelTestSupport.settle(() -> tab.on(new MessageLcmsFilesAdded(paths)));
    final JLabel summary = tab.dataTypeSummaryLabel;
    assertTrue(summary.isVisible());
    assertEquals(TWO_MGF, summary.getText());
    assertEquals("the full text, as the line may be cut", TWO_MGF, summary.getToolTipText());
    assertEquals("printed on the console", Collections.emptyList(), printed);
  }

  @Test
  public void clearFilesClearsTheSummary() throws Exception {
    final List<Path> paths = Arrays.asList(newFile("c.mgf"), newFile("d.mgf"));
    PanelTestSupport.settle(() -> tab.on(new MessageLcmsFilesAdded(paths)));
    assertEquals(TWO_MGF, tab.dataTypeSummaryLabel.getText());
    PanelTestSupport.settle(() -> tab.on(new MessageLcmsClearFiles()));
    assertFalse(tab.dataTypeSummaryLabel.isVisible());
    assertEquals("", tab.dataTypeSummaryLabel.getText());
    assertNull(tab.dataTypeSummaryLabel.getToolTipText());
  }

  @Test
  public void aManifestThatGivesEveryDataTypeClearsTheSummary() throws Exception {
    final List<Path> paths = Arrays.asList(newFile("e.mgf"), newFile("f.mgf"));
    PanelTestSupport.settle(() -> tab.on(new MessageLcmsFilesAdded(paths)));
    assertEquals(TWO_MGF, tab.dataTypeSummaryLabel.getText());
    final Path g = newFile("g.mgf");
    final Path manifest = newFile("given.fp-manifest");
    Files.write(manifest, (g + "\texp\t1\tDDA\n").getBytes(StandardCharsets.UTF_8));
    final Exception[] thrown = new Exception[1];
    PanelTestSupport.settle(() -> {
      try {
        TabWorkflow.manifestLoad(tab, manifest);
      } catch (Exception e) {
        thrown[0] = e;
      }
    });
    assertNull(thrown[0]);
    assertEquals("files listed", 3, tab.getLcmsFiles().size());
    assertFalse(tab.dataTypeSummaryLabel.isVisible());
    assertEquals("printed on the console", Collections.emptyList(), printed);
  }

  /**
   * With the Detect data types box unchecked, added files get the data type their file name says and no summary shows;
   * the box is saved on this computer, in the runtime cache.
   */
  @Test
  public void uncheckedAddsFilesByTheirNamesWithNoSummary() throws Exception {
    final List<Path> paths = Collections.singletonList(newFile("DIA_h.mgf"));
    assertTrue("checked by default", tab.checkDetectDataTypes.isSelected());
    try {
      PanelTestSupport.settle(() -> tab.checkDetectDataTypes.setSelected(false));
      assertEquals(Boolean.FALSE.toString(), Fragpipe.propsVarGet(ThisAppProps.PROP_DETECT_DATA_TYPES));
      assertFalse(TabWorkflow.isDetectingDataTypes());
      PanelTestSupport.settle(() -> tab.on(new MessageLcmsFilesAdded(paths)));
      assertFalse(tab.dataTypeSummaryLabel.isVisible());
      assertEquals("DIA", tab.getLcmsFiles().get(0).getDataType());
      assertEquals(InputLcmsFile.FROM_FILE_NAME, tab.getLcmsFiles().get(0).getDataTypeSource());
    } finally {
      PanelTestSupport.settle(() -> tab.checkDetectDataTypes.setSelected(true));
    }
    assertTrue(TabWorkflow.isDetectingDataTypes());
  }

  /** The box has no name, so that neither a workflow nor the UI cache holds it. */
  @Test
  public void theDetectDataTypesBoxIsInNoWorkflow() {
    assertNull(tab.checkDetectDataTypes.getName());
    assertEquals(TabWorkflow.DETECT_DATA_TYPES_TIP, tab.checkDetectDataTypes.getToolTipText());
  }

  /** In a row narrower than the summary, the summary is cut at its end and the count of files keeps its width. */
  @Test
  public void aLongSummaryIsCutAndTheCountKeepsItsWidth() throws Exception {
    final int[] widths = new int[4];
    PanelTestSupport.settle(() -> {
      final JLabel summary = tab.dataTypeSummaryLabel;
      final String longText = String.join(" ", Collections.nCopies(80, "word"));
      tab.showDataTypeSummary(longText);
      final Container group = summary.getParent();
      final JLabel count = countLabel(group, summary);
      final int width = Math.max(group.getMinimumSize().width,
          count.getPreferredSize().width + 300);
      group.setSize(width, group.getPreferredSize().height + 400);
      group.doLayout();
      widths[0] = summary.getWidth();
      widths[1] = summary.getPreferredSize().width;
      widths[2] = count.getWidth();
      widths[3] = count.getPreferredSize().width;
      assertTrue("the summary ends inside the group", summary.getX() + summary.getWidth() <= group.getWidth());
    });
    assertTrue("the summary is shown: " + widths[0], widths[0] > 0);
    assertTrue("the summary is cut: " + widths[0] + " of " + widths[1], widths[0] < widths[1]);
    assertEquals("the count of files", widths[3], widths[2]);
  }

  /** The label on the summary's row before it: the count of files. */
  private static JLabel countLabel(Container group, JLabel summary) {
    JLabel before = null;
    for (Component c : group.getComponents()) {
      if (c == summary) {
        return before;
      }
      before = c instanceof JLabel ? (JLabel) c : null;
    }
    throw new AssertionError("the summary is not in its group");
  }

  /** A new empty file in {@link #folder}. */
  private static Path newFile(String name) throws IOException {
    return Files.createFile(folder.resolve(name));
  }
}
