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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;
import static org.nesvilab.utils.swing.PanelTestSupport.build;

import java.awt.GraphicsEnvironment;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Properties;
import java.util.concurrent.CopyOnWriteArrayList;
import javax.swing.JTabbedPane;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.Assume;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessagePrintToConsole;
import org.nesvilab.fragpipe.tabs.TabConfig;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.nesvilab.fragpipe.tools.transferlearning.PredictionServerPanel;
import org.nesvilab.fragpipe.util.StreamingLogWriter;
import org.nesvilab.utils.swing.TextConsole;

/**
 * What a headless run says about the tools folders it is given before the workflow loads, where
 * those notes go, and what the UI cache saves of the folder, in each edition. Every edition uses the
 * tools folder in its installation: --config-tools-folder is ignored with a warning, and so is a
 * folder the workflow or the UI cache names.
 *
 * <p>The notes have to reach the run's log file, which takes only what the console prints after it
 * opened; the run clears the console when it starts, before the log opens. The test stands in for
 * TabRun, which appends what a {@link MessagePrintToConsole} says to its console.
 */
public class FragpipeToolsFolderTest {

  private static final String INSTALLATION = folder("FragPipe", "tools");
  private static final String LOADED = folder("elsewhere", "tools");
  private static final String FLAG = folder("given", "tools");
  private static final String FLAG_NOTE = "WARNING: FragPipe ignores --config-tools-folder " + FLAG
      + "; it always uses the tools folder in its installation, " + INSTALLATION + ".";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final List<String> printed = new CopyOnWriteArrayList<>();

  @Subscribe
  public void on(MessagePrintToConsole m) {
    printed.add(m.text);
    m.console.append(m.color, m.text);
    if (m.addNewline) {
      m.console.append("\n");
    }
  }

  @Before
  public void listen() {
    Bus.register(this);
  }

  @After
  public void stopListening() {
    Bus.unregister(this);
  }

  /**
   * The flag no longer reaches the workflow, whose folder the Config tab ignores as well: the run
   * warns about the one and notes the other, and leaves the workflow as it was loaded.
   */
  @Test
  public void everyEditionWarnsAboutTheFlagAndNotesTheWorkflowsFolderAndLeavesTheWorkflowAlone() {
    for (Edition edition : Edition.values()) {
      final String title = edition.programTitle();
      final Properties workflow = workflowWithToolsFolder(LOADED);

      final List<String> notes = Fragpipe.headlessToolsFolderNotes(edition, workflow, null, FLAG, INSTALLATION);

      assertEquals(Arrays.asList(
              "WARNING: " + title + " ignores --config-tools-folder " + FLAG
                  + "; it always uses the tools folder in its installation, " + INSTALLATION + ".",
              title + " ignores the tools folder " + LOADED + " that the workflow or the UI cache names, and uses " + INSTALLATION + "."),
          notes);
      assertEquals(edition.toString(), LOADED, workflow.getProperty(ToolsFolder.KEY));
    }
  }

  @Test
  public void everyEditionNotesACachedFolderItIgnoresWithoutTheFlag() {
    for (Edition edition : Edition.values()) {
      final Properties workflow = new Properties();

      final List<String> notes = Fragpipe.headlessToolsFolderNotes(edition, workflow, workflowWithToolsFolder(LOADED), null, INSTALLATION);

      assertEquals(Collections.singletonList(edition.programTitle() + " ignores the tools folder " + LOADED
              + " that the workflow or the UI cache names, and uses " + INSTALLATION + "."),
          notes);
      assertTrue(edition.toString(), workflow.isEmpty());
    }
  }

  @Test
  public void aRunWithoutTheFlagOrAnotherFolderHasNothingToSay() {
    for (Edition edition : Edition.values()) {
      assertEquals(Collections.emptyList(),
          Fragpipe.headlessToolsFolderNotes(edition, workflowWithToolsFolder(INSTALLATION), null, null, INSTALLATION));
    }
  }

  /** The notes held back until the log opened are printed after the line that says where it is, and reach it. */
  @Test
  public void theNotesReachTheLog() throws IOException {
    final Path logPath = tmp.getRoot().toPath().resolve("log.txt");

    final StreamingLogWriter log = FragpipeRun.startConsoleLog(logPath, new TextConsole(), "Log is being written to " + logPath,
        Collections.singletonList(FLAG_NOTE));
    log.finish();

    assertEquals(Arrays.asList("Log is being written to " + logPath, FLAG_NOTE), Files.readAllLines(logPath));
  }

  /** Without a log the notes still go to the console, which a headless run copies to its output. */
  @Test
  public void theNotesReachTheConsoleWhenTheLogCannotBeOpened() throws IOException {
    final Path notAFile = tmp.newFolder("log.txt").toPath();

    try {
      FragpipeRun.startConsoleLog(notAFile, new TextConsole(), "Log is being written to " + notAFile, Collections.singletonList(FLAG_NOTE));
      fail("a folder cannot be opened as the log");
    } catch (IOException expected) {
      assertEquals(Collections.singletonList(FLAG_NOTE), printed);
    }
  }

  /** No edition saves the folder in the UI cache, which every installation of the same version shares. */
  @Test
  public void noEditionSavesTheFolderInTheUiCache() throws Exception {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
    final TabConfig previous = Bus.getStickyEvent(TabConfig.class);
    final boolean networkWasEnabled = NetworkFlags.ENABLE_NETWORK;
    NetworkFlags.ENABLE_NETWORK = false;
    final JTabbedPane tabs = build(() -> {
      final JTabbedPane pane = new JTabbedPane();
      pane.addTab(TabConfig.TAB_NAME, new TabConfig(new TextConsole()));
      return pane;
    });
    final TabConfig tab = (TabConfig) tabs.getComponentAt(0);
    try {
      for (Edition edition : Edition.values()) {
        final Properties cached = Fragpipe.uiCacheProps(edition, tabs);
        assertFalse(edition.toString(), cached.containsKey(ToolsFolder.KEY));
        assertTrue("the tab's other fields are saved",
            cached.containsKey(PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_INSTRUMENT));
      }
    } finally {
      Bus.unregister(tab);
      Bus.removeStickyEvent(tab);
      if (previous != null) {
        Bus.postSticky(previous);
      }
      NetworkFlags.ENABLE_NETWORK = networkWasEnabled;
    }
  }

  private static Properties workflowWithToolsFolder(String folder) {
    final Properties props = new Properties();
    props.setProperty(ToolsFolder.KEY, folder);
    return props;
  }

  private static String folder(String... names) {
    return Paths.get("", names).toAbsolutePath().normalize().toString();
  }
}
