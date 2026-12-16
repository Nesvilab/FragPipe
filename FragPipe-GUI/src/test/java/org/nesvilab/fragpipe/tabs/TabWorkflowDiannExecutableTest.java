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

import static java.nio.charset.StandardCharsets.UTF_8;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Properties;
import org.greenrobot.eventbus.Subscribe;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.messages.MessageLoadUi;
import org.nesvilab.fragpipe.messages.NoteFragpipeCache;
import org.nesvilab.fragpipe.tools.diann.DiannPanel;

/**
 * The DIA-NN executable names a file on the computer it was set on, so a saved workflow leaves it out, and a workflow
 * loaded in the GUI, which may be a run's fragpipe.workflow or one written by hand, does not set it.
 */
public class TabWorkflowDiannExecutableTest {

  private static final String KEY = DiannPanel.KEY_EXECUTABLE_PATH;

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final List<MessageLoadUi> loaded = Collections.synchronizedList(new ArrayList<>());

  @Subscribe
  public void on(MessageLoadUi m) {
    loaded.add(m);
  }

  @Test
  public void aSavedWorkflowLeavesItOut() throws IOException {
    assertFalse(TabWorkflow.filterPropsForWorkflow(KEY));
    assertTrue(TabWorkflow.filterPropsForWorkflow("diann.run-diann"));

    final Properties ui = new Properties();
    ui.setProperty(KEY, "C:\\DIA-NN\\2.2.0\\DiaNN.exe");
    ui.setProperty("diann.run-diann", "true");
    final Path file = tmp.getRoot().toPath().resolve("saved.workflow");
    TabWorkflow.saveWorkflow(file, "", ui);
    final PropsFile saved = new PropsFile(file, "test");
    saved.load();

    assertFalse(saved.containsKey(KEY));
    assertEquals("true", saved.getProperty("diann.run-diann"));
  }

  @Test
  public void aWorkflowLoadedInTheGuiDoesNotSetIt() {
    final Properties workflow = new Properties();
    workflow.setProperty(KEY, "/home/someone/diann/diann-linux");
    workflow.setProperty("diann.run-diann", "true");
    workflow.setProperty("diann.cmd-opts", "");

    TabWorkflow.removeDiannExecutable(workflow);

    assertFalse(workflow.containsKey(KEY));
    assertEquals(2, workflow.size());
  }

  /**
   * A workflow file loaded in the GUI, as "Load workflow" loads a custom one and "Load job" a job's, is loaded without
   * the DIA-NN executable and the tools folder it names, and with its other settings.
   */
  @Test
  public void aWorkflowFileLoadedInTheGuiIsLoadedWithoutIt() throws IOException {
    final Path file = Files.write(tmp.getRoot().toPath().resolve("fragpipe.workflow"), Arrays.asList(
        "workflow.description=A run's workflow",
        KEY + "=/home/someone/diann/diann-linux",
        ToolsFolder.KEY + "=/home/someone/tools",
        "diann.run-diann=true"), UTF_8);
    final List<String> shown = new ArrayList<>();

    // the runtime cache, where the load notes the workflow's folder
    final NoteFragpipeCache previous = Bus.getStickyEvent(NoteFragpipeCache.class);
    Bus.postSticky(new NoteFragpipeCache(new PropsFile(tmp.getRoot().toPath().resolve("runtime.cache"), "test"),
        new PropsFile(tmp.getRoot().toPath().resolve("ui.cache"), "test")));
    Bus.register(this);
    try {
      TabWorkflow.loadCustomWorkflow(null, shown::add, file, "Custom");
    } finally {
      Bus.unregister(this);
      Bus.removeStickyEvent(NoteFragpipeCache.class);
      if (previous != null) {
        Bus.postSticky(previous);
      }
    }

    assertEquals(1, loaded.size());
    final Properties props = loaded.get(0).props;
    assertFalse(props.containsKey(KEY));
    assertFalse(props.containsKey(ToolsFolder.KEY));
    assertEquals("true", props.getProperty("diann.run-diann"));
    assertEquals(Collections.singletonList("A run's workflow"), shown);
  }
}
