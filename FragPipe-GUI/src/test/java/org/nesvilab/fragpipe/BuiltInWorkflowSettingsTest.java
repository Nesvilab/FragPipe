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

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.junit.After;
import org.junit.Assume;
import org.junit.BeforeClass;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.PropsFile;
import org.nesvilab.fragpipe.tabs.TabDatabase;
import org.nesvilab.fragpipe.tabs.TabDeNovo;
import org.nesvilab.fragpipe.tabs.TabDiaPseudoMs2;
import org.nesvilab.fragpipe.tabs.TabDownstream;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tabs.TabQuant;
import org.nesvilab.fragpipe.tabs.TabReports;
import org.nesvilab.fragpipe.tabs.TabRun;
import org.nesvilab.fragpipe.tabs.TabSkyline;
import org.nesvilab.fragpipe.tabs.TabLibraryBuilder;
import org.nesvilab.fragpipe.tabs.TabValidation;
import org.nesvilab.utils.swing.PanelTestSupport;
import org.nesvilab.utils.swing.TextConsole;

/**
 * Every built-in workflow has every setting the tabs save that a workflow carries ({@link WorkflowDefaults#isCarried}),
 * so loading one, as the GUI does when it starts, takes each of those settings from the workflow and none from the
 * defaults ({@link WorkflowDefaults#fillMissing}). A built-in workflow without a setting would load it at its default,
 * whatever the workflow's other settings are. The DIA-NN executable, a file on this computer, is a setting no workflow
 * carries, and no built-in workflow names one.
 * <p>
 * The tabs are built as FragPipe builds them ({@code Fragpipe.createTabs}), without the Config tab, whose settings no
 * workflow carries, and the Workflow tab, which needs FragPipe's runtime properties.
 */
public class BuiltInWorkflowSettingsTest {

  /** The DIA-NN executable the DIA panel of the Quant tab names, a path on this computer. */
  private static final String DIANN_EXECUTABLE = "diann.executable-path";

  private JTabbedPane tabs;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The tabs and their panels register on the bus and post themselves there; they are taken off again. */
  @After
  public void takeTheTabsOffTheBus() throws Exception {
    if (tabs == null) {
      return;
    }
    SwingUtilities.invokeAndWait(() -> {
      for (Component c : PanelTestSupport.descendants(tabs)) {
        if (Bus.isRegistered(c)) {
          Bus.unregister(c);
        }
        Bus.removeStickyEvent((Object) c);
      }
    });
  }

  @Test
  public void everyBuiltInWorkflowHasEverySettingTheTabsSave() throws Exception {
    final Path dir = Paths.get("..", "workflows");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isDirectory(dir));
    final List<Path> workflows;
    try (Stream<Path> s = Files.list(dir)) {
      workflows = s.filter(p -> p.toString().endsWith(".workflow")).sorted().collect(Collectors.toList());
    }
    assertFalse(workflows.isEmpty());

    tabs = tabs();
    final AtomicReference<Set<String>> saved = new AtomicReference<>();
    SwingUtilities.invokeAndWait(() -> saved.set(new TreeSet<>(Fragpipe.settingsOf(tabs).keySet())));
    final Set<String> carried = saved.get().stream().filter(WorkflowDefaults::isCarried)
        .collect(Collectors.toCollection(TreeSet::new));
    for (String key : List.of("msfragger.combine_ms3", "glycoshepherd.prebuild_ms1_indices",
        "tab-run.save_fragviz_project", "ionquant.mbrwithingroup")) {
      assertTrue(key, carried.contains(key));
    }
    // DIA-NN's executable is this computer's: the Quant tab saves it, for the UI cache, but no workflow carries
    // it, so a built-in workflow holds none and loading one leaves it as it was.
    assertTrue(saved.get().contains(DIANN_EXECUTABLE));
    assertFalse(carried.contains(DIANN_EXECUTABLE));

    for (Path wf : workflows) {
      final PropsFile workflow = new PropsFile(wf, "test");
      workflow.load();
      assertFalse(wf.toString(), workflow.containsKey(DIANN_EXECUTABLE));
      final Set<String> lacking = carried.stream().filter(k -> !workflow.containsKey(k))
          .collect(Collectors.toCollection(TreeSet::new));
      assertEquals(wf.toString(), Set.of(), lacking);
    }
  }

  /** The tabs in the order FragPipe builds them: the Run tab looks up the Report panel the Special Reports tab posts. */
  private static JTabbedPane tabs() throws Exception {
    return PanelTestSupport.build(() -> {
      final JTabbedPane tp = new JTabbedPane();
      tp.addTab("DIA Pseudo MS2", new TabDiaPseudoMs2());
      tp.addTab("Database", new TabDatabase());
      tp.addTab(Fragpipe.TAB_NAME_MSFRAGGER, new TabMsfragger());
      final TabValidation validation = new TabValidation();
      tp.addTab("Validation", validation);
      tp.addTab("Glyco", new TabGlyco());
      final TabLibraryBuilder libraryBuilder = new TabLibraryBuilder();
      tp.addTab(TabLibraryBuilder.TAB_NAME, libraryBuilder);
      tp.addTab(TabQuant.TAB_NAME, new TabQuant());
      tp.addTab("De Novo", new TabDeNovo());
      tp.addTab("Skyline", new TabSkyline());
      tp.addTab("Special Reports", new TabReports());
      final TabDownstream downstream = new TabDownstream();
      tp.addTab("Run", new TabRun(new TextConsole(), downstream));
      tp.addTab("Downstream", downstream);
      return tp;
    });
  }
}
