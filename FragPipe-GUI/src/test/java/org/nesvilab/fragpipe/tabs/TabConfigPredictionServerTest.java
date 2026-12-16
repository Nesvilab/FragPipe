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
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.Edition.ACADEMIC_LICENSE;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.descendants;
import static org.nesvilab.utils.swing.PanelTestSupport.find;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.Component;
import java.awt.Container;
import java.awt.GraphicsEnvironment;
import java.awt.event.FocusEvent;
import java.awt.event.FocusListener;
import java.awt.event.MouseEvent;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.JComponent;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JTabbedPane;
import javax.swing.SwingUtilities;
import org.jsoup.Jsoup;
import org.junit.After;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.NetworkFlags;
import org.nesvilab.fragpipe.WorkflowDefaults;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.messages.NoteConfigDiaTracer;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.messages.NoteConfigMsfragger;
import org.nesvilab.fragpipe.messages.NoteConfigStatics;
import org.nesvilab.fragpipe.tools.transferlearning.PredictionServerPanel;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.TextConsole;

/**
 * The Config tab as each edition builds it, checked for both whichever one {@link Edition#CURRENT}
 * selects. The prediction server panel, a checkbox with the server's settings indented under it, is
 * reached by the UI cache and a headless workflow file through the tab's component tree
 * ({@link FragpipeCacheUtils#tabsLoad}), which finds only what the tab holds. An edition without
 * remote services hides the panel, but a checked box with a credential file that loads into it is
 * the explicit request that stops a Transfer Learning or Predicted Library run by name, so the
 * panel has to be in the tree there too. Settings saved before the checkbox name only the
 * credential file, and load with the checkbox as that file says. The tools come with the
 * installation in every edition, so no edition offers to download them. FragPipePlus refuses an
 * academic MSFragger, IonQuant or diaTracer, which the tool's tile says. Every tool links to its
 * docs: each engine from its tile, the other tools with a public page from the Supporting tools section, which names
 * the rest without a link.
 */
public class TabConfigPredictionServerTest {

  private static final String KEY_USE_SERVER = PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_USE_SERVER;
  private static final String KEY_CREDENTIAL = PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_CREDENTIAL;
  private static final String DOWNLOAD_UPDATE = "Download / Update";
  private static final List<String> SUPPORTING_TOOLS = List.of("TMT-Integrator", "MSBooster", "Philosopher",
      "PTMProphet-rs", "DIA-Umpire", "PTM-Shepherd", "MBG", "Skyline", "SAINT", "O-Pair", "Percolator", "FragSpecLib",
      "FragViz", "FragReporter", "FragDbSplitter", "FragMeta", "Glyco-Shepherd", "FPOP-Reporter", "GlycoReporter");
  private static final String TOOL_PATH = "/tools/tool.jar";
  private static final String TOOL_VERSION = "9.9";
  private static final String NA = "N/A";

  @Rule
  public final NoteConfigStatics noteConfigStatics = new NoteConfigStatics();

  private boolean networkWasEnabled;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /**
   * The tab's bottom link reads the remote properties, and a configured tool checks for updates;
   * this test stays off the network.
   */
  @Before
  public void stayOffline() {
    networkWasEnabled = NetworkFlags.ENABLE_NETWORK;
    NetworkFlags.ENABLE_NETWORK = false;
  }

  @After
  public void restoreNetwork() {
    NetworkFlags.ENABLE_NETWORK = networkWasEnabled;
  }

  /** The checkbox starts unchecked, so the tab opens with the server's settings hidden under it. */
  @Test
  public void thePanelIsInTheTabInEveryEditionAndShownOnlyWhereThereIsAServer() throws Exception {
    for (Edition edition : Edition.values()) {
      final JTabbedPane tabs = configTab(edition);
      final PredictionServerPanel panel = predictionServerPanel(tabs);
      assertEquals(edition.toString(), edition.allowsRemoteServices(), panel.isVisible());
      assertSame(edition.toString(), panel, checkbox(tabs).getParent());
      assertFalse(edition.toString(), checkbox(tabs).isSelected());
      assertFalse(edition.toString(), serverSettings(tabs).isVisible());
      assertTrue(edition.toString(), panel.isLocalBackend());
    }
  }

  /**
   * Settings saved before the checkbox name only the credential file, which then selected the server
   * by itself: they load with the box checked, and keep reaching the server.
   */
  @Test
  public void aLoadedCredentialReachesTheBoxInEveryEdition() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final JTabbedPane tabs = configTab(edition);
      final PredictionServerPanel panel = predictionServerPanel(tabs);
      assertEquals(edition.toString(), Collections.emptyList(), panel.remoteRequests());

      settle(() -> FragpipeCacheUtils.tabsLoad(Collections.singletonMap(KEY_CREDENTIAL, "server.key"), tabs));

      assertTrue(edition.toString(), checkbox(tabs).isSelected());
      assertTrue(edition.toString(), serverSettings(tabs).isVisible());
      assertEquals(edition.toString(), !server, panel.isLocalBackend());
      final List<String> requests = panel.remoteRequests();
      assertEquals(edition + " " + requests, server ? 0 : 1, requests.size());
      if (!server) {
        assertTrue(requests.get(0), requests.get(0).contains(KEY_CREDENTIAL));
      }
      assertEquals(edition.toString(), server ? "server.key" : "", panel.getCredentialPath());
      // and the UI cache carries both back out, hidden panel or not
      final Properties saved = FragpipeCacheUtils.tabsSave(tabs);
      assertEquals(edition.toString(), "server.key", saved.getProperty(KEY_CREDENTIAL));
      assertEquals(edition.toString(), "true", saved.getProperty(KEY_USE_SERVER));
    }
  }

  /**
   * The fragpipe.workflow an earlier FragCast run wrote carries the credential file's key empty. It
   * loads as the backend it ran with, also into a tab whose box is checked: left checked with no
   * credential file, the next run would be refused.
   */
  @Test
  public void olderSettingsWithoutACredentialFileUncheckTheBox() throws Exception {
    for (Edition edition : Edition.values()) {
      final JTabbedPane tabs = configTab(edition);
      settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(KEY_USE_SERVER, "true", KEY_CREDENTIAL, "server.key"), tabs));
      assertTrue(edition.toString(), checkbox(tabs).isSelected());

      settle(() -> FragpipeCacheUtils.tabsLoad(Collections.singletonMap(KEY_CREDENTIAL, ""), tabs));

      assertFalse(edition.toString(), checkbox(tabs).isSelected());
      assertFalse(edition.toString(), serverSettings(tabs).isVisible());
      assertTrue(edition.toString(), predictionServerPanel(tabs).isLocalBackend());
    }
  }

  /** A saved workflow leaves the Config tab out, so loading one leaves the checkbox and the box's settings alone. */
  @Test
  public void settingsThatNameNeitherLeaveTheCheckboxAsItIs() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final JTabbedPane tabs = configTab(edition);
      settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(KEY_USE_SERVER, "true", KEY_CREDENTIAL, "server.key"), tabs));

      settle(() -> FragpipeCacheUtils.tabsLoad(Collections.singletonMap("workdir", "out"), tabs));

      assertTrue(edition.toString(), checkbox(tabs).isSelected());
      assertEquals(edition.toString(), server ? "server.key" : "", predictionServerPanel(tabs).getCredentialPath());
    }
  }

  /**
   * Settings that have the checkbox load it whatever their credential file. Unchecked with a
   * credential file is FragCast, in every edition, with nothing to refuse. Checked without one
   * is the server where there is one, where a run is refused for the missing file; an edition without
   * remote services, which shows no checkbox to uncheck, runs FragCast without a word.
   */
  @Test
  public void settingsWithTheCheckboxLoadItWhateverTheirCredentialFile() throws Exception {
    for (Edition edition : Edition.values()) {
      final boolean server = edition.allowsRemoteServices();
      final JTabbedPane tabs = configTab(edition);
      final PredictionServerPanel panel = predictionServerPanel(tabs);

      settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(KEY_USE_SERVER, "false", KEY_CREDENTIAL, "server.key"), tabs));
      assertFalse(edition.toString(), checkbox(tabs).isSelected());
      assertTrue(edition.toString(), panel.isLocalBackend());
      assertEquals(edition.toString(), "", panel.getCredentialPath());
      assertEquals(edition.toString(), Collections.emptyList(), panel.remoteRequests());
      final Properties saved = FragpipeCacheUtils.tabsSave(tabs);
      assertEquals(edition.toString(), "false", saved.getProperty(KEY_USE_SERVER));
      assertEquals(edition.toString(), "server.key", saved.getProperty(KEY_CREDENTIAL));

      settle(() -> FragpipeCacheUtils.tabsLoad(Map.of(KEY_USE_SERVER, "true", KEY_CREDENTIAL, ""), tabs));
      assertTrue(edition.toString(), checkbox(tabs).isSelected());
      assertEquals(edition.toString(), !server, panel.isLocalBackend());
      assertEquals(edition.toString(), "", panel.getCredentialPath());
      assertEquals(edition.toString(), Collections.emptyList(), panel.remoteRequests());
    }
  }

  /**
   * The checkbox belongs to this computer, like the credential file: it is saved in the UI cache and
   * left out of saved workflows, so a workflow that lacks it does not reset it. Loading does not
   * filter it, so a headless workflow file can set it.
   */
  @Test
  public void theCheckboxIsSavedInTheUiCacheAndNotInWorkflows() throws Exception {
    assertEquals("false", FragpipeCacheUtils.tabsSave(configTab(Edition.FRAGPIPE)).getProperty(KEY_USE_SERVER));
    assertFalse(TabWorkflow.filterPropsForWorkflow(KEY_USE_SERVER));
    assertFalse(WorkflowDefaults.isCarried(KEY_USE_SERVER));
    assertTrue(TabWorkflow.filterPropsForUi(KEY_USE_SERVER));
  }

  /**
   * The prediction server's checkbox comes under the Engines section, at its left edge, with no box around it. The
   * settings under the checkbox take no room while they are hidden: the panel is then only the checkbox. Shown, they
   * start under it, in line with its text.
   */
  @Test
  public void theCheckboxComesUnderTheEnginesSectionWithItsSettingsIndented() throws Exception {
    final JTabbedPane tabs = configTab(Edition.FRAGPIPE);
    final JFrame frame = build(JFrame::new);
    try {
      settle(() -> {
        frame.add(tabs);
        frame.pack();
      });
      final PredictionServerPanel panel = predictionServerPanel(tabs);
      final ConfigSection engines = section(find(tabs, TabConfig.TAB_PREFIX + "tools-folder"));
      final JComponent settings = serverSettings(tabs);
      final AbstractButton checkbox = checkbox(tabs);
      assertEquals("Engines", engines.title().getText());
      assertEquals(PredictionServerPanel.NAME_USE_SERVER, checkbox.getText());
      assertFalse("the settings do not hold the checkbox", SwingUtilities.isDescendingFrom(checkbox, settings));
      assertTrue("the panel starts under the Engines section", top(panel, tabs) >= bottom(engines, tabs));
      assertEquals("the checkbox starts where the Engines section does",
          SwingUtilities.convertPoint(engines, 0, 0, tabs).x, SwingUtilities.convertPoint(checkbox, 0, 0, tabs).x);
      assertFalse(settings.isVisible());
      assertEquals("the hidden settings take no room: the panel is only the checkbox", checkbox.getHeight(),
          panel.getHeight());

      settle(() -> {
        checkbox.setSelected(true);
        frame.pack();
      });
      assertTrue(settings.isVisible());
      assertTrue("the settings start under the checkbox", top(settings, tabs) >= bottom(checkbox, tabs));
      assertTrue("the settings are indented", SwingUtilities.convertPoint(settings, 0, 0, tabs).x
          > SwingUtilities.convertPoint(checkbox, 0, 0, tabs).x);
    } finally {
      settle(frame::dispose);
    }
  }

  @Test
  public void noEditionOffersToDownloadTheTools() throws Exception {
    for (Edition edition : Edition.values()) {
      assertFalse(edition.toString(), holdsButton(configTab(edition), DOWNLOAD_UPDATE));
    }
  }

  /**
   * Each engine's name on its tile is the link to its docs, plain until the mouse is over it or it has the focus, its
   * tooltip the address. MSFragger, IonQuant and diaTracer link to their own sites; FragDIA, FragNovo and FragCast have
   * no docs page yet, and link to FragPipe's home page until they do. No tile has a link but its name.
   */
  @Test
  public void eachTilesNameLinksTheEnginesDocsInEveryEdition() throws Exception {
    for (Edition edition : Edition.values()) {
      final TabConfig tab = (TabConfig) configTab(edition).getComponentAt(0);
      for (ConfigEngine engine : ConfigEngine.values()) {
        final EngineTile tile = tab.tile(engine);
        final LinkLabel link = tile.link();
        assertEquals(engine.displayName, link.linkText());
        assertEquals(engine.url, link.url);
        assertEquals(engine.url, link.getToolTipText());
        assertTrue(link.quiet);
        assertFalse("plain until the mouse is over it", link.lit());
        assertFalse("not underlined", link.getText().contains("<u>"));
        assertEquals(List.of(link), descendants(tile).stream().filter(c -> c instanceof LinkLabel)
            .collect(Collectors.toList()));
      }
    }
    final LinkLabel link = ((TabConfig) configTab(Edition.CURRENT).getComponentAt(0)).tile(ConfigEngine.MSFRAGGER).link();
    settle(() -> link.dispatchEvent(new MouseEvent(link, MouseEvent.MOUSE_ENTERED, 0, 0, 1, 1, 0, false)));
    assertTrue("lit under the mouse", link.lit());
    assertTrue("underlined under the mouse", link.getText().contains("<u>"));
    settle(() -> link.dispatchEvent(new MouseEvent(link, MouseEvent.MOUSE_EXITED, 0, 0, 1, 1, 0, false)));
    assertFalse("plain again", link.lit());
    // the focus manager drops a focus event sent to a label in no window that shows: tell its listeners directly
    settle(() -> {
      for (FocusListener l : link.getFocusListeners()) {
        l.focusGained(new FocusEvent(link, FocusEvent.FOCUS_GAINED));
      }
    });
    assertTrue("lit while focused", link.lit());
    settle(() -> {
      for (FocusListener l : link.getFocusListeners()) {
        l.focusLost(new FocusEvent(link, FocusEvent.FOCUS_LOST));
      }
    });
    assertFalse("plain again", link.lit());
  }

  /**
   * The Supporting tools section names each of the other tools, in this order, and links the docs of each one with a
   * page of its own.
   */
  @Test
  public void theSupportingToolsSectionNamesTheOtherToolsAndLinksTheirDocs() throws Exception {
    for (Edition edition : Edition.values()) {
      final ConfigSection section = supportingToolsSection(configTab(edition));
      final Map<String, String> urls = new LinkedHashMap<>();
      for (JLabel tool : supportingToolLabels(section)) {
        if (tool instanceof LinkLabel) {
          urls.put(((LinkLabel) tool).linkText(), ((LinkLabel) tool).url);
        } else {
          urls.put(tool.getText(), null);
        }
      }
      assertEquals(edition.toString(), SUPPORTING_TOOLS, new ArrayList<>(urls.keySet()));
      assertEquals(edition.toString(), TabConfig.SUPPORTING_TOOLS, urls);
      assertEquals("https://diaumpire.nesvilab.org/", urls.get("DIA-Umpire"));
      assertEquals("https://saint-apms.sourceforge.net/Main.html", urls.get("SAINT"));
      assertEquals("https://github.com/Nesvilab/MBG", urls.get("MBG"));
      assertNull("FragSpecLib has no public page to link", urls.get("FragSpecLib"));
    }
  }

  /**
   * The Supporting tools wrap to the section's width: at a narrow window they take several lines, none wider than the
   * section, and no line starts with a separator.
   */
  @Test
  public void theSupportingToolsWrapToTheSectionsWidth() throws Exception {
    final JTabbedPane tabs = configTab(Edition.CURRENT);
    final JFrame frame = build(JFrame::new);
    try {
      settle(() -> {
        frame.add(tabs);
        frame.pack();
        frame.setSize(640, frame.getHeight());
        frame.validate();
      });
      // the resize of the line asks for another layout, at the height its lines take at its width
      settle(frame::validate);
      settle(frame::validate);
      final ConfigSection section = supportingToolsSection(tabs);
      final List<JLabel> tools = supportingToolLabels(section);
      final Container line = tools.get(tools.size() - 1).getParent();
      final List<Integer> lineTops = new ArrayList<>();
      for (Component item : line.getComponents()) {
        assertTrue("an item passes the right edge: " + item.getBounds() + " in " + line.getWidth(),
            item.getX() + item.getWidth() <= line.getWidth());
        if (!lineTops.contains(item.getY())) {
          lineTops.add(item.getY());
        }
        // each item is a tool, or a tool with the separator after it: no line starts with a separator
        final Component first = item instanceof JPanel ? ((JPanel) item).getComponent(0) : item;
        assertTrue("an item starts with " + first, tools.contains(first));
      }
      assertTrue("the tools fit on one line at 640 px: " + lineTops, lineTops.size() > 1);
      assertTrue("the section is shorter than its tools: " + section.body().getHeight() + " < " + line.getHeight(),
          line.getHeight() <= section.body().getHeight());
    } finally {
      settle(frame::dispose);
    }
  }

  private static ConfigSection supportingToolsSection(Container root) {
    return descendants(root).stream()
        .filter(c -> c instanceof ConfigSection && "Supporting tools".equals(((ConfigSection) c).title().getText()))
        .map(c -> (ConfigSection) c).findFirst().orElseThrow(() -> new AssertionError("no Supporting tools section"));
  }

  /** The labels of the Supporting tools section that name a tool, links or not, without the separators. */
  private static List<JLabel> supportingToolLabels(ConfigSection section) {
    final String separator = EngineState.DOT.strip();
    return descendants(section.body()).stream().filter(c -> c instanceof JLabel).map(c -> (JLabel) c)
        .filter(l -> !separator.equals(l.getText())).collect(Collectors.toList());
  }

  /** The version lines start below the tools folder row. */
  @Test
  public void theToolsVersionLinesStartBelowTheToolsFolderRowInEveryEdition() throws Exception {
    for (Edition edition : Edition.values()) {
      final JTabbedPane tabs = configTab(edition);
      final JFrame frame = build(JFrame::new);
      try {
        settle(() -> {
          frame.add(tabs);
          frame.pack();
        });
        final Component folder = find(tabs, TabConfig.TAB_PREFIX + "tools-folder");
        final Component version = find(tabs, Fragpipe.APPEND_NO_CACHE.apply(TabConfig.TAB_PREFIX + "msfragger.version-info"));
        final int folderBottom = SwingUtilities.convertPoint(folder, 0, folder.getHeight(), tabs).y;
        final int versionTop = SwingUtilities.convertPoint(version, 0, 0, tabs).y;
        assertTrue(edition + ": the MSFragger version line starts at y=" + versionTop + ", inside the tools folder row ending at y=" + folderBottom,
            versionTop >= folderBottom);
      } finally {
        settle(frame::dispose);
      }
    }
  }

  /**
   * Each tool's tile follows the tab's edition: an academic MSFragger, IonQuant or diaTracer is
   * usable in FragPipe, and FragPipePlus says beside its version that it needs a commercial license.
   */
  @Test
  public void eachToolsTileFollowsTheTabsEdition() throws Exception {
    for (Edition edition : Edition.values()) {
      final JTabbedPane tabs = configTab(edition);
      final TabConfig tab = (TabConfig) tabs.getComponentAt(0);

      final NoteConfigMsfragger msfragger = new NoteConfigMsfragger(TOOL_PATH, TOOL_VERSION, ACADEMIC_LICENSE, NA, NA, NA, true, false, null);
      settle(() -> tab.on(msfragger));
      assertTile(edition, tab, ConfigEngine.MSFRAGGER);

      final NoteConfigIonQuant ionQuant = new NoteConfigIonQuant(TOOL_PATH, TOOL_VERSION, ACADEMIC_LICENSE, NA, NA, NA, true, false, null);
      settle(() -> tab.on(ionQuant));
      assertTile(edition, tab, ConfigEngine.IONQUANT);

      final NoteConfigDiaTracer diaTracer = new NoteConfigDiaTracer(TOOL_PATH, TOOL_VERSION, ACADEMIC_LICENSE, NA, NA, NA, true, false, null);
      settle(() -> tab.on(diaTracer));
      assertTile(edition, tab, ConfigEngine.DIATRACER);
    }
  }

  /** The tab Fragpipe builds names no edition: it is the one {@link Edition#CURRENT} selects. */
  @Test
  public void theTabFollowsTheCurrentEditionWhenNoneIsNamed() throws Exception {
    final boolean server = Edition.CURRENT.allowsRemoteServices();
    final JTabbedPane tabs = build(() -> tabbed(new TabConfig(new TextConsole())));
    final PredictionServerPanel panel = predictionServerPanel(tabs);
    assertEquals(server, panel.isVisible());
    assertFalse(holdsButton(tabs, DOWNLOAD_UPDATE));

    settle(() -> FragpipeCacheUtils.tabsLoad(Collections.singletonMap(KEY_CREDENTIAL, "server.key"), tabs));
    assertEquals(server ? "server.key" : "", panel.getCredentialPath());
  }

  @Test
  public void aTabForNoEditionIsRefused() {
    final NullPointerException e = assertThrows(NullPointerException.class, () -> new TabConfig(new TextConsole(), null));
    assertEquals("edition must not be null", e.getMessage());
  }

  private static JTabbedPane configTab(Edition edition) throws Exception {
    return build(() -> tabbed(new TabConfig(new TextConsole(), edition)));
  }

  private static JTabbedPane tabbed(TabConfig tab) {
    final JTabbedPane tabs = new JTabbedPane();
    tabs.addTab(TabConfig.TAB_NAME, tab);
    return tabs;
  }

  /** The panel the tab built, found the way a load finds its fields: through the component tree. */
  private static PredictionServerPanel predictionServerPanel(JTabbedPane tabs) {
    final Component credential = SwingUtils.mapComponentsByName(tabs, false).get(KEY_CREDENTIAL);
    assertNotNull("the Config tab holds no " + KEY_CREDENTIAL + ", so a load cannot reach the prediction server panel", credential);
    for (Component c = credential; c != null; c = c.getParent()) {
      if (c instanceof PredictionServerPanel) {
        return (PredictionServerPanel) c;
      }
    }
    throw new AssertionError(KEY_CREDENTIAL + " is not inside a PredictionServerPanel");
  }

  /** The "Use an AlphaPeptDeep prediction server" checkbox, found the same way. */
  private static AbstractButton checkbox(JTabbedPane tabs) {
    final Component checkbox = SwingUtils.mapComponentsByName(tabs, false).get(KEY_USE_SERVER);
    assertNotNull("the Config tab holds no " + KEY_USE_SERVER + ", so a load cannot reach the checkbox", checkbox);
    return (AbstractButton) checkbox;
  }

  /** The server's settings, which the checkbox shows and hides: the block of the panel that holds the credential file. */
  private static JComponent serverSettings(JTabbedPane tabs) {
    final PredictionServerPanel panel = predictionServerPanel(tabs);
    for (Component c = find(tabs, KEY_CREDENTIAL); c != null; c = c.getParent()) {
      if (c.getParent() == panel) {
        return (JComponent) c;
      }
    }
    throw new AssertionError("the credential file is in no block of its panel");
  }

  /** The section of the Config tab that holds {@code inside}. */
  private static ConfigSection section(Component inside) {
    for (Component c = inside.getParent(); c != null; c = c.getParent()) {
      if (c instanceof ConfigSection) {
        return (ConfigSection) c;
      }
    }
    throw new AssertionError(inside.getName() + " is in no section");
  }

  private static int top(Component c, Component in) {
    return SwingUtilities.convertPoint(c, 0, 0, in).y;
  }

  private static int bottom(Component c, Component in) {
    return SwingUtilities.convertPoint(c, 0, c.getHeight(), in).y;
  }

  /**
   * The tile of {@code engine} shows the academic build of version {@link #TOOL_VERSION}: usable in FragPipe, and
   * refused, with the reason beside its version, in FragPipePlus. Its status label, which keeps the name the version
   * line had, says the same.
   */
  private static void assertTile(Edition edition, TabConfig tab, ConfigEngine engine) {
    final EngineTile tile = tab.tile(engine);
    final boolean refused = !edition.licenseRejection(engine.displayName, ACADEMIC_LICENSE).isEmpty();
    final String what = edition + " " + engine.displayName;
    assertEquals(what, refused ? EngineState.Kind.REFUSED : EngineState.Kind.OK, tile.state().kind);
    assertEquals(what, refused ? TOOL_VERSION + " — needs a commercial license" : TOOL_VERSION, tile.statusText());
    assertSame(what, tile.statusLabel(), find(tab, Fragpipe.APPEND_NO_CACHE.apply(engine.versionInfoName())));
    assertEquals(what, tile.statusText(), Jsoup.parse(tile.statusLabel().getText()).text());
  }

  private static boolean holdsButton(Container root, String text) {
    return descendants(root).stream().anyMatch(c -> c instanceof AbstractButton && text.equals(((AbstractButton) c).getText()));
  }
}
