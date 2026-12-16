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
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.Edition.ACADEMIC_LICENSE;
import static org.nesvilab.fragpipe.Edition.COMMERCIAL_LICENSE;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.descendants;
import static org.nesvilab.utils.swing.PanelTestSupport.find;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.function.Consumer;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.JTabbedPane;
import javax.swing.JTextField;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.NetworkFlags;
import org.nesvilab.fragpipe.PlatformBinary;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.FragpipeCacheUtils;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.messages.MessageBalloon;
import org.nesvilab.fragpipe.messages.MessageDiaTracerNewBin;
import org.nesvilab.fragpipe.messages.MessageFragCastNewBin;
import org.nesvilab.fragpipe.messages.MessageFragDiaNewBin;
import org.nesvilab.fragpipe.messages.MessageFragNovoNewBin;
import org.nesvilab.fragpipe.messages.MessageIonQuantNewBin;
import org.nesvilab.fragpipe.messages.MessageMsfraggerNewBin;
import org.nesvilab.fragpipe.messages.NoteConfigDiaTracer;
import org.nesvilab.fragpipe.messages.NoteConfigFragCast;
import org.nesvilab.fragpipe.messages.NoteConfigFragDia;
import org.nesvilab.fragpipe.messages.NoteConfigFragNovo;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.messages.NoteConfigMsfragger;
import org.nesvilab.fragpipe.messages.NoteConfigStatics;
import org.nesvilab.fragpipe.tools.denovo.FragNovoLocal;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracer;
import org.nesvilab.fragpipe.tools.fragcast.FragCast;
import org.nesvilab.fragpipe.tools.fragdia.FragDia;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.swing.TextConsole;

/**
 * The tools folder row of the Config tab in each edition. Every edition shows the installation's
 * folder as read-only text, without Browse, and keeps it whatever a workflow or the UI cache loads,
 * and whatever a headless run was given with --config-tools-folder. Loads reach the field the way
 * {@link FragpipeCacheUtils#tabsLoad} reaches every field: through the tab's component tree. The
 * balloons about MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast point at the field,
 * and end with the installation's folder and "Reinstall" and the edition's title, since the tools
 * come with the installation and nothing downloads them. Only those about the first three stop a
 * headless run: a run needs the others only when it uses them.
 */
public class TabConfigLockedToolsFolderTest {

  private static final String LOADED = Paths.get("", "elsewhere", "tools").toAbsolutePath().toString();
  private static final String FLAG = Paths.get("", "given", "tools").toAbsolutePath().toString();
  private static final String NOWHERE = "/tools/tool.jar";
  private static final String NA = "N/A";

  @Rule
  public final NoteConfigStatics noteConfigStatics = new NoteConfigStatics();

  private final List<MessageBalloon> balloons = new CopyOnWriteArrayList<>();
  private boolean networkWasEnabled;
  private boolean wasHeadless;
  private String flag;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  /** The tab's bottom link reads the remote properties; this test stays off the network. */
  @Before
  public void saveStatics() {
    networkWasEnabled = NetworkFlags.ENABLE_NETWORK;
    NetworkFlags.ENABLE_NETWORK = false;
    wasHeadless = Fragpipe.headless;
    flag = Fragpipe.toolsFolderPath;
    Bus.register(this);
  }

  @After
  public void restoreStatics() {
    Bus.unregister(this);
    Fragpipe.toolsFolderPath = flag;
    Fragpipe.headless = wasHeadless;
    NetworkFlags.ENABLE_NETWORK = networkWasEnabled;
  }

  @Test
  public void everyEditionShowsTheInstallationsFolderAsReadOnlyTextWithoutBrowse() throws Exception {
    for (Edition edition : Edition.values()) {
      final JTextField field = toolsFolder(configTab(edition));

      assertEquals(edition.toString(), ToolsFolder.installation(), field.getText());
      assertFalse("the folder is not the user's to type", field.isEditable());
      assertTrue("the text can still be selected and copied", field.isEnabled());
      assertTrue(field.getToolTipText(),
          field.getToolTipText().contains(edition.programTitle() + " always uses the tools folder in its installation."));
      assertFalse(edition.toString(), holdsBrowse(field));
    }
  }

  @Test
  public void everyEditionKeepsItsFolderWhateverAWorkflowOrTheUiCacheLoads() throws Exception {
    for (Edition edition : Edition.values()) {
      final JTabbedPane tabs = configTab(edition);

      Fragpipe.headless = false;
      load(tabs, LOADED);
      assertEquals(edition.toString(), ToolsFolder.installation(), toolsFolder(tabs).getText());

      Fragpipe.headless = true;
      Fragpipe.toolsFolderPath = null;
      load(tabs, LOADED);
      assertEquals("a headless run without the flag", ToolsFolder.installation(), toolsFolder(tabs).getText());
    }
  }

  /** The flag is ignored: the field holds the installation's folder from the start and after every load. */
  @Test
  public void aHeadlessRunGivenTheFlagShowsTheInstallationsFolder() throws Exception {
    Fragpipe.headless = true;
    Fragpipe.toolsFolderPath = FLAG;

    for (Edition edition : Edition.values()) {
      final JTabbedPane tabs = configTab(edition);
      assertEquals(edition.toString(), ToolsFolder.installation(), toolsFolder(tabs).getText());
      load(tabs, LOADED);
      assertEquals(edition.toString(), ToolsFolder.installation(), toolsFolder(tabs).getText());
      load(tabs, FLAG);
      assertEquals(edition.toString(), ToolsFolder.installation(), toolsFolder(tabs).getText());
    }
  }

  @Test
  public void theGuiStartsWithTheInstallationsFolderWhateverTheFlag() throws Exception {
    Fragpipe.headless = false;
    Fragpipe.toolsFolderPath = FLAG;

    for (Edition edition : Edition.values()) {
      assertEquals(edition.toString(), ToolsFolder.installation(), toolsFolder(configTab(edition)).getText());
    }
  }

  /** A headless run given the flag still searched the installation's folder, so its tool errors say to reinstall. */
  @Test
  public void aHeadlessRunGivenTheFlagAdvisesToReinstall() throws Exception {
    Fragpipe.headless = true;
    Fragpipe.toolsFolderPath = FLAG;
    for (Edition edition : Edition.values()) {
      final JTabbedPane tabs = configTab(edition);
      final String advice = ToolsFolder.reinstallAdvice(edition, ToolsFolder.installation());
      assertFalse(advice, advice.contains("--config-tools-folder"));

      assertEquals("MSFragger " + TabConfig.msfraggerMinVersion + " is required. " + advice, balloonOnToolsFolder(tabs,
          tab -> tab.on(new NoteConfigMsfragger(NOWHERE, "1.0", COMMERCIAL_LICENSE, NA, NA, NA, true, true, null))));
    }
  }

  /**
   * The run's own fragpipe.workflow still records the folder the run used, in every edition; the UI
   * cache leaves it out ({@link ToolsFolder#forUiCache}).
   */
  @Test
  public void theTabStillSavesTheFolderInEveryEdition() throws Exception {
    for (Edition edition : Edition.values()) {
      final JTabbedPane tabs = configTab(edition);
      assertEquals(edition.toString(), ToolsFolder.installation(), FragpipeCacheUtils.tabsSave(tabs).getProperty(ToolsFolder.KEY));
    }
  }

  /**
   * A missing, invalid or too old MSFragger, IonQuant or diaTracer shows in a balloon on the tools
   * folder, which ends with the installation's folder and "Reinstall" and the edition's title: there
   * is no other folder to pick and nothing to download.
   */
  @Test
  public void everyEditionEndsEachToolsErrorWithTheInstallationsFolderAndToReinstall() throws Exception {
    final Map<String, Consumer<TabConfig>> errors = new LinkedHashMap<>();
    errors.put("Not a MSFragger jar.",
        tab -> tab.on(new NoteConfigMsfragger(NOWHERE, NA, NA, NA, NA, NA, false, false, new ValidationException("Not a MSFragger jar."))));
    errors.put("Not an IonQuant jar.",
        tab -> tab.on(new NoteConfigIonQuant(NOWHERE, NA, NA, NA, NA, NA, false, false, new ValidationException("Not an IonQuant jar."))));
    errors.put("Not an diaTracer jar.",
        tab -> tab.on(new NoteConfigDiaTracer(NOWHERE, NA, NA, NA, NA, NA, false, false, new ValidationException("Not an diaTracer jar."))));
    errors.put("MSFragger " + TabConfig.msfraggerMinVersion + " is required.",
        tab -> tab.on(new NoteConfigMsfragger(NOWHERE, "1.0", COMMERCIAL_LICENSE, NA, NA, NA, true, true, null)));
    errors.put("IonQuant " + TabConfig.ionquantMinVersion + " is required.",
        tab -> tab.on(new NoteConfigIonQuant(NOWHERE, "1.0", COMMERCIAL_LICENSE, NA, NA, NA, true, true, null)));
    errors.put("diaTracer " + TabConfig.diatracerMinVersion + " is required.",
        tab -> tab.on(new NoteConfigDiaTracer(NOWHERE, "1.0", COMMERCIAL_LICENSE, NA, NA, NA, true, true, null)));

    for (Edition edition : Edition.values()) {
      final JTabbedPane tabs = configTab(edition);
      for (Map.Entry<String, Consumer<TabConfig>> error : errors.entrySet()) {
        assertEquals(error.getKey() + " " + ToolsFolder.reinstallAdvice(edition, ToolsFolder.installation()),
            balloonOnToolsFolder(tabs, error.getValue()));
      }
    }
  }

  /**
   * MSFragger, IonQuant and diaTracer are looked for in their own folders under the installation's
   * tools/engines, and the error for a missing one names that folder and the file names it takes.
   */
  @Test
  public void aMissingEngineIsReportedWithTheFolderItIsLookedForIn() throws Exception {
    final TabConfig tab = (TabConfig) configTab(Edition.CURRENT).getComponentAt(0);
    final Path engines = Paths.get(ToolsFolder.installation(), "engines");

    settle(() -> tab.on(new MessageMsfraggerNewBin("")));
    assertEquals("No MSFragger was found in " + engines.resolve("msfragger")
            + ". Expected MSFragger-<version>.jar or MSFragger-Commercial-<version>.jar there.",
        NoteConfigMsfragger.ex.getMessage());

    settle(() -> tab.on(new MessageIonQuantNewBin("")));
    assertEquals("No IonQuant was found in " + engines.resolve("ionquant")
            + ". Expected IonQuant-<version>.jar or IonQuant-Commercial-<version>.jar there.",
        NoteConfigIonQuant.ex.getMessage());

    Assume.assumeTrue("diaTracer has no build for this platform", DiaTracer.isPlatformSupported());
    final String exe = OsUtils.isWindows() ? ".exe" : "";
    settle(() -> tab.on(new MessageDiaTracerNewBin("")));
    assertEquals("No diaTracer was found in " + engines.resolve("diatracer")
            + ". Expected diaTracer-<version>" + exe + " or diaTracer-Commercial-<version>" + exe + " there.",
        NoteConfigDiaTracer.ex.getMessage());
  }

  /** FragPipePlus refuses an academic MSFragger, IonQuant or diaTracer, and says to reinstall. */
  @Test
  public void plusEndsEachLicenseRefusalWithTheInstallationsFolderAndToReinstall() throws Exception {
    final JTabbedPane plus = configTab(Edition.FRAGPIPEPLUS);
    final Map<String, Consumer<TabConfig>> academic = new LinkedHashMap<>();
    academic.put("MSFragger", tab -> tab.on(new NoteConfigMsfragger(NOWHERE, "9.9", ACADEMIC_LICENSE, NA, NA, NA, true, false, null)));
    academic.put("IonQuant", tab -> tab.on(new NoteConfigIonQuant(NOWHERE, "9.9", ACADEMIC_LICENSE, NA, NA, NA, true, false, null)));
    academic.put("diaTracer", tab -> tab.on(new NoteConfigDiaTracer(NOWHERE, "9.9", ACADEMIC_LICENSE, NA, NA, NA, true, false, null)));

    for (Map.Entry<String, Consumer<TabConfig>> tool : academic.entrySet()) {
      assertEquals(Edition.FRAGPIPEPLUS.licenseRejection(tool.getKey(), ACADEMIC_LICENSE) + " "
              + ToolsFolder.reinstallAdvice(Edition.FRAGPIPEPLUS, ToolsFolder.installation()),
          balloonOnToolsFolder(plus, tool.getValue()));
    }
  }

  /** The tools folder is in the Engines section, with a tile for each engine, FragDIA, FragNovo and FragCast too. */
  @Test
  public void theEnginesSectionHasATileForEachEngine() throws Exception {
    final JTabbedPane tabs = configTab(Edition.CURRENT);
    Component c = toolsFolder(tabs);
    while (!(c instanceof ConfigSection)) {
      c = c.getParent();
    }
    final ConfigSection section = (ConfigSection) c;
    assertEquals("Engines", section.title().getText());

    final List<String> tiles = descendants(section).stream()
        .filter(t -> t instanceof EngineTile)
        .map(t -> ((EngineTile) t).engine.displayName)
        .collect(Collectors.toList());
    assertEquals(List.of("MSFragger", "diaTracer", "FragCast", "IonQuant", "FragDIA", "FragNovo"), tiles);
  }

  /** FragDIA, FragNovo and FragCast are looked for in the installation, and the error for a missing one names where. */
  @Test
  public void aMissingFragDiaFragNovoOrFragCastIsReportedWithWhereItIsLookedFor() throws Exception {
    Assume.assumeTrue("FragDIA, FragNovo and FragCast ship for Windows and Linux only", FragDia.isPlatformSupported());
    final TabConfig tab = (TabConfig) configTab(Edition.CURRENT).getComponentAt(0);

    settle(() -> tab.on(new MessageFragDiaNewBin("")));
    assertEquals("No FragDIA was found at " + installed(FragDia.BIN) + ".", NoteConfigFragDia.ex.getMessage());
    settle(() -> tab.on(new MessageFragNovoNewBin("")));
    assertEquals("No FragNovo was found at " + installed(FragNovoLocal.BIN) + ".", NoteConfigFragNovo.ex.getMessage());
    settle(() -> tab.on(new MessageFragCastNewBin("")));
    assertEquals("No FragCast was found at " + installed(FragCast.BIN) + ".", NoteConfigFragCast.ex.getMessage());
  }

  /**
   * An error of FragDIA, FragNovo or FragCast shows in a balloon on the tools folder, which ends as the
   * other tools' errors do, but does not stop a headless run.
   */
  @Test
  public void anEnginesErrorIsABalloonThatDoesNotStopAHeadlessRun() throws Exception {
    final Map<String, Consumer<TabConfig>> errors = new LinkedHashMap<>();
    errors.put("No FragDIA was found at /x.",
        tab -> tab.on(new NoteConfigFragDia(NOWHERE, new ValidationException("No FragDIA was found at /x."))));
    errors.put("Could not read the version from `fragnovo -V` (exit code 132). It printed: Illegal instruction",
        tab -> tab.on(new NoteConfigFragNovo(NOWHERE, new ValidationException(
            "Could not read the version from `fragnovo -V` (exit code 132). It printed: Illegal instruction"))));
    errors.put("FragCast path or version does not exist.",
        tab -> tab.on(new NoteConfigFragCast(NOWHERE, NA, NA, NA, NA, NA, false, null, null)));

    for (Edition edition : Edition.values()) {
      final JTabbedPane tabs = configTab(edition);
      for (Map.Entry<String, Consumer<TabConfig>> error : errors.entrySet()) {
        final MessageBalloon balloon = theBalloonOnToolsFolder(tabs, error.getValue());
        assertEquals(error.getKey() + " " + ToolsFolder.reinstallAdvice(edition, ToolsFolder.installation()), balloon.html);
        assertFalse(error.getKey(), balloon.exitHeadless);
      }
    }
  }

  /** FragPipePlus refuses an academic FragDIA, FragNovo or FragCast, and says to reinstall, without stopping a headless run. */
  @Test
  public void plusRefusesAnAcademicEngineWithoutStoppingAHeadlessRun() throws Exception {
    final JTabbedPane plus = configTab(Edition.FRAGPIPEPLUS);
    final Map<String, Consumer<TabConfig>> academic = new LinkedHashMap<>();
    academic.put("FragDIA", tab -> tab.on(new NoteConfigFragDia(NOWHERE, "0.2.0", ACADEMIC_LICENSE, NA, NA, NA, true, null, null)));
    academic.put("FragNovo", tab -> tab.on(new NoteConfigFragNovo(NOWHERE, "0.3.0", ACADEMIC_LICENSE, NA, NA, NA, true, null, null)));
    academic.put("FragCast", tab -> tab.on(new NoteConfigFragCast(NOWHERE, "0.2.0", ACADEMIC_LICENSE, NA, NA, NA, true, null, null)));

    for (Map.Entry<String, Consumer<TabConfig>> tool : academic.entrySet()) {
      final MessageBalloon balloon = theBalloonOnToolsFolder(plus, tool.getValue());
      assertEquals(Edition.FRAGPIPEPLUS.licenseRejection(tool.getKey(), ACADEMIC_LICENSE) + " "
          + ToolsFolder.reinstallAdvice(Edition.FRAGPIPEPLUS, ToolsFolder.installation()), balloon.html);
      assertFalse(tool.getKey(), balloon.exitHeadless);
    }
  }

  /**
   * Headless, an error or a refusal of FragDIA, FragNovo or FragCast is a warning in the log, and
   * FragPipe goes on; for MSFragger, IonQuant and diaTracer it would exit here.
   */
  @Test
  public void aHeadlessRunWarnsAboutAnEngineAndGoesOn() throws Exception {
    final TabConfig tab = (TabConfig) configTab(Edition.FRAGPIPEPLUS).getComponentAt(0);
    final ListAppender<ILoggingEvent> logged = new ListAppender<>();
    logged.start();
    final List<Logger> logs = List.of(logger(TabConfig.class), logger(LicenseCheck.class));
    logs.forEach(l -> l.addAppender(logged));
    try {
      Fragpipe.headless = true;
      settle(() -> tab.on(new NoteConfigFragDia(NOWHERE, new ValidationException("No FragDIA was found at /x."))));
      settle(() -> tab.on(new NoteConfigFragCast(NOWHERE, "0.2.0", ACADEMIC_LICENSE, NA, NA, NA, true, null, null)));
    } finally {
      Fragpipe.headless = false;
      logs.forEach(l -> l.detachAppender(logged));
    }

    final String advice = " " + ToolsFolder.reinstallAdvice(Edition.FRAGPIPEPLUS, ToolsFolder.installation());
    final List<String> warnings = logged.list.stream().filter(e -> e.getLevel() == Level.WARN)
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.toList());
    assertTrue(warnings.toString(), warnings.contains("ValidationException: No FragDIA was found at /x." + advice));
    assertTrue(warnings.toString(), warnings.contains("FragCast was not configured. "
        + Edition.FRAGPIPEPLUS.licenseRejection("FragCast", ACADEMIC_LICENSE) + advice));
    assertEquals(Collections.emptyList(), logged.list.stream().filter(e -> e.getLevel() == Level.ERROR)
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.toList()));
  }

  /** There is no FragDIA, FragNovo or FragCast for macOS: that is said on the tile, and is no error. */
  @Test
  public void anEngineWithoutABuildForThisOsIsNoError() throws Exception {
    final JTabbedPane tabs = configTab(Edition.CURRENT);
    final TabConfig tab = (TabConfig) tabs.getComponentAt(0);
    balloons.clear();
    settle(() -> tab.on(NoteConfigFragNovo.unsupportedPlatform()));
    assertTrue(balloons.toString(), balloons.stream().noneMatch(b -> b.html != null));
    final EngineTile tile = tab.tile(ConfigEngine.FRAGNOVO);
    assertEquals(EngineState.Kind.UNSUPPORTED, tile.state().kind);
    assertEquals("Windows and Linux only", tile.statusText());
  }

  @Subscribe
  public void on(MessageBalloon m) {
    balloons.add(m);
  }

  /** The text of the one balloon {@code note} shows on the tab's tools folder. */
  private String balloonOnToolsFolder(JTabbedPane tabs, Consumer<TabConfig> note) throws Exception {
    return theBalloonOnToolsFolder(tabs, note).html;
  }

  /** The one balloon {@code note} shows on the tab's tools folder. */
  private MessageBalloon theBalloonOnToolsFolder(JTabbedPane tabs, Consumer<TabConfig> note) throws Exception {
    final TabConfig tab = (TabConfig) tabs.getComponentAt(0);
    balloons.clear();
    settle(() -> note.accept(tab));
    final List<MessageBalloon> shown = balloons.stream()
        .filter(b -> b.parent == toolsFolder(tabs) && b.html != null)
        .collect(Collectors.toList());
    assertEquals(shown.toString(), 1, shown.size());
    assertNotNull(shown.get(0).html);
    return shown.get(0);
  }

  /** Where the installation holds {@code binary} for this computer. */
  private static Path installed(PlatformBinary binary) {
    return FragpipeLocations.get().path(binary.forThisPlatform()).toAbsolutePath().normalize();
  }

  private static Logger logger(Class<?> c) {
    return (Logger) org.slf4j.LoggerFactory.getLogger(c);
  }

  private static JTabbedPane configTab(Edition edition) throws Exception {
    return build(() -> {
      final JTabbedPane tabs = new JTabbedPane();
      tabs.addTab(TabConfig.TAB_NAME, new TabConfig(new TextConsole(), edition));
      return tabs;
    });
  }

  private static void load(JTabbedPane tabs, String folder) throws Exception {
    settle(() -> FragpipeCacheUtils.tabsLoad(Collections.singletonMap(ToolsFolder.KEY, folder), tabs));
  }

  private static JTextField toolsFolder(JTabbedPane tabs) {
    return (JTextField) find(tabs, ToolsFolder.KEY);
  }

  /** Whether the tools folder's row holds a Browse button. */
  private static boolean holdsBrowse(JTextField toolsFolder) {
    return descendants(toolsFolder.getParent()).stream()
        .anyMatch(c -> c instanceof AbstractButton && "Browse".equals(((AbstractButton) c).getText()));
  }
}
