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
import static org.nesvilab.fragpipe.Edition.ACADEMIC_LICENSE;
import static org.nesvilab.fragpipe.Edition.COMMERCIAL_LICENSE;
import static org.nesvilab.utils.swing.PanelTestSupport.build;
import static org.nesvilab.utils.swing.PanelTestSupport.descendants;
import static org.nesvilab.utils.swing.PanelTestSupport.settle;

import java.awt.Component;
import java.awt.GraphicsEnvironment;
import java.nio.file.Files;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.stream.Collectors;
import javax.swing.AbstractButton;
import javax.swing.JLabel;
import org.greenrobot.eventbus.Subscribe;
import org.jsoup.Jsoup;
import org.junit.After;
import org.junit.Assume;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Rule;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.NetworkFlags;
import org.nesvilab.fragpipe.Version;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessageBalloon;
import org.nesvilab.fragpipe.messages.NoteConfigDiaTracer;
import org.nesvilab.fragpipe.messages.NoteConfigFragCast;
import org.nesvilab.fragpipe.messages.NoteConfigFragDia;
import org.nesvilab.fragpipe.messages.NoteConfigFragNovo;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.messages.NoteConfigMsfragger;
import org.nesvilab.fragpipe.messages.NoteConfigStatics;
import org.nesvilab.fragpipe.messages.NoteFragpipeUpdate;
import org.nesvilab.utils.swing.HtmlStyledJEditorPane;
import org.nesvilab.utils.swing.TextConsole;

/**
 * The Config tab's page around the engines, in each edition: the header with the edition's name and version and the
 * Credits button, the count of usable engines in the Engines section's title row, the FragPipe update under the
 * version, the System information and cache section that is always open, the links to the help and the docs, and
 * About FragPipe. What the old page had and this one does not: the About button, the line on the tabs at the top, and
 * a link to how to cite FragPipe.
 */
public class TabConfigPageTest {

  private static final String NA = Edition.NO_LICENSE;

  @Rule
  public final NoteConfigStatics noteConfigStatics = new NoteConfigStatics();

  private final List<MessageBalloon> balloons = new CopyOnWriteArrayList<>();
  private boolean networkWasEnabled;

  @BeforeClass
  public static void requireDisplay() {
    Assume.assumeFalse("no display available, skipping Swing test", GraphicsEnvironment.isHeadless());
  }

  @Before
  public void setUp() {
    networkWasEnabled = NetworkFlags.ENABLE_NETWORK;
    NetworkFlags.ENABLE_NETWORK = false;
    Bus.register(this);
  }

  @After
  public void tearDown() {
    Bus.unregister(this);
    NetworkFlags.ENABLE_NETWORK = networkWasEnabled;
  }

  @Subscribe
  public void on(MessageBalloon m) {
    balloons.add(m);
  }

  @Test
  public void theHeaderNamesTheEditionAndItsVersionAndHasCreditsButNoAbout() throws Exception {
    for (Edition edition : Edition.values()) {
      final TabConfig tab = configTab(edition);
      final List<String> labels = texts(tab);
      assertTrue(edition + " " + labels, labels.contains("Configuration"));
      assertEquals(edition.programTitle() + " v" + Version.version(false), TabConfig.versionLine(edition));
      assertTrue(edition + " " + labels, labels.contains(TabConfig.versionLine(edition)));
      assertEquals(edition.toString(), List.of("Credits"), buttons(tab, "Credits"));
      assertEquals(edition.toString(), List.of(), buttons(tab, "About"));
    }
  }

  /** The old page's lines are gone, and nothing on the page says how to cite FragPipe. */
  @Test
  public void theOldLinesAndTheCitationLinkAreGone() throws Exception {
    for (Edition edition : Edition.values()) {
      final String all = String.join("\n", texts(configTab(edition)));
      assertFalse(edition.toString(), all.contains("Tabs at the top"));
      assertFalse(edition.toString(), all.contains("Main tools configuration"));
      assertFalse(edition.toString(), all.contains("More info and docs"));
      assertFalse(edition.toString(), all.toLowerCase().contains("how to cite"));
    }
  }

  /** The count follows the engines as their notes come in, and names their license. */
  @Test
  public void theEnginesTitleRowCountsTheUsableEngines() throws Exception {
    final TabConfig tab = configTab(Edition.FRAGPIPE);
    assertEquals("before any engine is checked", "0 of 6 detected", tab.enginesSummaryText());

    settle(() -> {
      tab.on(new NoteConfigMsfragger("/m.jar", "4.5-rc27", ACADEMIC_LICENSE, NA, NA, NA, true, false, null));
      tab.on(new NoteConfigIonQuant("/i.jar", "1.16.5", ACADEMIC_LICENSE, NA, NA, NA, true, false, null));
      tab.on(new NoteConfigDiaTracer("/d.exe", "3.1.3", ACADEMIC_LICENSE, NA, NA, NA, true, false, null));
      tab.on(new NoteConfigFragDia("/fd.exe", "0.9.2", ACADEMIC_LICENSE, NA, NA, NA, true, null, null));
      tab.on(new NoteConfigFragNovo("/fn.exe", "0.8.0", ACADEMIC_LICENSE, NA, NA, NA, true, null, null));
      tab.on(new NoteConfigFragCast("/fc.exe", "0.8.0", ACADEMIC_LICENSE, NA, NA, NA, true, null, null));
    });
    assertEquals("6 detected · Academic license", tab.enginesSummaryText());

    settle(() -> tab.on(new NoteConfigIonQuant("/i.jar", "1.16.5", COMMERCIAL_LICENSE, "Acme", "full", "2027-01-01",
        true, false, null)));
    assertEquals("6 detected · Mixed licenses", tab.enginesSummaryText());
    assertEquals("Licensed to Acme · expires 2027-01-01", tab.tile(ConfigEngine.IONQUANT).state().licenseLine);
    assertTrue(tab.tile(ConfigEngine.IONQUANT).licenseLabel().isVisible());

    settle(() -> tab.on(NoteConfigFragNovo.unsupportedPlatform()));
    assertEquals("5 detected · Mixed licenses", tab.enginesSummaryText());

    settle(() -> tab.on(new NoteConfigMsfragger("", NA, NA, NA, NA, NA, false, false,
        EngineProblem.notFound("No MSFragger was found in /x."))));
    assertEquals("4 of 5 detected · Mixed licenses", tab.enginesSummaryText());
    assertEquals("Not found", tab.tile(ConfigEngine.MSFRAGGER).statusText());
  }

  /**
   * The academic license's link shows while an engine reports it and the installation holds its text; this test's
   * installation, the build folder, does not hold it.
   */
  @Test
  public void theAcademicLicenseLinkNeedsItsText() throws Exception {
    final TabConfig tab = configTab(Edition.FRAGPIPE);
    settle(() -> tab.on(new NoteConfigMsfragger("/m.jar", "4.5", ACADEMIC_LICENSE, NA, NA, NA, true, false, null)));
    assertEquals(Files.isRegularFile(TabConfig.academicLicenseFile()), tab.showsAcademicLicenseLink());
    assertTrue(TabConfig.academicLicenseFile().endsWith(
        java.nio.file.Paths.get("license-texts", "LicenseRef-MSFragger-Suite-Academic.txt")));
  }

  /** A FragPipe update shows under the version, with its download link, and no balloon. */
  @Test
  public void anUpdateShowsUnderTheVersion() throws Exception {
    final TabConfig tab = configTab(Edition.FRAGPIPE);
    balloons.clear();
    settle(() -> tab.on(new NoteFragpipeUpdate("99.0", "https://example.org/get", "Workshop on <b>Monday</b>.")));
    final List<String> labels = texts(tab);
    assertTrue(labels.toString(), labels.contains("Update available: v99.0"));
    final LinkLabel download = (LinkLabel) descendants(tab).stream()
        .filter(c -> c instanceof LinkLabel && "Download".equals(((LinkLabel) c).linkText())).findFirst().orElseThrow();
    assertTrue(download.isVisible());
    assertEquals("https://example.org/get", download.getToolTipText());
    assertTrue(descendants(tab).stream().anyMatch(c -> c instanceof HtmlStyledJEditorPane && c.isVisible()
        && ((HtmlStyledJEditorPane) c).getTextLessHtml().contains("Workshop on Monday.")));
    assertTrue("no balloon: " + balloons, balloons.stream().noneMatch(b -> b.parent != null));
  }

  /** The System information and cache section does not fold: what it holds always shows, under a title like the others'. */
  @Test
  public void theSystemSectionAlwaysShowsItsContent() throws Exception {
    final TabConfig tab = configTab(Edition.FRAGPIPE);
    final ConfigSection system = section(tab, "System information and cache");
    assertTrue(system.body().isVisible());
    assertNull("no arrow before the title", system.title().getIcon());
    assertEquals(section(tab, "Supporting tools").title().getFont(), system.title().getFont());
    final List<String> buttons = descendants(system.body()).stream().filter(c -> c instanceof AbstractButton)
        .map(c -> ((AbstractButton) c).getText()).collect(Collectors.toList());
    assertEquals(List.of("Open cache location", "Clear cache and close"), buttons);
    assertTrue(descendants(system.body()).stream().anyMatch(c -> c instanceof JLabel && c.isVisible()
        && ((JLabel) c).getText().contains(Edition.FRAGPIPE.programTitle() + ": v" + Version.version(false))));
  }

  /** The links under the sections, and About's: what each says and where it goes. */
  @Test
  public void theHelpAndAboutLinks() throws Exception {
    for (Edition edition : Edition.values()) {
      final TabConfig tab = configTab(edition);
      final Map<String, LinkLabel> links = descendants(tab).stream().filter(c -> c instanceof LinkLabel)
          .map(c -> (LinkLabel) c).collect(Collectors.toMap(LinkLabel::linkText, l -> l, (a, b) -> a));
      assertEquals(TabConfig.URL_SETUP_TUTORIAL, links.get("Configuration help").url);
      assertEquals(TabConfig.URL_ALL_DOCS, links.get("All tool documentation").url);
      assertEquals("https://github.com/Nesvilab/FragPipe/issues", links.get("Community support").url);
      assertTrue(links.containsKey("Academic license"));
      assertFalse(edition.toString(), links.keySet().stream().anyMatch(t -> t.toLowerCase().contains("cite")));

      final List<String> labels = texts(tab);
      assertTrue(edition + " " + labels, labels.contains("About " + edition.programTitle()));
      final String about = TabConfig.aboutText(edition);
      assertTrue(about, about.startsWith(edition.programTitle() + " is a platform for mass spectrometry–based "
          + "proteomics developed by the Nesvizhskii lab at the University of Michigan.\n"));
      assertTrue(about, about.endsWith("It brings peptide identification, quantification, and visualization together in "
          + "workflows for DDA and DIA data."));
    }
  }

  private static TabConfig configTab(Edition edition) throws Exception {
    return build(() -> new TabConfig(new TextConsole(), edition));
  }

  private static ConfigSection section(TabConfig tab, String title) {
    return descendants(tab).stream()
        .filter(c -> c instanceof ConfigSection && title.equals(((ConfigSection) c).title().getText()))
        .map(c -> (ConfigSection) c).findFirst().orElseThrow(() -> new AssertionError("no section " + title));
  }

  /** The text of every label on the page, without markup. */
  private static List<String> texts(TabConfig tab) {
    return descendants(tab).stream().filter(c -> c instanceof JLabel && !(c instanceof LinkLabel))
        .map(c -> ((JLabel) c).getText()).filter(t -> t != null && !t.isEmpty())
        .map(t -> t.startsWith("<html") ? Jsoup.parse(t.replace("<br/>", "\n")).wholeText().strip() : t)
        .collect(Collectors.toList());
  }

  private static List<String> buttons(Component root, String text) {
    return descendants((java.awt.Container) root).stream()
        .filter(c -> c instanceof AbstractButton && text.equals(((AbstractButton) c).getText()))
        .map(c -> ((AbstractButton) c).getText()).collect(Collectors.toList());
  }
}
