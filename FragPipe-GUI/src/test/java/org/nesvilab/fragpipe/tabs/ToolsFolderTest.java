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

import java.io.File;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.Collections;
import java.util.Properties;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;

/**
 * Which folder MSFragger, IonQuant and diaTracer are looked up in, decided for both editions
 * whichever one {@link Edition#CURRENT} selects. Both take the tools folder in the installation,
 * whatever a workflow or the UI cache names, and a headless run ignores --config-tools-folder with
 * a warning. The tools come with the installation, so the advice on a tool error is to reinstall.
 */
public class ToolsFolderTest {

  private static final String INSTALLATION = folder("FragPipe", "tools");
  private static final String LOADED = folder("elsewhere", "tools");
  private static final String FLAG = folder("given", "tools");

  @Test
  public void everyEditionShowsTheInstallationsFolderInTheGui() {
    for (Edition edition : Edition.values()) {
      assertChoice(ToolsFolder.choose(edition, false, null, null, INSTALLATION), INSTALLATION, false, false);
      assertChoice(ToolsFolder.choose(edition, false, null, LOADED, INSTALLATION), INSTALLATION, true, false);
      // the GUI never had the flag, so there is nothing to warn about
      assertChoice(ToolsFolder.choose(edition, false, FLAG, null, INSTALLATION), INSTALLATION, false, false);
    }
  }

  @Test
  public void everyEditionIgnoresTheLoadedFolderInAHeadlessRun() {
    for (Edition edition : Edition.values()) {
      assertChoice(ToolsFolder.choose(edition, true, null, LOADED, INSTALLATION), INSTALLATION, true, false);
      assertChoice(ToolsFolder.choose(edition, true, null, null, INSTALLATION), INSTALLATION, false, false);
    }
  }

  /** The flag no longer picks the folder, not even one that names the installation's: it does nothing. */
  @Test
  public void everyEditionIgnoresTheFlagInAHeadlessRun() {
    for (Edition edition : Edition.values()) {
      assertChoice(ToolsFolder.choose(edition, true, FLAG, null, INSTALLATION), INSTALLATION, false, true);
      assertChoice(ToolsFolder.choose(edition, true, FLAG, LOADED, INSTALLATION), INSTALLATION, true, true);
      assertChoice(ToolsFolder.choose(edition, true, INSTALLATION, null, INSTALLATION), INSTALLATION, false, true);
    }
  }

  /** Only a loaded folder other than the one used is worth a line: the same path spelled another way is not. */
  @Test
  public void aLoadedFolderIsComparedAsANormalizedPath() {
    final String sameAsInstallation = INSTALLATION + File.separator + "." + File.separator;
    for (Edition edition : Edition.values()) {
      assertChoice(ToolsFolder.choose(edition, true, null, sameAsInstallation, INSTALLATION), INSTALLATION, false, false);
      assertChoice(ToolsFolder.choose(edition, true, null, "  " + INSTALLATION + "  ", INSTALLATION), INSTALLATION, false, false);
    }
  }

  @Test
  public void nothingIsSaidAboutABlankLoadedFolder() {
    for (Edition edition : Edition.values()) {
      assertChoice(ToolsFolder.choose(edition, false, null, "", INSTALLATION), INSTALLATION, false, false);
      assertChoice(ToolsFolder.choose(edition, true, null, " ", INSTALLATION), INSTALLATION, false, false);
    }
  }

  @Test
  public void aHeadlessRunWarnsAboutTheFlagAndNotesTheIgnoredFolderInOneLineEach() {
    for (Edition edition : Edition.values()) {
      final String title = edition.programTitle();
      assertEquals(Arrays.asList(
              "WARNING: " + title + " ignores --config-tools-folder " + FLAG
                  + "; it always uses the tools folder in its installation, " + INSTALLATION + ".",
              title + " ignores the tools folder " + LOADED + " that the workflow or the UI cache names, and uses " + INSTALLATION + "."),
          ToolsFolder.choose(edition, true, FLAG, LOADED, INSTALLATION).notes());
      assertEquals(Collections.singletonList(
              title + " ignores the tools folder " + LOADED + " that the workflow or the UI cache names, and uses " + INSTALLATION + "."),
          ToolsFolder.choose(edition, true, null, LOADED, INSTALLATION).notes());
    }
  }

  /**
   * No edition saves the folder, which no load would take: every installation of the same version
   * shares the UI cache, and would read another installation's folder from it.
   */
  @Test
  public void noEditionSavesTheFolderInTheUiCache() {
    for (Edition edition : Edition.values()) {
      final Properties tabs = tabsWithToolsFolder();
      final Properties cached = ToolsFolder.forUiCache(edition, tabs);

      assertFalse(edition.toString(), cached.containsKey(ToolsFolder.KEY));
      assertEquals("the other keys are saved", "8", cached.getProperty("workflow.threads"));
      assertEquals("the tabs' own properties are left alone", LOADED, tabs.getProperty(ToolsFolder.KEY));
    }
  }

  @Test
  public void everyEditionNotesEachBatchJobWhoseColumnNamedAnotherFolder() {
    for (Edition edition : Edition.values()) {
      assertEquals(edition.programTitle() + " ignores the tools folder " + LOADED + " of job exp1, and uses the one in its installation, "
              + INSTALLATION + ".",
          ToolsFolder.ignoredJobFolderNote(edition, "exp1", " " + LOADED + " ", INSTALLATION));
      assertEquals("", ToolsFolder.ignoredJobFolderNote(edition, "exp1", "", INSTALLATION));
      assertEquals("", ToolsFolder.ignoredJobFolderNote(edition, "exp1", INSTALLATION + File.separator, INSTALLATION));
    }
  }

  /**
   * The tools come with the installation, and nothing downloads them: a missing, invalid, too old or
   * refused MSFragger, IonQuant or diaTracer is fixed by reinstalling, in every edition.
   */
  @Test
  public void everyEditionSaysWhereItsToolsAreAndToReinstall() {
    for (Edition edition : Edition.values()) {
      final String title = edition.programTitle();
      final String advice = "The tools folder of this " + title + " installation is " + INSTALLATION + ". Reinstall " + title + ".";
      assertEquals(advice, ToolsFolder.reinstallAdvice(edition, INSTALLATION));
      assertEquals("MSFragger 4.4 is required. " + advice,
          ToolsFolder.withReinstallAdvice(edition, "MSFragger 4.4 is required.", INSTALLATION));
    }
  }

  /** The checks a run makes on the libraries that come with MSFragger advise as the current edition does. */
  @Test
  public void theRunsLibraryChecksAdviseAsTheCurrentEditionDoes() {
    final String advice = ToolsFolder.reinstallAdvice(Edition.CURRENT, ToolsFolder.installation());
    assertEquals(advice, ToolsFolder.reinstallAdvice());
    assertEquals("No ext/thermo. " + advice, ToolsFolder.withReinstallAdvice("No ext/thermo."));
    assertFalse(advice, advice.contains("Update"));
  }

  /**
   * An older FragPipe may have saved a folder that is no path at all into the UI cache. It is
   * ignored like any other folder, and the rest of the cache still loads.
   */
  @Test
  public void aLoadedFolderThatIsNoPathIsIgnored() {
    final String noPath = "bad\u0000path";
    for (Edition edition : Edition.values()) {
      assertChoice(ToolsFolder.choose(edition, false, null, noPath, INSTALLATION), INSTALLATION, true, false);
      assertEquals(edition.programTitle() + " ignores the tools folder " + noPath + " of job exp1, and uses the one in its installation, "
              + INSTALLATION + ".",
          ToolsFolder.ignoredJobFolderNote(edition, "exp1", noPath, INSTALLATION));
    }
  }

  /** A headless run loads the UI cache, then the workflow, so the workflow's folder wins. */
  @Test
  public void aHeadlessRunLoadsTheWorkflowsFolderElseTheCachedOne() {
    final Properties workflow = new Properties();
    final Properties cache = new Properties();
    assertNull(ToolsFolder.loaded(workflow, cache));
    assertNull(ToolsFolder.loaded(workflow, null));

    cache.setProperty(ToolsFolder.KEY, FLAG);
    assertEquals(FLAG, ToolsFolder.loaded(workflow, cache));

    workflow.setProperty(ToolsFolder.KEY, LOADED);
    assertEquals(LOADED, ToolsFolder.loaded(workflow, cache));
    assertEquals(LOADED, ToolsFolder.loaded(workflow, null));
  }

  /** The Config tab names its field so that a workflow and the UI cache save it under {@link ToolsFolder#KEY}. */
  @Test
  public void theKeyIsTheConfigTabsFieldName() {
    assertEquals(TabConfig.TAB_PREFIX + ToolsFolder.FIELD_NAME, ToolsFolder.KEY);
    assertEquals("fragpipe-config.tools-folder", ToolsFolder.KEY);
  }

  private static Properties tabsWithToolsFolder() {
    final Properties tabs = new Properties();
    tabs.setProperty(ToolsFolder.KEY, LOADED);
    tabs.setProperty("workflow.threads", "8");
    return tabs;
  }

  private static void assertChoice(ToolsFolder choice, String folder, boolean loadedIgnored, boolean flagIgnored) {
    assertEquals("folder", folder, choice.folder);
    assertEquals("loaded folder ignored", loadedIgnored, choice.loadedIgnored);
    assertEquals("flag ignored", flagIgnored, choice.flagIgnored);
    if (!loadedIgnored && !flagIgnored) {
      assertTrue(choice.notes().toString(), choice.notes().isEmpty());
    } else {
      assertFalse(choice.notes().isEmpty());
    }
  }

  private static String folder(String... names) {
    return Paths.get("", names).toAbsolutePath().normalize().toString();
  }
}
