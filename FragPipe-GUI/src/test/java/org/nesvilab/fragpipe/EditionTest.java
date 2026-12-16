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
import static org.nesvilab.fragpipe.Edition.ACADEMIC_LICENSE;
import static org.nesvilab.fragpipe.Edition.COMMERCIAL_LICENSE;
import static org.nesvilab.fragpipe.Edition.NO_LICENSE;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Paths;
import org.junit.Test;
import org.nesvilab.fragpipe.build.ProgramEdition;

/**
 * Covers every edition regardless of which one {@link Edition#CURRENT} selects, so a FragPipePlus
 * build runs the same assertions as a FragPipe build.
 */
public class EditionTest {

  @Test
  public void fragpipeCapabilities() {
    assertEquals("FragPipe", Edition.FRAGPIPE.programTitle());
    assertTrue(Edition.FRAGPIPE.allowsRemoteServices());
    assertTrue(Edition.FRAGPIPE.locksToolsFolder());
  }

  @Test
  public void plusCapabilities() {
    assertEquals("FragPipePlus", Edition.FRAGPIPEPLUS.programTitle());
    assertFalse(Edition.FRAGPIPEPLUS.allowsRemoteServices());
    assertTrue(Edition.FRAGPIPEPLUS.locksToolsFolder());
  }

  /**
   * The words MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast report their license in,
   * as their version probes record it and licenseRejection shows it. Pinned here once; every other test names them by
   * their constants.
   */
  @Test
  public void licenseConstantsAreTheWordsTheToolsReport() {
    assertEquals("N/A", NO_LICENSE);
    assertEquals("Academic", ACADEMIC_LICENSE);
    assertEquals("Commercial", COMMERCIAL_LICENSE);
  }

  @Test
  public void fragpipeAcceptsAnyLicense() {
    assertTrue(Edition.FRAGPIPE.acceptsLicense(COMMERCIAL_LICENSE));
    assertTrue(Edition.FRAGPIPE.acceptsLicense(ACADEMIC_LICENSE));
    assertTrue(Edition.FRAGPIPE.acceptsLicense(NO_LICENSE));
    assertTrue(Edition.FRAGPIPE.acceptsLicense(null));
  }

  @Test
  public void plusAcceptsOnlyCommercialLicense() {
    assertTrue(Edition.FRAGPIPEPLUS.acceptsLicense(COMMERCIAL_LICENSE));
    assertFalse(Edition.FRAGPIPEPLUS.acceptsLicense(ACADEMIC_LICENSE));
    assertFalse(Edition.FRAGPIPEPLUS.acceptsLicense(NO_LICENSE));
    assertFalse(Edition.FRAGPIPEPLUS.acceptsLicense(null));
  }

  @Test
  public void fragpipeKeepsRemoteOptionsAndSettingsAsGiven() {
    assertEquals("server.key", Edition.FRAGPIPE.onlyWithRemoteServices("server.key"));
    assertEquals("", Edition.FRAGPIPE.onlyWithRemoteServices(""));
    assertTrue(Edition.FRAGPIPE.forcedWithoutRemoteServices(true));
    assertFalse(Edition.FRAGPIPE.forcedWithoutRemoteServices(false));
  }

  @Test
  public void plusDropsRemoteOptionsAndSettingsAndForcesTheLocalAlternative() {
    // a credential a workflow or the UI cache loads is dropped;
    // Local execution is on whatever was selected
    assertEquals("", Edition.FRAGPIPEPLUS.onlyWithRemoteServices("server.key"));
    assertEquals("", Edition.FRAGPIPEPLUS.onlyWithRemoteServices(""));
    assertTrue(Edition.FRAGPIPEPLUS.forcedWithoutRemoteServices(true));
    assertTrue(Edition.FRAGPIPEPLUS.forcedWithoutRemoteServices(false));
  }

  @Test
  public void fragpipeHasNoLicenseRejection() {
    assertEquals("", Edition.FRAGPIPE.licenseRejection("MSFragger", ACADEMIC_LICENSE));
    assertEquals("", Edition.FRAGPIPE.licenseRejection("MSFragger", NO_LICENSE));
    assertEquals("", Edition.FRAGPIPE.licenseRejection("MSFragger", null));
  }

  @Test
  public void plusSaysWhyItRejectsALicense() {
    assertEquals("", Edition.FRAGPIPEPLUS.licenseRejection("MSFragger", COMMERCIAL_LICENSE));
    assertEquals("FragPipePlus requires a Commercial MSFragger license; this MSFragger reports the Academic license.",
        Edition.FRAGPIPEPLUS.licenseRejection("MSFragger", ACADEMIC_LICENSE));
    assertEquals("FragPipePlus requires a Commercial IonQuant license; this IonQuant reports no license.",
        Edition.FRAGPIPEPLUS.licenseRejection("IonQuant", NO_LICENSE));
    assertEquals("FragPipePlus requires a Commercial diaTracer license; this diaTracer reports no license.",
        Edition.FRAGPIPEPLUS.licenseRejection("diaTracer", null));
  }

  @Test
  public void programTitleFollowsCurrentEdition() {
    assertEquals(Edition.CURRENT.programTitle(), Version.PROGRAM_TITLE);
  }

  /**
   * build.gradle reads Edition.java with ProgramEdition (in buildSrc): the constant {@code CURRENT}
   * selects, the title it names the application after, and whether that edition requires a
   * commercial license, which makes the packages carry the commercial MSFragger, IonQuant,
   * diaTracer, FragDIA, FragNovo and FragCast. Read with the same class for each constant
   * {@code CURRENT} could select, Edition.java must give the runtime's title and license
   * requirement, so the build cannot name the application after a literal the program does not
   * use, or package engines the program refuses.
   */
  @Test
  public void buildScriptReadsEachEditionAsTheProgramRunsIt() throws IOException {
    final String file = "src/main/java/org/nesvilab/fragpipe/Edition.java";
    final String source = read(file);
    assertEquals(Edition.CURRENT.name(), ProgramEdition.parse(source, file).constant());

    for (Edition edition : Edition.values()) {
      final String selecting = source.replaceFirst(
          "(static\\s+final\\s+Edition\\s+CURRENT\\s*=)[^;]*;", "$1 " + edition.name() + ";");
      final ProgramEdition read = ProgramEdition.parse(selecting, file);
      assertEquals(edition.name(), read.constant());
      assertEquals(edition.programTitle(), read.title());
      assertEquals(edition.name(), !edition.acceptsLicense(ACADEMIC_LICENSE), read.requiresCommercialLicense());
    }
  }

  private static String read(String path) throws IOException {
    return new String(Files.readAllBytes(Paths.get(path)), StandardCharsets.UTF_8);
  }
}
