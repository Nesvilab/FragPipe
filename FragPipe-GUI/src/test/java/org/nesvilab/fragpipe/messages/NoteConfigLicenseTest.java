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

package org.nesvilab.fragpipe.messages;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.Edition.ACADEMIC_LICENSE;
import static org.nesvilab.fragpipe.Edition.COMMERCIAL_LICENSE;

import org.junit.Rule;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;

/**
 * The notes of MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast must apply
 * {@link Edition#acceptsLicense} for the current edition on top of their other checks. The rule
 * itself is covered for every edition in {@code EditionTest}; these assertions hold in whichever
 * edition is built. Each note also hands the Config tab what its tool reported, for the engine's tile
 * ({@code EngineStateTest}) and the license balloon ({@code LicenseCheckTest}). The notes of FragDIA, FragNovo and FragCast also say why their tool
 * cannot be used, for its greyed-out controls and a refused run.
 */
public class NoteConfigLicenseTest {

  private static final String PATH = "/tools/tool.jar";
  private static final String VERSION = "1.0.0";
  private static final String NA = "N/A";

  @Rule
  public final NoteConfigStatics statics = new NoteConfigStatics();

  @Test
  public void msfraggerAppliesEditionLicenseRule() {
    assertTrue(new NoteConfigMsfragger(PATH, VERSION, COMMERCIAL_LICENSE, NA, NA, NA, true, false, null).isValid());
    assertEquals(Edition.CURRENT.acceptsLicense(ACADEMIC_LICENSE),
        new NoteConfigMsfragger(PATH, VERSION, ACADEMIC_LICENSE, NA, NA, NA, true, false, null).isValid());
  }

  @Test
  public void ionQuantAppliesEditionLicenseRule() {
    assertTrue(new NoteConfigIonQuant(PATH, VERSION, COMMERCIAL_LICENSE, NA, NA, NA, true, false, null).isValid());
    assertEquals(Edition.CURRENT.acceptsLicense(ACADEMIC_LICENSE),
        new NoteConfigIonQuant(PATH, VERSION, ACADEMIC_LICENSE, NA, NA, NA, true, false, null).isValid());
  }

  @Test
  public void diaTracerAppliesEditionLicenseRule() {
    assertTrue(new NoteConfigDiaTracer(PATH, VERSION, COMMERCIAL_LICENSE, NA, NA, NA, true, false, null).isValid());
    assertEquals(Edition.CURRENT.acceptsLicense(ACADEMIC_LICENSE),
        new NoteConfigDiaTracer(PATH, VERSION, ACADEMIC_LICENSE, NA, NA, NA, true, false, null).isValid());
  }

  @Test
  public void eachNoteHandsTheConfigTabItsToolAndWhatTheToolReported() {
    assertVersionInfo("MSFragger",
        new NoteConfigMsfragger(PATH, VERSION, COMMERCIAL_LICENSE, "Acme", "full", "2027-01-01", false, false, null).versionInfo());
    assertVersionInfo("IonQuant",
        new NoteConfigIonQuant(PATH, VERSION, COMMERCIAL_LICENSE, "Acme", "full", "2027-01-01", false, false, null).versionInfo());
    assertVersionInfo("diaTracer",
        new NoteConfigDiaTracer(PATH, VERSION, COMMERCIAL_LICENSE, "Acme", "full", "2027-01-01", false, false, null).versionInfo());
  }

  @Test
  public void fragDiaFragNovoAndFragCastApplyEditionLicenseRule() {
    assertTrue(new NoteConfigFragDia(PATH, VERSION, COMMERCIAL_LICENSE, NA, NA, NA, true, null, null).isValid());
    assertTrue(new NoteConfigFragNovo(PATH, VERSION, COMMERCIAL_LICENSE, NA, NA, NA, true, null, null).isValid());
    assertTrue(new NoteConfigFragCast(PATH, VERSION, COMMERCIAL_LICENSE, NA, NA, NA, true, null, null).isValid());

    final boolean academic = Edition.CURRENT.acceptsLicense(ACADEMIC_LICENSE);
    assertEquals(academic, new NoteConfigFragDia(PATH, VERSION, ACADEMIC_LICENSE, NA, NA, NA, true, null, null).isValid());
    assertEquals(academic ? null : Edition.CURRENT.licenseRejection("FragDIA", ACADEMIC_LICENSE),
        new NoteConfigFragDia(PATH, VERSION, ACADEMIC_LICENSE, NA, NA, NA, true, null, null).problem());
    assertEquals(academic, new NoteConfigFragNovo(PATH, VERSION, ACADEMIC_LICENSE, NA, NA, NA, true, null, null).isValid());
    assertEquals(academic, new NoteConfigFragCast(PATH, VERSION, ACADEMIC_LICENSE, NA, NA, NA, true, null, null).isValid());
  }

  /** A commercial build that refuses its license cannot be used in either edition, and says why. */
  @Test
  public void anEngineRefusingItsOwnLicenseIsNotUsableAndSaysWhy() {
    final NoteConfigFragDia fragDia = new NoteConfigFragDia(PATH, VERSION, COMMERCIAL_LICENSE, NA, NA, NA, false,
        "No license file found.", null);
    assertFalse(fragDia.isValid());
    assertEquals("The FragDIA license is not valid: No license file found.", fragDia.problem());

    final NoteConfigFragCast fragCast = new NoteConfigFragCast(PATH, VERSION, COMMERCIAL_LICENSE, "Acme", "Commercial",
        "2020-01-01", false, "The license (/f/license.dat) has expired. Customer: Acme.", null);
    assertFalse(fragCast.isValid());
    assertEquals("The FragCast license is not valid: The license (/f/license.dat) has expired. Customer: Acme.",
        fragCast.problem());

    assertEquals("The FragNovo license is not valid.",
        new NoteConfigFragNovo(PATH, VERSION, COMMERCIAL_LICENSE, NA, NA, NA, false, null, null).problem());
  }

  @Test
  public void anEngineThatCouldNotBeProbedSaysWhy() {
    final NoteConfigFragNovo note = new NoteConfigFragNovo(PATH, new ValidationException("No FragNovo was found at /x."));
    assertFalse(note.isValid());
    assertEquals("No FragNovo was found at /x.", note.problem());
    assertEquals(NA, NoteConfigFragNovo.version);

    final NoteConfigFragDia noVersion = new NoteConfigFragDia(PATH, NA, NA, NA, NA, NA, true, null, null);
    assertFalse(noVersion.isValid());
    assertEquals("FragDIA path or version does not exist.", noVersion.problem());
  }

  /** There is no build for macOS: the installation is not broken, so it is no configuration error. */
  @Test
  public void anEngineWithoutABuildForThisOsIsNotUsableWithoutAnError() {
    final NoteConfigFragCast note = NoteConfigFragCast.unsupportedPlatform();
    assertFalse(note.isValid());
    assertTrue(NoteConfigFragCast.isUnsupportedPlatform);
    assertNull(NoteConfigFragCast.ex);
    assertEquals("FragCast is available for Windows and Linux only.", note.problem());

    new NoteConfigFragCast(PATH, VERSION, COMMERCIAL_LICENSE, NA, NA, NA, true, null, null);
    assertFalse("a later note clears the flag", NoteConfigFragCast.isUnsupportedPlatform);
  }

  @Test
  public void anEngineNoteTakesWhatTheProbeReported() {
    final Version probed = new Version(true, "0.2.0", COMMERCIAL_LICENSE, "Acme", "Commercial", "2099-12-31", true,
        "The license (/f/license.dat) is valid.");
    new NoteConfigFragDia(PATH, probed);
    assertEquals(PATH, NoteConfigFragDia.path);
    assertEquals("0.2.0", NoteConfigFragDia.version);
    assertEquals("Acme", NoteConfigFragDia.customer);
    assertEquals("2099-12-31", NoteConfigFragDia.expiryDate);
    assertEquals("The license (/f/license.dat) is valid.", NoteConfigFragDia.licenseMessage);
    assertNull(NoteConfigFragDia.ex);
  }

  @Test
  public void eachEngineNoteHandsTheConfigTabItsToolAndWhatTheToolReported() {
    assertVersionInfo("FragDIA",
        new NoteConfigFragDia(PATH, VERSION, COMMERCIAL_LICENSE, "Acme", "full", "2027-01-01", false, null, null).versionInfo());
    assertVersionInfo("FragNovo",
        new NoteConfigFragNovo(PATH, VERSION, COMMERCIAL_LICENSE, "Acme", "full", "2027-01-01", false, null, null).versionInfo());
    assertVersionInfo("FragCast",
        new NoteConfigFragCast(PATH, VERSION, COMMERCIAL_LICENSE, "Acme", "full", "2027-01-01", false, null, null).versionInfo());
  }

  /** The shared reason, in both editions: FragPipePlus refuses an academic build, FragPipe does not. */
  @Test
  public void theReasonAnEngineCannotBeUsedFollowsTheEdition() {
    assertNull(EngineNotes.problem(Edition.FRAGPIPE, "FragDIA", false, null, PATH, VERSION, ACADEMIC_LICENSE, true, null));
    assertEquals(Edition.FRAGPIPEPLUS.licenseRejection("FragDIA", ACADEMIC_LICENSE),
        EngineNotes.problem(Edition.FRAGPIPEPLUS, "FragDIA", false, null, PATH, VERSION, ACADEMIC_LICENSE, true, null));
    assertNull(EngineNotes.problem(Edition.FRAGPIPEPLUS, "FragDIA", false, null, PATH, VERSION, COMMERCIAL_LICENSE, true, null));
    assertEquals("FragPipePlus requires a Commercial FragNovo license; this FragNovo reports the Academic license.",
        EngineNotes.problem(Edition.FRAGPIPEPLUS, "FragNovo", false, null, PATH, VERSION, ACADEMIC_LICENSE, true, null));
  }

  private static void assertVersionInfo(String toolName, ToolVersionInfo info) {
    assertEquals(toolName, info.toolName);
    assertEquals(VERSION, info.version);
    assertEquals(COMMERCIAL_LICENSE, info.license);
    assertEquals("Acme", info.customer);
    assertEquals("full", info.mode);
    assertEquals("2027-01-01", info.expiryDate);
    assertFalse(info.isLicenseValid);
  }
}
