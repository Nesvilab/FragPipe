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

package org.nesvilab.fragpipe.tools.probe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.Edition.ACADEMIC_LICENSE;
import static org.nesvilab.fragpipe.Edition.COMMERCIAL_LICENSE;
import static org.nesvilab.fragpipe.Edition.NO_LICENSE;

import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerVerCmp;

/**
 * How FragPipe reads a jar it ran to learn its version and license: a commercial MSFragger, IonQuant
 * or diaTracer, or one whose file name does not give its version.
 */
public class JarProbeTest {

  private static final String VERSION = "MSFragger version MSFragger-Commercial-4.5";
  private static final String TERMS = " Customer: Acme. Mode: Commercial. Expiry date: 2027-01-31.";

  @Test
  public void aValidLicenseMakesTheJarCommercialAndValid() {
    final Version v = read(NO_LICENSE, VERSION, "The license (/f/license.dat) is valid." + TERMS);

    assertTrue(v.isVersionParsed);
    assertEquals("4.5", v.version.toString());
    assertEquals(COMMERCIAL_LICENSE, v.license);
    assertTrue(v.isValid);
    assertEquals("Acme", v.customer);
    assertEquals("Commercial", v.mode);
    assertEquals("2027-01-31", v.expiryDate);
    assertEquals("The license (/f/license.dat) is valid." + TERMS, v.licenseMessage);
  }

  /** Read from the end of the line, these verdicts were never found, and the jar passed as valid. */
  @Test
  public void aCorruptedOrWrongProductLicenseMakesTheJarInvalid() {
    for (String verdict : List.of(" is corrupted.", " is not valid for this product.", " has expired.")) {
      final Version v = read(NO_LICENSE, VERSION, "The license (/f/license.dat)" + verdict + TERMS);
      assertEquals(verdict, COMMERCIAL_LICENSE, v.license);
      assertFalse(verdict, v.isValid);
      assertEquals(verdict, "Acme", v.customer);
    }
  }

  /**
   * A license file the jar could not read or decode was a commercial jar's license, and is not valid:
   * the jar used to be taken as valid and without a license.
   */
  @Test
  public void anErrorInVerifyingTheLicenseMakesTheJarCommercialAndInvalid() {
    final Version v = read(NO_LICENSE, VERSION, "Error in verifying license: Invalid key");
    assertEquals(COMMERCIAL_LICENSE, v.license);
    assertFalse(v.isValid);
    assertEquals("Error in verifying license: Invalid key", v.licenseMessage);
  }

  @Test
  public void aJarThatFoundNoLicenseIsInvalidAndKeepsWhatItWasTakenFor() {
    final Version v = read(NO_LICENSE, VERSION, "No license file found. Contact Fragmatics to get a license.");
    assertEquals(NO_LICENSE, v.license);
    assertFalse(v.isValid);
  }

  @Test
  public void aJarSayingNothingAboutALicenseIsValid() {
    final Version v = read(ACADEMIC_LICENSE, VERSION);
    assertEquals(ACADEMIC_LICENSE, v.license);
    assertTrue(v.isValid);
    assertNull(v.licenseMessage);
  }

  @Test
  public void withoutAVersionLineTheVersionIsNotParsed() {
    final Version v = read(NO_LICENSE, "Error: Unable to access jarfile");
    assertFalse(v.isVersionParsed);
    assertEquals("N/A", v.version.toString());
  }

  private static Version read(String license, String... lines) {
    return JarProbe.read(List.of(lines), license, MsfraggerVerCmp.regex2);
  }
}
