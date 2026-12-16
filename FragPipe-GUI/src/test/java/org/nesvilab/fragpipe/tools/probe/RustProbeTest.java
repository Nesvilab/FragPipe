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
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;
import static org.nesvilab.fragpipe.Edition.ACADEMIC_LICENSE;
import static org.nesvilab.fragpipe.Edition.COMMERCIAL_LICENSE;

import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.function.Supplier;
import java.util.regex.Pattern;
import org.junit.Test;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.tools.denovo.FragNovoLocal;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracer;
import org.nesvilab.fragpipe.tools.fragcast.FragCast;
import org.nesvilab.fragpipe.tools.fragdia.FragDia;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;
import org.nesvilab.fragpipe.tools.probe.RustProbe.VersionLine;

/**
 * How FragPipe learns the version, the edition and the license of the native tools whose two builds
 * share a file name: the Rust diaTracer, FragDIA, FragNovo and FragCast. The probe runs here against
 * a small Java program standing in for the tool ({@link FakeTool}), so no real binary or license is
 * needed.
 */
public class RustProbeTest {

  private static final Path LICENSE = Paths.get("/opt/fragpipe/license.dat");

  @Test
  public void eachToolsVersionLineGivesTheVersionAndTheEdition() {
    assertVersion(FragDia.VERSION_LINE, "FragDIA 0.2.0 (1853b0b, 2026-11-13 19:13 -0500)", "0.2.0", false);
    assertVersion(FragDia.VERSION_LINE, "FragDIA 0.2.0-Commercial (1853b0b, 2026-11-13 19:13 -0500)", "0.2.0", true);
    assertVersion(FragNovoLocal.VERSION_LINE, "fragnovo 0.3.0", "0.3.0", false);
    assertVersion(FragNovoLocal.VERSION_LINE, "fragnovo 0.3.0-Commercial", "0.3.0", true);
    assertVersion(FragCast.VERSION_LINE, "FragCast v0.2.0", "0.2.0", false);
    assertVersion(FragCast.VERSION_LINE, "FragCast v0.2.0-Commercial", "0.2.0", true);
    assertVersion(DiaTracer.RUST_VERSION_LINE, "diaTracer (Rust) v3.1.1", "3.1.1", false);
    assertVersion(DiaTracer.RUST_VERSION_LINE, "diaTracer (Rust) v3.1.1-Commercial", "3.1.1", true);
  }

  @Test
  public void aPreReleaseVersionKeepsItsSuffix() {
    assertVersion(FragDia.VERSION_LINE, "FragDIA 0.3.0-rc1 (abc1234-dirty, 2026-11-13 19:13 -0500)", "0.3.0-rc1", false);
    assertVersion(FragCast.VERSION_LINE, "FragCast v0.3.0-rc1-Commercial", "0.3.0-rc1", true);
  }

  /** Only FragDIA's top-level line counts: two-pass names itself FragDIA-two-pass, and a log line is not one. */
  @Test
  public void otherLinesGiveNoVersion() {
    assertNull(VersionLine.find(List.of("FragDIA-two-pass 0.2.0 (1853b0b, 2026-11-13)"), FragDia.VERSION_LINE));
    assertNull(VersionLine.find(List.of("[2026-11-16 10:00:00 INFO ] FragDIA 0.2.0 (1853b0b, 2026-11-13)"),
        FragDia.VERSION_LINE));
    assertNull(VersionLine.find(List.of("fragnovo: unknown flag -V"), FragNovoLocal.VERSION_LINE));
    assertNull(VersionLine.find(List.of("FragCast 0.2.0"), FragCast.VERSION_LINE));
  }

  @Test
  public void anAcademicBuildIsValidAndIsNotAskedAboutALicense() throws Exception {
    final Version v = RustProbe.probe(FakeTool.command("academic"), FragDia.VERSION_LINE, noLicenseWanted());

    assertTrue(v.isVersionParsed);
    assertEquals("0.2.0", v.version.toString());
    assertEquals(ACADEMIC_LICENSE, v.license);
    assertTrue(v.isValid);
    assertNull(v.licenseMessage);
  }

  /** A valid license is logged at INFO, so the probe sets RUST_LOG=info: without it FakeTool says nothing. */
  @Test
  public void aCommercialBuildIsAskedAboutTheLicenseFragPipeFound() throws Exception {
    final Version v = RustProbe.probe(FakeTool.command("valid"), FragDia.VERSION_LINE, () -> LICENSE);

    assertEquals("0.2.0", v.version.toString());
    assertEquals(COMMERCIAL_LICENSE, v.license);
    assertTrue(v.licenseMessage, v.isValid);
    assertEquals("Acme Inc.", v.customer);
    assertEquals("Commercial", v.mode);
    assertEquals("2099-12-31", v.expiryDate);
    assertEquals("The license (" + LICENSE.toAbsolutePath().normalize() + ") is valid. Customer: Acme Inc.. "
        + "Mode: Commercial. Expiry date: 2099-12-31.", v.licenseMessage);
  }

  /** The refusal is printed as the tool's fatal error, after "error: ", which the message leaves out. */
  @Test
  public void aCommercialBuildRefusingTheLicenseIsInvalid() throws Exception {
    final Version v = RustProbe.probe(FakeTool.command("expired"), FragDia.VERSION_LINE, () -> LICENSE);

    assertEquals(COMMERCIAL_LICENSE, v.license);
    assertFalse(v.isValid);
    assertEquals("2020-01-01", v.expiryDate);
    assertEquals("Acme Inc.", v.customer);
    assertEquals("The license (" + LICENSE.toAbsolutePath().normalize() + ") has expired. Customer: Acme Inc.. "
        + "Mode: Commercial. Expiry date: 2020-01-01. Contact Fragmatics to renew the license.", v.licenseMessage);
  }

  /** Without a license file the tool would find none either, so it is not run a second time. */
  @Test
  public void aCommercialBuildWithoutALicenseFileIsInvalidAndNotRunAgain() throws Exception {
    final Version v = RustProbe.probe(FakeTool.command("crash-on-license"), FragDia.VERSION_LINE, () -> null);

    assertEquals(COMMERCIAL_LICENSE, v.license);
    assertFalse(v.isValid);
    assertEquals(LicenseOutput.NOT_FOUND, v.licenseMessage);
    assertEquals(LicenseOutput.NA, v.customer);
  }

  @Test
  public void aLicenseRunThatSaysNothingIsInvalidAndSaysWhatItPrinted() throws Exception {
    final Version v = RustProbe.probe(FakeTool.command("crash-on-license"), FragDia.VERSION_LINE, () -> LICENSE);

    assertFalse(v.isValid);
    assertTrue(v.licenseMessage, v.licenseMessage.contains("said nothing about the license (exit code 132)"));
    assertTrue(v.licenseMessage, v.licenseMessage.endsWith("It printed: Illegal instruction"));
  }

  /** A binary that starts but cannot run, such as one built for a newer CPU, says why. */
  @Test
  public void aVersionThatCannotBeReadIsAValidationErrorQuotingTheOutput() throws Exception {
    try {
      RustProbe.probe(FakeTool.command("crash"), FragDia.VERSION_LINE, noLicenseWanted());
      fail("no version was printed");
    } catch (ValidationException e) {
      assertTrue(e.getMessage(), e.getMessage().startsWith("Could not read the version from `"));
      assertTrue(e.getMessage(), e.getMessage().endsWith(" -V` (exit code 132). It printed: Illegal instruction"));
    }
  }

  private static void assertVersion(Pattern pattern, String line, String version, boolean commercial) {
    final VersionLine v = VersionLine.find(List.of("", "  " + line + "  "), pattern);
    assertNotNull(line, v);
    assertEquals(line, version, v.version);
    assertEquals(line, commercial, v.isCommercial);
  }

  private static Supplier<Path> noLicenseWanted() {
    return () -> {
      throw new AssertionError("an academic build is not asked about a license");
    };
  }

  /**
   * Stands in for FragDIA: its first argument says how it behaves, the probe adds the rest. With
   * {@code -V} it prints FragDIA's version line, academic or commercial; with
   * {@code --license <file>} it gives the verdict on the file as FragDIA does: it logs a valid license
   * at INFO, so only with RUST_LOG=info, and prints an expired one as its fatal error,
   * {@code error: <sentence>}, with exit code 1. "crash" and "crash-on-license" print what a binary
   * the CPU cannot run prints.
   */
  public static final class FakeTool {

    static List<String> command(String behavior) throws Exception {
      final List<String> cmd = new ArrayList<>(ProbeOutputTest.java());
      cmd.add(FakeTool.class.getName());
      cmd.add(behavior);
      return cmd;
    }

    public static void main(String[] args) {
      final String behavior = args[0];
      if (behavior.equals("crash") || (behavior.equals("crash-on-license") && args[1].equals("--license"))) {
        System.err.println("Illegal instruction");
        System.exit(132);
      }
      if (args[1].equals("-V")) {
        System.out.println("FragDIA 0.2.0" + (behavior.equals("academic") ? "" : "-Commercial")
            + " (1853b0b, 2026-11-13 19:13 -0500)");
        return;
      }
      if (behavior.equals("valid")) {
        if ("info".equals(System.getenv("RUST_LOG"))) {
          System.err.println("[2026-11-16 10:00:00 INFO ] The license (" + args[2] + ") is valid. "
              + "Customer: Acme Inc.. Mode: Commercial. Expiry date: 2099-12-31.");
        }
        return;
      }
      System.err.println("error: The license (" + args[2] + ") has expired. Customer: Acme Inc.. Mode: Commercial. "
          + "Expiry date: 2020-01-01. Contact Fragmatics to renew the license.");
      System.exit(1);
    }
  }
}
