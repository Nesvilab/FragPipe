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

import static org.nesvilab.fragpipe.tools.probe.LicenseOutput.NA;

import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.function.Supplier;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;

/**
 * Asks a native tool with an academic and a commercial build, the Rust diaTracer, FragDIA, FragNovo
 * or FragCast, for its version and its license. Both builds have the same file name, so only the
 * tool can say which it is: {@code -V} prints its version, with "-Commercial" right after it in the
 * commercial build. Only the commercial build checks a license; FragPipe hands it the license file it
 * found with {@code --license <file>} alone, which checks the license and exits without other work,
 * and reads the verdict with {@link LicenseOutput}. Without a license file the tool is not run a
 * second time: it would find none either.
 *
 * <p>Both runs set {@code RUST_LOG=info}: FragDIA and FragCast log a valid license at INFO, and a
 * user's {@code RUST_LOG=warn} would otherwise hide it. They print any other verdict as their fatal
 * error, whatever {@code RUST_LOG} says.
 */
public final class RustProbe {

  /** Added to the environment of both runs. */
  static final Map<String, String> ENV = Collections.singletonMap("RUST_LOG", "info");

  private RustProbe() {
  }

  /**
   * The version and license of the binary {@code bin}.
   *
   * @param versionLine a line of {@code -V} output: group 1 is the version, group 2 is "-Commercial"
   *     in the commercial build and absent otherwise
   * @param license the license file to hand a commercial build, asked for only then; it gives null
   *     when there is none
   * @throws ValidationException when no line of {@code -V} output gives the version
   */
  public static Version probe(Path bin, Pattern versionLine, Supplier<Path> license)
      throws IOException, InterruptedException, ValidationException {
    return probe(Collections.singletonList(bin.toAbsolutePath().normalize().toString()), versionLine, license);
  }

  /** {@link #probe(Path, Pattern, Supplier)} for a tool started by {@code tool}, to which the arguments are added. */
  static Version probe(List<String> tool, Pattern versionLine, Supplier<Path> license)
      throws IOException, InterruptedException, ValidationException {
    final List<String> cmdVersion = new ArrayList<>(tool);
    cmdVersion.add("-V");
    final ProbeOutput versionOutput = ProbeOutput.run(cmdVersion, ENV);
    final VersionLine v = VersionLine.find(versionOutput.lines, versionLine);
    // Report what the binary actually printed. A native binary can start yet fail immediately (too
    // old glibc, wrong architecture, a CPU without the instructions it was built for), and without
    // its output every such case looks identical.
    if (v == null) {
      throw new ValidationException("Could not read the version from `" + String.join(" ", cmdVersion) + "`"
          + versionOutput.describe());
    }
    if (!v.isCommercial) {
      return new Version(true, v.version, Edition.ACADEMIC_LICENSE, NA, NA, NA, true);
    }

    final Path licenseFile = license.get();
    if (licenseFile == null) {
      return new Version(true, v.version, Edition.COMMERCIAL_LICENSE, NA, NA, NA, false, LicenseOutput.NOT_FOUND);
    }
    final List<String> cmdLicense = new ArrayList<>(tool);
    cmdLicense.add("--license");
    cmdLicense.add(licenseFile.toAbsolutePath().normalize().toString());
    final ProbeOutput licenseOutput = ProbeOutput.run(cmdLicense, ENV);
    final LicenseOutput lic = LicenseOutput.parse(licenseOutput.lines);
    final String message = lic.message != null ? lic.message
        : "`" + String.join(" ", cmdLicense) + "` said nothing about the license" + licenseOutput.describe();
    return new Version(true, v.version, Edition.COMMERCIAL_LICENSE, lic.customer, lic.mode, lic.expiryDate,
        lic.isValid(), message);
  }

  /** The version a line of {@code -V} output gives, and whether that line names the commercial build. */
  public static final class VersionLine {

    public final String version;
    public final boolean isCommercial;

    VersionLine(String version, boolean isCommercial) {
      this.version = version;
      this.isCommercial = isCommercial;
    }

    /**
     * The first of {@code lines} that {@code pattern} finds, stripped of surrounding blanks, grouped as in
     * {@link #probe(Path, Pattern, Supplier)}; null when none does.
     */
    public static VersionLine find(List<String> lines, Pattern pattern) {
      for (String line : lines) {
        final Matcher m = pattern.matcher(line.strip());
        if (m.find()) {
          return new VersionLine(m.group(1).trim(), m.group(2) != null);
        }
      }
      return null;
    }
  }
}
