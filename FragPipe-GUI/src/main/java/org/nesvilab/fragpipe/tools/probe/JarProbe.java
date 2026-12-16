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

import java.io.IOException;
import java.util.Collections;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;

/**
 * Runs the MSFragger, IonQuant or diaTracer jar FragPipe could not tell the version and edition of
 * from its file name, usually a commercial one, with the license file FragPipe found, and reads its
 * version and its license from what it printed.
 */
public final class JarProbe {

  private JarProbe() {
  }

  /**
   * Runs {@code cmd} and reads what it printed ({@link #read}).
   *
   * @param license what the tool reports when it says nothing about a license or finds none:
   *     {@link Edition#NO_LICENSE} for a jar named commercial, {@link Edition#ACADEMIC_LICENSE} otherwise
   * @param versionLine finds the version in a line of output, as group 2
   */
  public static Version run(List<String> cmd, String license, Pattern versionLine)
      throws IOException, InterruptedException {
    return read(ProbeOutput.run(cmd, Collections.emptyMap()).lines, license, versionLine);
  }

  /**
   * The version and license in {@code lines}. The last line {@code versionLine} finds gives the
   * version. A jar that read a license file ({@link LicenseOutput#readALicense()}) is a commercial
   * build, and is valid only with a license it accepts. A jar that found no license file is not
   * valid, and keeps {@code license}; one that said nothing about a license is valid.
   */
  static Version read(List<String> lines, String license, Pattern versionLine) {
    String version = null;
    boolean isVersionParsed = false;
    for (String line : lines) {
      final Matcher m = versionLine.matcher(line);
      if (m.find()) {
        isVersionParsed = true;
        version = m.group(2);
      }
    }
    final LicenseOutput lic = LicenseOutput.parse(lines);
    return new Version(isVersionParsed, version, lic.readALicense() ? Edition.COMMERCIAL_LICENSE : license,
        lic.customer, lic.mode, lic.expiryDate, lic.verdict == LicenseOutput.Verdict.NONE || lic.isValid(),
        lic.message);
  }
}
