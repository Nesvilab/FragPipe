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

package org.nesvilab.fragpipe.tools.fragger;

import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.tools.probe.JarProbe;
import org.nesvilab.fragpipe.tools.probe.LicenseOutput;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.regex.Matcher;
import org.apache.commons.lang3.JavaVersion;
import org.apache.commons.lang3.SystemUtils;
import org.apache.maven.artifact.versioning.DefaultArtifactVersion;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class Msfragger {

  private static final Logger log = LoggerFactory.getLogger(Msfragger.class);
  private static final String NA = LicenseOutput.NA;

  public static Version getVersion(Path jar) throws Exception {
    // only validate Fragger version if the current Java version is 1.9 or higher
    if (!SystemUtils.isJavaVersionAtLeast(JavaVersion.JAVA_9)) {
      // we can't test fragger binary version when java version is less than 1.9
      throw new ValidationException("MSFragger requires Java 9+, can't check version without it.");
    }

    // get the version reported by the current executable
    return testJar(jar.toString());
  }


  private static Version testJar(String jarPath) throws Exception {
    // An academic jar is named by its version; only a commercial one is run, to check its license.
    if (!jarPath.contains("-Commercial-")) {
      Matcher m = MsfraggerVerCmp.regex.matcher(jarPath);
      if (m.find()) {
        return new Version(true, m.group(2), Edition.ACADEMIC_LICENSE, NA, NA, NA, true);
      }
    }

    Path licensePath = FragpipeLocations.locateLicense();
    List<String> cmd = new ArrayList<>(Fragpipe.getJavaCmd());
    cmd.add("-jar");
    cmd.add(jarPath);
    if (licensePath != null) {
      cmd.add("--license");
      cmd.add(licensePath.toAbsolutePath().normalize().toString());
    }
    return JarProbe.run(cmd, jarPath.contains("-Commercial-") ? Edition.NO_LICENSE : Edition.ACADEMIC_LICENSE,
        MsfraggerVerCmp.regex2);
  }

  public static class Version {

    public final boolean isVersionParsed;
    public final DefaultArtifactVersion version;
    public final String license;
    public final String customer;
    public final String mode;
    public final String expiryDate;
    public final boolean isValid;
    /**
     * What the tool said about its license, from the first word of the sentence on
     * ({@link LicenseOutput#message}), or why it was not asked; null when nothing was said.
     */
    public final String licenseMessage;

    public Version(boolean isVersionParsed, String version, String license, String customer, String mode, String expiryDate, boolean isValid) {
      this(isVersionParsed, version, license, customer, mode, expiryDate, isValid, null);
    }

    public Version(boolean isVersionParsed, String version, String license, String customer, String mode, String expiryDate, boolean isValid, String licenseMessage) {
      this.isVersionParsed = isVersionParsed;
      if (version != null) {
        this.version = new DefaultArtifactVersion(version);
      } else {
        this.version = new DefaultArtifactVersion("N/A");
      }
      this.license = license;
      this.customer = customer;
      this.mode = mode;
      this.expiryDate = expiryDate;
      this.isValid = isValid;
      this.licenseMessage = licenseMessage;
    }
  }
}
