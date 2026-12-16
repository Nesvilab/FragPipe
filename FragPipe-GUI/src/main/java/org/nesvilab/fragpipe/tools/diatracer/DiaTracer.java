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

package org.nesvilab.fragpipe.tools.diatracer;

import static org.nesvilab.fragpipe.tools.probe.LicenseOutput.NA;

import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.apache.commons.lang3.JavaVersion;
import org.apache.commons.lang3.SystemUtils;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;
import org.nesvilab.fragpipe.tools.probe.JarProbe;
import org.nesvilab.fragpipe.tools.probe.RustProbe;
import org.nesvilab.utils.OsUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class DiaTracer {

  private static final Logger log = LoggerFactory.getLogger(DiaTracer.class);
  private static final Pattern re = Pattern.compile("diatracer-(Commercial-)?(\\d+\\.\\d+\\.\\d+[\\w-]*).jar", Pattern.CASE_INSENSITIVE);
  private static final Pattern re2 = Pattern.compile("diatracer-(Commercial-)?(\\d+\\.\\d+\\.\\d+[\\w-]*)", Pattern.CASE_INSENSITIVE);
  /**
   * What the Rust diaTracer's {@code -V} prints: "diaTracer (Rust) v3.0.0", or "diaTracer (Rust)
   * v3.0.0-Commercial" in the commercial build. Group 1 is the version, group 2 the suffix.
   */
  public static final Pattern RUST_VERSION_LINE = Pattern.compile("diaTracer \\(Rust\\) v(.+?)(-Commercial)?\\s*$", Pattern.CASE_INSENSITIVE);

  /** diaTracer comes as a native build for Windows and Linux; there is none for macOS. */
  public static boolean isPlatformSupported() {
    return OsUtils.isWindows() || OsUtils.isUnix();
  }

  public static Version getVersion(Path jar) throws Exception {
    Version test;
    if (!SystemUtils.isJavaVersionAtLeast(JavaVersion.JAVA_9)) {
      throw new ValidationException("diaTracer requires Java 9+, can't check version without it.");
    }

    test = testJar(jar.toString());
    if (!test.isVersionParsed) {
      throw new ValidationException("Could not get version info with given jar: " + jar);
    }
    return test;
  }

  /**
   * Probe the native Rust diaTracer binary for its version and, for a commercial build, its license
   * ({@link RustProbe}): {@code -V} gives the version and the academic or commercial marker, and a
   * commercial build is run with {@code --license <license.dat>}.
   */
  public static Version getRustVersion(Path bin) throws Exception {
    return RustProbe.probe(bin, RUST_VERSION_LINE, FragpipeLocations::locateLicense);
  }


  private static Version testJar(String jarPath) throws Exception {
    // An academic jar is named by its version; only a commercial one is run, to check its license.
    if (!jarPath.contains("-Commercial-")) {
      Matcher m = re.matcher(jarPath);
      if (m.find()) {
        return new Version(true, m.group(2), Edition.ACADEMIC_LICENSE, NA, NA, NA, true);
      }
    }

    List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());
    if (Fragpipe.headless) {
      cmd.add("-Djava.awt.headless=true"); // In some rare case, the server does not have X11 but DISPLAY env var is set, which crashes the headless mode. Setting the headless env to true to prevent the crash.
    }
    cmd.add("-jar");
    cmd.add(jarPath);
    Path licensePath = FragpipeLocations.locateLicense();
    if (licensePath != null) {
      cmd.add("--license");
      cmd.add(licensePath.toAbsolutePath().normalize().toString());
    }
    return JarProbe.run(cmd, jarPath.contains("-Commercial-") ? Edition.NO_LICENSE : Edition.ACADEMIC_LICENSE, re2);
  }
}
