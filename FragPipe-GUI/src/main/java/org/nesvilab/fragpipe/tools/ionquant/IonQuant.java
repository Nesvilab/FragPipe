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

package org.nesvilab.fragpipe.tools.ionquant;

import static org.nesvilab.fragpipe.cmd.CmdBase.constructClasspathString;
import static org.nesvilab.fragpipe.cmd.CmdIonquant.JAR_IONQUANT_MAIN_CLASS;
import static org.nesvilab.fragpipe.tools.probe.LicenseOutput.NA;

import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.cmd.CmdIonquant;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;
import org.nesvilab.fragpipe.tools.probe.JarProbe;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.apache.commons.lang3.JavaVersion;
import org.apache.commons.lang3.SystemUtils;
import org.jooq.lambda.Seq;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class IonQuant {

  private static final Logger log = LoggerFactory.getLogger(IonQuant.class);
  private static final Pattern re = Pattern.compile("ionquant-(Commercial-)?(\\d+\\.\\d+\\.\\d+[\\w-]*).jar", Pattern.CASE_INSENSITIVE);
  private static final Pattern re2 = Pattern.compile("ionquant-(Commercial-)?(\\d+\\.\\d+\\.\\d+[\\w-]*)", Pattern.CASE_INSENSITIVE);

  public static Version getVersion(Path jar) throws Exception {
    // only validate IonQuant version if the current Java version is 1.9 or higher
    Version test;
    if (!SystemUtils.isJavaVersionAtLeast(JavaVersion.JAVA_9)) {
      // we can't test IonQuant binary version when java version is less than 1.9
      throw new ValidationException("IonQuant requires Java 9+, can't check version without it.");
    }

    // get the version reported by the current executable
    test = testJar(jar.toString());
    if (!test.isVersionParsed) {
      throw new ValidationException("Could not get version info with given jar: " + jar);
    }
    return test;
  }


  private static Version testJar(String jarPath) throws Exception {
    // An academic jar is named by its version; only a commercial one is run, to check its license.
    if (!jarPath.contains("-Commercial-")) {
      Matcher m = re.matcher(jarPath);
      if (m.find()) {
        return new Version(true, m.group(2), Edition.ACADEMIC_LICENSE, NA, NA, NA, true);
      }
    }
    final String license = jarPath.contains("-Commercial-") ? Edition.NO_LICENSE : Edition.ACADEMIC_LICENSE;

    final List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(CmdIonquant.JAR_DEPS));
    if (classpathJars == null) {
      return new Version(false, null, license, NA, NA, NA, false);
    }

    List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());
    if (Fragpipe.headless) {
      cmd.add("-Djava.awt.headless=true"); // In some rare case, the server does not have X11 but DISPLAY env var is set, which crashes the headless mode. Setting the headless env to true to prevent the crash.
    }
    cmd.add("-cp");
    cmd.add(constructClasspathString(classpathJars, Paths.get(jarPath)));
    cmd.add(JAR_IONQUANT_MAIN_CLASS);
    Path licensePath = FragpipeLocations.locateLicense();
    if (licensePath != null) {
      cmd.add("--license");
      cmd.add(licensePath.toAbsolutePath().normalize().toString());
    }
    return JarProbe.run(cmd, license, re2);
  }
}
