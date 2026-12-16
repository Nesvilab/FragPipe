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

package org.nesvilab.fragpipe.tools.fragdia;

import static org.nesvilab.utils.OsUtils.isUnix;
import static org.nesvilab.utils.OsUtils.isWindows;

import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;
import java.util.regex.Pattern;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.PlatformBinary;
import org.nesvilab.fragpipe.messages.MissingAssetsException;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;
import org.nesvilab.fragpipe.tools.probe.RustProbe;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Locates the bundled FragDIA (Rust) binary in the FragPipe {@code tools/}
 * directory. It is resolved quietly (no error dialog when missing) because
 * FragDIA is currently an alternative DIA quantification engine offered
 * alongside DIA-NN; missing-binary errors are surfaced at run-configuration
 * time instead.
 *
 * @see org.nesvilab.fragpipe.tools.fragspeclib.FragSpecLib
 */
public class FragDia {

  private static final Logger log = LoggerFactory.getLogger(FragDia.class);

  public static final PlatformBinary BIN = new PlatformBinary("tools/engines/fragdia/windows/fragdia.exe",
      "tools/engines/fragdia/linux/fragdia");

  /** The name FragPipe shows. */
  public static final String NAME = "FragDIA";

  /**
   * What {@code fragdia -V} prints: "FragDIA 0.2.0 (1853b0b, 2026-11-13 19:13 -0500)", with
   * "-Commercial" after the version in the commercial build. Group 1 is the version, group 2 the
   * suffix ({@link RustProbe}).
   */
  public static final Pattern VERSION_LINE = Pattern.compile("^FragDIA (\\S+?)(-Commercial)? \\(");

  /** Absolute path to the located binary, or null if it could not be found. */
  private static final String fragDiaPath;

  static {
    String resolved = null;
    final String binRel = isPlatformSupported() ? BIN.forThisPlatform() : null;
    if (binRel == null) {
      log.warn("FragDIA is only supported on Windows and Linux.");
    } else {
      try {
        List<Path> located = FragpipeLocations.get().tryLocate(Seq.of(binRel));
        if (located != null && !located.isEmpty()) {
          resolved = located.get(0).toAbsolutePath().normalize().toString();
        }
      } catch (MissingAssetsException e) {
        log.warn("Could not locate FragDIA binary ({}) in tools directory.", binRel);
      }
    }
    fragDiaPath = resolved;
  }

  private FragDia() {}

  /** FragDIA comes as a native build for Windows and Linux; there is none for macOS. */
  public static boolean isPlatformSupported() {
    return isWindows() || isUnix();
  }

  /** The version and license of the FragDIA binary {@code bin} ({@link RustProbe}). */
  public static Version getVersion(Path bin) throws Exception {
    return RustProbe.probe(bin, VERSION_LINE, FragpipeLocations::locateLicense);
  }

  /** Absolute path to the located binary, or null if it could not be found. */
  public static String getBinPath() {
    return fragDiaPath;
  }

  public static boolean isAvailable() {
    return fragDiaPath != null;
  }

  /** Relative path of the binary this platform looks for, for error messages. */
  public static String getExpectedBinRelPath() {
    return BIN.forThisPlatform();
  }

  /**
   * Directory holding the binary ({@code tools/engines/fragdia/<os>}). Null when the binary could not
   * be located.
   * <p>
   * Note the Bruker timsdata library FragDIA needs for diaPASEF {@code .d} does NOT live here:
   * it comes from MSFragger's {@code ext/bruker} folder, resolved by
   * {@link org.nesvilab.fragpipe.cmd.CmdMsfragger#findBrukerTimsdataLib} exactly as the Rust
   * diaTracer does.
   */
  public static Path getHomeDir() {
    return fragDiaPath == null ? null : Paths.get(fragDiaPath).getParent();
  }
}
