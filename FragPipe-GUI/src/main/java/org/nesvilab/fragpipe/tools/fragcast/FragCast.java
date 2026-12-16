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

package org.nesvilab.fragpipe.tools.fragcast;

import static org.nesvilab.utils.OsUtils.isUnix;
import static org.nesvilab.utils.OsUtils.isWindows;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.regex.Pattern;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.PlatformBinary;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;
import org.nesvilab.fragpipe.tools.probe.RustProbe;

/**
 * FragCast is a local prediction engine bundled in the {@code tools/engines/fragcast} folder and invoked by
 * MSBooster. It is the default predictor in the MSBooster model dropdown.
 */
public class FragCast {

  public static final String MODEL_NAME = "FragCast";

  public static final PlatformBinary BIN = new PlatformBinary("tools/engines/fragcast/windows/fragcast.exe",
      "tools/engines/fragcast/linux/fragcast");

  /** The name FragPipe shows. */
  public static final String NAME = "FragCast";

  /**
   * What {@code fragcast -V} prints: "FragCast v0.2.0", with "-Commercial" after the version in the
   * commercial build. Group 1 is the version, group 2 the suffix ({@link RustProbe}).
   */
  public static final Pattern VERSION_LINE = Pattern.compile("^FragCast v(\\S+?)(-Commercial)?$");

  /**
   * Expected location of the bundled FragCast executable for the current OS. The file may not exist
   * yet (e.g. before the executable has been installed into the tools folder), so callers that need
   * to actually run FragCast should additionally check {@link #exists()}.
   */
  public static Path getFragCastPath() {
    return FragpipeLocations.get().path(BIN.forThisPlatform()).toAbsolutePath();
  }

  /** {@code true} if the FragCast executable for the current OS is present in the tools folder. */
  public static boolean exists() {
    return Files.exists(getFragCastPath());
  }

  /** FragCast ships Windows and Linux executables only. */
  public static boolean isSupportedOs() {
    return isWindows() || isUnix();
  }

  /** The version and license of the FragCast binary {@code bin} ({@link RustProbe}). */
  public static Version getVersion(Path bin) throws Exception {
    return RustProbe.probe(bin, VERSION_LINE, FragpipeLocations::locateLicense);
  }

  /** {@code true} if the given MSBooster model id refers to the local FragCast engine. */
  public static boolean isFragCastModel(String model) {
    return MODEL_NAME.equals(model);
  }
}
