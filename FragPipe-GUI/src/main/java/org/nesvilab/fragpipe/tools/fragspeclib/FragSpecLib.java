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

package org.nesvilab.fragpipe.tools.fragspeclib;

import static org.nesvilab.utils.OsUtils.isUnix;
import static org.nesvilab.utils.OsUtils.isWindows;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.PlatformBinary;
import org.nesvilab.fragpipe.messages.MissingAssetsException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Locates the bundled FragSpecLib (Rust) binary and its data assets in the
 * FragPipe {@code tools/} directory. It is resolved quietly (no error dialog
 * when missing); missing-binary errors are surfaced at run-configuration time
 * instead.
 */
public class FragSpecLib {

  private static final Logger log = LoggerFactory.getLogger(FragSpecLib.class);

  public static final PlatformBinary BIN = new PlatformBinary("tools/supporting/fragspeclib/windows/fragspeclib.exe",
      "tools/supporting/fragspeclib/linux/fragspeclib");
  /**
   * The folder that holds {@code unimod.xml}, {@code hela_irtkit.tsv} (ciRT) and {@code Pierce_iRT.tsv}, beside
   * {@code windows/} and {@code linux/} as the tool ships.
   */
  public static final String DATA_FOLDER = "tools/supporting/fragspeclib/data";

  /** Absolute path to the located binary, or null if it could not be found. */
  public static final String fragSpecLibPath;

  static {
    String resolved = null;
    final String binRel = isWindows() || isUnix() ? BIN.forThisPlatform() : null;
    if (binRel == null) {
      log.warn("FragSpecLib is only supported on Windows and Linux.");
    } else {
      try {
        List<Path> located = FragpipeLocations.get().tryLocate(Seq.of(binRel));
        if (located != null && !located.isEmpty()) {
          resolved = located.get(0).toAbsolutePath().normalize().toString();
        }
      } catch (MissingAssetsException e) {
        log.warn("Could not locate FragSpecLib binary ({}) in tools directory.", binRel);
      }
    }
    fragSpecLibPath = resolved;
  }

  private FragSpecLib() {}

  /** Absolute path to the located binary, or null if it could not be found. */
  public static String getBinPath() {
    return fragSpecLibPath;
  }

  public static boolean isAvailable() {
    return fragSpecLibPath != null;
  }

  /** The folder with FragSpecLib's data ({@link #DATA_FOLDER}) in this installation. */
  public static Path getDataDir() {
    return FragpipeLocations.get().path(DATA_FOLDER);
  }

  /** True if the data-assets directory exists in the tools folder. */
  public static boolean isDataDirPresent() {
    Path d = getDataDir();
    return d != null && Files.isDirectory(d);
  }
}
