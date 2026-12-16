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

package org.nesvilab.fragpipe;

import static org.nesvilab.utils.OsUtils.isUnix;
import static org.nesvilab.utils.OsUtils.isWindows;

import java.util.Arrays;
import java.util.Locale;
import org.nesvilab.utils.SwingUtils;
import java.io.IOException;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.apache.maven.artifact.versioning.DefaultArtifactVersion;
import org.nesvilab.fragpipe.util.HeadlessLogAppender;

public class FragPipeMain {

  /** Philosopher's folder, holding the Linux binary and the .exe. */
  public static final String PHILOSOPHER_FOLDER = "tools/supporting/philosopher";
  public static String PHILOSOPHER_VERSION = "0.0.0";
  private static final Pattern patternWin = Pattern.compile("philosopher-v(.+)\\.exe");
  private static final Pattern patternUnix = Pattern.compile("philosopher-v((?!.*\\.exe$).+)");

  public static void main(String[] args) {
    Locale.setDefault(Locale.US);
    // --help or -h anywhere prints the help, as asked for, and nothing else runs
    if (Arrays.stream(args).anyMatch(arg -> arg.equalsIgnoreCase("--help") || arg.equalsIgnoreCase("-h"))) {
      System.out.print(Fragpipe.help());
      System.exit(0);
    }
    final String error = parseArguments(args);
    if (error != null) {
      System.err.println(error);
      System.exit(1);
    }
    if (Fragpipe.headless) {
      // what the run logs goes into its log file too, once it is open, and not only to stdout
      HeadlessLogAppender.install();
    }

    getPhilosopherBin();

    Fragpipe.main0();
  }

  /** Thrown for an argument that cannot be taken; its message says why. */
  static final class ArgumentException extends Exception {
    ArgumentException(String message) {
      super(message);
    }
  }

  /**
   * Sets {@link Fragpipe}'s options from the command line's {@code args}, but --help and -h, which {@link #main}
   * takes first. The error to print for the first argument that cannot be taken, else null.
   */
  static String parseArguments(String[] args) {
    try {
      for (int i = 0; i < args.length; ++i) {
        final String flag = args[i];
        if (flag.equalsIgnoreCase("--headless")) {
          System.setProperty("java.awt.headless", "true"); // In some rare case, the server does not have X11 but DISPLAY env var is set, which crashes the headless mode. Setting the headless env to true to prevent the crash.
          Fragpipe.headless = true;
        } else if (flag.equalsIgnoreCase("--dry-run")) {
          Fragpipe.dryRun = true;
        } else if (flag.equalsIgnoreCase("--resume")) {
          Fragpipe.resume = true;
        } else if (flag.equalsIgnoreCase("--workflow")) {
          Fragpipe.workflowFile = pathArgument(flag, value(args, i++));
        } else if (flag.equalsIgnoreCase("--manifest")) {
          Fragpipe.manifestFile = pathArgument(flag, value(args, i++));
        } else if (flag.equalsIgnoreCase("--ram")) {
          Fragpipe.ram = integerArgument(flag, value(args, i++));
        } else if (flag.equalsIgnoreCase("--threads")) {
          Fragpipe.nThreadsHeadlessOnly = integerArgument(flag, value(args, i++));
        } else if (flag.equalsIgnoreCase("--workdir")) {
          Fragpipe.workdir = value(args, i++).trim();
        } else if (flag.equalsIgnoreCase("--config-tools-folder")) {
          Fragpipe.toolsFolderPath = value(args, i++).trim();
        } else {
          throw new ArgumentException("Cannot recognize the argument " + flag);
        }
      }
      return null;
    } catch (ArgumentException e) {
      return e.getMessage();
    }
  }

  /** The value after the option {@code args[i]}. */
  private static String value(String[] args, int i) throws ArgumentException {
    if (i + 1 >= args.length) {
      throw new ArgumentException("The option " + args[i] + " needs a value.");
    }
    return args[i + 1];
  }

  /** The path given with {@code flag}, if {@code value} is one (not, for example, {@code <path>}). */
  private static Path pathArgument(String flag, String value) throws ArgumentException {
    try {
      return Paths.get(value);
    } catch (InvalidPathException e) {
      throw new ArgumentException("The path given with " + flag + " is not a path: " + value);
    }
  }

  /** The whole number given with {@code flag}. */
  private static int integerArgument(String flag, String value) throws ArgumentException {
    try {
      return Integer.parseInt(value.trim());
    } catch (NumberFormatException e) {
      throw new ArgumentException("The value given with " + flag + " is not a whole number: " + value);
    }
  }

  private static void getPhilosopherBin() {
    Path p = FragpipeLocations.get().path(PHILOSOPHER_FOLDER);
    DefaultArtifactVersion latestVersionWin = new DefaultArtifactVersion(PHILOSOPHER_VERSION);
    DefaultArtifactVersion latestVersionUnix = new DefaultArtifactVersion(PHILOSOPHER_VERSION);
    Path pWin = null;
    Path pUnix = null;

    try (DirectoryStream<Path> stream = Files.newDirectoryStream(p)) {
      for (Path entry : stream) {
        Matcher mWin = patternWin.matcher(entry.getFileName().toString());
        Matcher mUnix = patternUnix.matcher(entry.getFileName().toString());
        if (mWin.matches()) {
          DefaultArtifactVersion v = new DefaultArtifactVersion(mWin.group(1));
          if (latestVersionWin.compareTo(v) < 0) {
            latestVersionWin = v;
            pWin = entry;
          }
        }
        if (mUnix.matches()) {
          DefaultArtifactVersion v = new DefaultArtifactVersion(mUnix.group(1));
          if (latestVersionUnix.compareTo(v) < 0) {
            latestVersionUnix = v;
            pUnix = entry;
          }
        }
      }
    } catch (IOException e) {
      SwingUtils.showErrorDialogWithStacktrace(e, null);
      Fragpipe.philosopherBinPath = null;
      PHILOSOPHER_VERSION = "NA";
      return;
    }

    if (isWindows()) {
      if (pWin != null) {
        Fragpipe.philosopherBinPath = pWin.normalize().toAbsolutePath().normalize().toString();
        PHILOSOPHER_VERSION = latestVersionWin.toString();
      } else {
        SwingUtils.showErrorDialog(null, "Philosopher binary not found at " + p, "Philosopher not found");
        Fragpipe.philosopherBinPath = null;
        PHILOSOPHER_VERSION = "NA";
      }
    } else if (isUnix()) {
      if (pUnix != null) {
        Fragpipe.philosopherBinPath = pUnix.normalize().toAbsolutePath().normalize().toString();
        PHILOSOPHER_VERSION = latestVersionUnix.toString();
      } else {
        Fragpipe.philosopherBinPath = null;
        PHILOSOPHER_VERSION = "NA";
      }
    } else {
      SwingUtils.showErrorDialog(null, "Philosopher only supports Windows and Unix systems", "Philosopher not supported in this OS");
      Fragpipe.philosopherBinPath = null;
      PHILOSOPHER_VERSION = "NA";
    }
  }
}
