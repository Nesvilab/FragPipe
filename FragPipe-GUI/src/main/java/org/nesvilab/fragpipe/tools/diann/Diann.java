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

package org.nesvilab.fragpipe.tools.diann;

import static org.nesvilab.utils.OsUtils.isWindows;

import java.awt.Desktop;
import java.io.IOException;
import java.net.URI;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.nesvilab.fragpipe.exceptions.UnexpectedException;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.messages.NoteConfigDiann;
import org.nesvilab.utils.PathUtils;
import org.nesvilab.utils.ProcessUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * DIA-NN, which FragPipe does not include: the user downloads it and sets its executable in the Quant tab
 * ({@link DiannPanel}), or a headless run's workflow file sets it ({@link DiannPanel#KEY_EXECUTABLE_PATH}).
 */
public class Diann {

  private static final Logger log = LoggerFactory.getLogger(Diann.class);
  private static final String DOWNLOAD_GITHUB_PAGE_URL = "https://github.com/vdemichev/DiaNN/releases/latest";
  private static final Pattern reVer = Pattern.compile("DIA-NN ([\\w\\s.-]+) \\(Data-Independent Acquisition by Neural Networks\\)", Pattern.CASE_INSENSITIVE);
  /** DIA-NN's graphical interface on Windows, which sits beside DiaNN.exe, its command-line program. */
  private static final String GUI_EXE = "DIA-NN.exe";

  /**
   * The DIA-NN executable {@code path}, as it is typed in the Quant tab or loaded, checked by running it with
   * {@code --version} ({@link #validate}). A blank path is DIA-NN not set ({@link NoteConfigDiann#NoteConfigDiann()});
   * otherwise the note holds the path with the version DIA-NN printed, or the reason it cannot be used, which is
   * never thrown. A pair of quotes around the path, as Windows' "Copy as path" adds, is taken off: the path is given
   * to DIA-NN's process as one argument, so it needs none. A path that names a file is made absolute against
   * FragPipe's working folder, and the version check and the note use that absolute path: DIA-NN's run starts in the
   * output folder, where a relative path would name another file than the one checked.
   */
  public static NoteConfigDiann configNote(String path) {
    final String typed = unquote(path);
    if (typed.isEmpty()) {
      return new NoteConfigDiann();
    }
    String bin = typed;
    try {
      bin = checkFile(typed);
      return new NoteConfigDiann(bin, validate(bin).version, null, true);
    } catch (ValidationException e) {
      return new NoteConfigDiann(bin, "N/A", e, false);
    } catch (Exception e) {
      log.debug("Could not run DIA-NN at {}", bin, e);
      return new NoteConfigDiann(bin, "N/A",
          new ValidationException("Could not run \"" + bin + " --version\": " + e.getMessage(), e), false);
    }
  }

  /** {@code path} trimmed, without a pair of quotes around it; "" for null. */
  static String unquote(String path) {
    if (path == null) {
      return "";
    }
    String p = path.trim();
    if (p.length() > 1 && p.startsWith("\"") && p.endsWith("\"")) {
      p = p.substring(1, p.length() - 1).trim();
    }
    return p;
  }

  /**
   * Throws unless {@code bin} names a file that can be DIA-NN's command-line program, and otherwise returns that file's
   * absolute, normalized path. Checked before DIA-NN is run, so that a placeholder such as {@code <path to DiaNN.exe>}
   * or a folder is reported rather than run, and DIA-NN's graphical interface is not opened.
   */
  private static String checkFile(String bin) throws ValidationException {
    final Path p;
    try {
      p = Paths.get(bin);
    } catch (InvalidPathException e) {
      throw new ValidationException("\"" + bin + "\" is not a path to the DIA-NN executable.", e);
    }
    if (!Files.isRegularFile(p)) {
      throw new ValidationException("The DIA-NN executable \"" + bin + "\" does not exist or is not a file.");
    }
    final Path name = p.getFileName();
    if (name != null && GUI_EXE.equalsIgnoreCase(name.toString())) {
      throw new ValidationException(GUI_EXE + " is DIA-NN's graphical interface. Select DiaNN.exe, its command-line "
          + "program, in the same folder.");
    }
    return p.toAbsolutePath().normalize().toString();
  }

  public static void downloadDiannManually() {
    try {
      Desktop.getDesktop().browse(URI.create(DOWNLOAD_GITHUB_PAGE_URL));
    } catch (IOException ex) {
      log.error("Error opening browser to download DIA-NN", ex);
      SwingUtils.showErrorDialogWithStacktrace(ex, null);
    }
  }

  public static Version validate(String path) throws ValidationException, UnexpectedException {
    String binPath = PathUtils.testBinaryPath(path);
    if (binPath == null) {
      throw new ValidationException("Does not appear to be an executable file: \"" + path + "\"");
    }
    if (binPath.toLowerCase().endsWith(".exe") && !isWindows()) {
      throw new ValidationException("The DIA-NN binary file is a windows version");
    }
    if (!binPath.toLowerCase().endsWith(".exe") && !binPath.toLowerCase().endsWith(".exe\"") && isWindows()) {
      throw new ValidationException("The DIA-NN binary file is not a windows version");
    }

    StringBuilder sbVer = new StringBuilder();

    ProcessBuilder pb = new ProcessBuilder(binPath, "--version");
    pb.redirectErrorStream(true);
    ProcessUtils.consumeLines(pb, line -> {
      Matcher mVer = reVer.matcher(line.trim());
      if (mVer.matches()) {
        sbVer.append(mVer.group(1));
      }
      return sbVer.length() == 0;
    });

    if (sbVer.length() == 0) {
      throw new ValidationException("Version string not found for DIA-NN from \"" + binPath + "\"");
    }

    return new Version(sbVer.toString(), false, DOWNLOAD_GITHUB_PAGE_URL);
  }

  public static class Version {

    public final String version;
    public final boolean isNewVersionFound;
    public final String downloadUrl;

    public Version(String version, boolean isNewVersionFound, String downloadUrl) {
      this.version = version;
      this.isNewVersionFound = isNewVersionFound;
      this.downloadUrl = downloadUrl;
    }
  }

}
