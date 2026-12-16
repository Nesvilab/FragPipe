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

package org.nesvilab.fragpipe.util;

import java.io.IOException;
import java.nio.file.FileVisitResult;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.SimpleFileVisitor;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.ArrayList;
import java.util.Collection;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.function.BooleanSupplier;
import java.util.regex.Pattern;
import org.apache.commons.io.FilenameUtils;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracerOutput;

/**
 * The files a run deletes once it has finished: what its tools leave behind and no result needs.
 *
 * <p>Every run that finishes deletes, under the output folder, MSFragger's calibrated spectra
 * (_calibrated.mzML and _calibrated.mzBIN), Philosopher's .meta workspace folders, whole, and the db.bin files of
 * its database, and the temp-psm.tsv and .pair files. MSFragger writes the calibrated spectra next to the file it
 * searched, not in the output folder, so they are deleted there too, by name, for each input of the run: X.raw
 * gives X_calibrated.mzML, and a diaPASEF X.d, searched through diaTracer's X_diatracer.mzML, gives
 * X_diatracer_calibrated.mzML.
 *
 * <p>With "Delete temp files" ticked, a run also deletes, under the output folder, MSFragger's pepXML and pin files
 * and the .tsv files named after a file it searched (X.tsv, or X_diatracer.tsv for a diaPASEF X.d).
 *
 * <p>The inputs of the run are never deleted, though one may sit in the output folder or be named like calibrated
 * spectra, and neither is the mzBIN MSFragger converts an input .d into (X.d gives X.mzBIN), which later runs reuse.
 * Nor is anything a folder under the output folder leads to out of it, as a junction does on Windows.
 */
public final class RunTempFiles {

  /** Philosopher's workspace folder, deleted whole. */
  private static final String PHILOSOPHER_WORKSPACE = ".meta";

  /** Deleted by every run that finishes. */
  private static final List<Pattern> ALWAYS = List.of(
      Pattern.compile(".+_calibrated\\.mzML"),
      Pattern.compile(".+_calibrated\\.mzBIN"),
      Pattern.compile("db\\.bin.*"),
      Pattern.compile(".+temp-psm\\.tsv"),
      Pattern.compile(".+\\.pair"));

  /** Deleted only with "Delete temp files" ticked, and so are the .tsv files named after a file MSFragger searched. */
  private static final List<Pattern> WITH_CHECKBOX = List.of(
      Pattern.compile(".+\\.pepXML"),
      Pattern.compile(".+\\.pin"));

  /** What MSFragger puts after the name of the file it searched, without its extension, for the calibrated spectra. */
  private static final List<String> CALIBRATED = List.of("_calibrated.mzML", "_calibrated.mzBIN");

  private static final String DOT_D = ".d";

  private RunTempFiles() {}

  /**
   * The files and folders to delete, in the order found: those under the output folder, then those next to the
   * inputs. It deletes nothing.
   *
   * @param wd the output folder
   * @param inputs the spectral files of the run, as added to it
   * @param deleteTempFiles whether "Delete temp files" is ticked
   * @param stop whether to stop looking, as when the run is stopped; what was found by then is returned
   */
  public static List<Path> find(Path wd, Collection<Path> inputs, boolean deleteTempFiles, BooleanSupplier stop)
      throws IOException {
    // MSFragger and diaTracer write next to the path they are given, not next to where a link leads, so the files
    // MSFragger may have searched are spelled as given: one per input, or two for a .d. What is kept is held by real
    // path, as an input may be reached by another spelling.
    final List<Path> searched = new ArrayList<>();
    final Set<Path> kept = new HashSet<>();
    for (Path input : inputs) {
      final Path p = input.toAbsolutePath().normalize();
      final String name = p.getFileName().toString();
      kept.add(real(p));
      searched.add(p);
      if (name.toLowerCase(Locale.ROOT).endsWith(DOT_D)) {
        kept.add(real(p.resolveSibling(name.substring(0, name.length() - DOT_D.length()) + ".mzBIN")));
      }
      if (name.endsWith(DOT_D)) {
        searched.add(DiaTracerOutput.of(p));
      }
    }
    final List<String> tsvSuffixes = new ArrayList<>();
    for (Path f : searched) {
      tsvSuffixes.add(FilenameUtils.getBaseName(f.getFileName().toString()) + ".tsv");
    }

    final Set<Path> found = new LinkedHashSet<>();
    final Set<Path> foundReal = new HashSet<>(); // a file found by two spellings is deleted once
    final Path root = real(wd);
    if (Files.isDirectory(root)) {
      Files.walkFileTree(root, new SimpleFileVisitor<>() {
        @Override
        public FileVisitResult preVisitDirectory(Path dir, BasicFileAttributes attrs) {
          if (stop.getAsBoolean()) {
            return FileVisitResult.TERMINATE;
          }
          if (dir.equals(root)) {
            return FileVisitResult.CONTINUE;
          }
          // Java walks into a Windows junction as into a folder: one that leads out of the output folder is not the
          // run's to clean, and one to a folder above it would have the walk go round. An input .d is kept.
          final Path real = real(dir);
          if (!real.startsWith(root) || kept.contains(real)) {
            return FileVisitResult.SKIP_SUBTREE;
          }
          if (dir.getFileName().toString().equals(PHILOSOPHER_WORKSPACE)) {
            if (foundReal.add(real)) {
              found.add(dir);
            }
            return FileVisitResult.SKIP_SUBTREE;
          }
          return FileVisitResult.CONTINUE;
        }

        @Override
        public FileVisitResult visitFile(Path file, BasicFileAttributes attrs) {
          if (stop.getAsBoolean()) {
            return FileVisitResult.TERMINATE;
          }
          if (isTemp(file.getFileName().toString(), deleteTempFiles, tsvSuffixes)) {
            final Path real = real(file);
            if (!kept.contains(real) && foundReal.add(real)) {
              found.add(file);
            }
          }
          return FileVisitResult.CONTINUE;
        }

        // A file or folder that cannot be read is left as it is.
        @Override
        public FileVisitResult visitFileFailed(Path file, IOException e) {
          return FileVisitResult.CONTINUE;
        }

        @Override
        public FileVisitResult postVisitDirectory(Path dir, IOException e) {
          return FileVisitResult.CONTINUE;
        }
      });
    }

    for (Path f : searched) {
      if (stop.getAsBoolean()) {
        break;
      }
      final String stem = FilenameUtils.removeExtension(f.getFileName().toString());
      for (String suffix : CALIBRATED) {
        final Path calibrated = f.resolveSibling(stem + suffix);
        if (Files.isRegularFile(calibrated, LinkOption.NOFOLLOW_LINKS)) {
          final Path real = real(calibrated);
          if (!kept.contains(real) && foundReal.add(real)) {
            found.add(calibrated);
          }
        }
      }
    }
    return new ArrayList<>(found);
  }

  private static boolean isTemp(String name, boolean deleteTempFiles, List<String> tsvSuffixes) {
    if (matches(ALWAYS, name)) {
      return true;
    }
    if (!deleteTempFiles) {
      return false;
    }
    if (matches(WITH_CHECKBOX, name)) {
      return true;
    }
    if (name.endsWith(".tsv")) {
      for (String suffix : tsvSuffixes) {
        if (name.endsWith(suffix)) {
          return true;
        }
      }
    }
    return false;
  }

  private static boolean matches(List<Pattern> patterns, String name) {
    for (Pattern pattern : patterns) {
      if (pattern.matcher(name).matches()) {
        return true;
      }
    }
    return false;
  }

  /** The path as the file system has it, so that an input reached through another spelling is still told apart. */
  private static Path real(Path p) {
    try {
      return p.toRealPath();
    } catch (IOException e) {
      return p.toAbsolutePath().normalize();
    }
  }
}
