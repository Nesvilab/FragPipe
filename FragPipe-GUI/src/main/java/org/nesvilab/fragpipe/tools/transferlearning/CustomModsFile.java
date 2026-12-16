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

package org.nesvilab.fragpipe.tools.transferlearning;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tools.transferlearning.CustomModsModel.Row;

/**
 * A file of custom modifications, which keeps them for other workflows and runs: comment lines, then one modification
 * per line in the custom modification syntax ({@link CustomModSyntax}), e.g.
 * {@code Man5@N,C(46)H(76)N(2)O(35),,1216.42286}. A line whose first character other than a space is {@code #} is a
 * comment; a semicolon separates modifications as a line break does, so a field's value saved as a file reads too.
 * FragPipe ships one such file, the chemoproteomics probes of {@link #chemoproteomics()}, which the editor's Add
 * chemoproteomics mod menu lists.
 */
public final class CustomModsFile {

  /** The extension the editor saves with. */
  public static final String EXTENSION = "txt";
  /** What starts a comment line. */
  public static final String COMMENT = "#";
  /** The folder of FragPipe's resources that holds the custom modifications it ships. */
  public static final String BUNDLED_DIR = "custom-mods";
  /** The file of the chemoproteomics probes FragPipe ships, in {@link #BUNDLED_DIR}. */
  public static final String CHEMOPROTEOMICS = "chemoproteomics_mods.txt";
  /** Where that file is in FragPipe's folder, as the editor names it to the user. */
  public static final String CHEMOPROTEOMICS_PATH = "resources/" + BUNDLED_DIR + "/" + CHEMOPROTEOMICS;

  private CustomModsFile() {
  }

  /** The lines of the file: the comments, then the entry of each row but the blank ones. */
  public static List<String> lines(List<Row> rows) {
    final List<String> lines = new ArrayList<>();
    lines.add(COMMENT + " FragPipe custom modifications for FragCast, one per line: "
        + "name@sites,composition,loss_composition,mass");
    lines.add(COMMENT + " Sites: residue letters, n or c for the peptide N- or C-terminus, * for all 20 residues. "
        + "Lines starting with " + COMMENT + " are comments.");
    for (Row r : rows) {
      if (!r.isBlank()) {
        lines.add(r.entry());
      }
    }
    return lines;
  }

  public static void write(Path path, List<Row> rows) throws IOException {
    Files.write(path, lines(rows), StandardCharsets.UTF_8);
  }

  /** The field's text of the file's modifications: its entries, separated by semicolons. */
  public static String read(Path path) throws IOException {
    return value(Files.readAllLines(path, StandardCharsets.UTF_8));
  }

  /** New rows of the file's modifications, one per entry, in its order. */
  public static List<Row> readRows(Path path) throws IOException {
    return CustomModsModel.rowsOf(read(path));
  }

  /** The chemoproteomics probes FragPipe ships: {@link #CHEMOPROTEOMICS_PATH} in FragPipe's folder. */
  public static Path chemoproteomics() {
    return FragpipeLocations.get().getDirResources().resolve(BUNDLED_DIR).resolve(CHEMOPROTEOMICS);
  }

  /**
   * The field's text of the lines of a file: their entries, separated by semicolons, the comments, blank lines and a
   * byte order mark left out.
   */
  public static String value(List<String> lines) {
    final List<String> entries = new ArrayList<>();
    for (int i = 0; i < lines.size(); i++) {
      String line = lines.get(i);
      if (i == 0 && line.startsWith("﻿")) {
        line = line.substring(1);
      }
      line = line.strip();
      if (line.isEmpty() || line.startsWith(COMMENT)) {
        continue;
      }
      for (String entry : line.split(";")) {
        if (!entry.isBlank()) {
          entries.add(entry.strip());
        }
      }
    }
    return String.join(";", entries);
  }

  /** Whether the file would read {@code r}'s entry as a comment: its name starts with {@link #COMMENT}. */
  public static boolean readsAsComment(Row r) {
    return !r.isBlank() && r.entry().strip().startsWith(COMMENT);
  }
}
