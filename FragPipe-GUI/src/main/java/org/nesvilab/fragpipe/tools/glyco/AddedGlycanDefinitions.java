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

package org.nesvilab.fragpipe.tools.glyco;

import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_MODS_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.GLYCAN_RESIDUES_NAME;
import static org.nesvilab.fragpipe.tools.glyco.GlycoMassLoader.OXONIUM_IONS_NAME;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import org.nesvilab.fragpipe.tabs.TabGlyco;
import org.nesvilab.utils.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import umich.ms.glyco.GlycanMod;
import umich.ms.glyco.GlycanParser;
import umich.ms.glyco.GlycanResidue;

/**
 * Glycan residue, modification, and oxonium ion definitions that are not among the built-in defaults
 * (the copies in {@link TabGlyco#backupFilesFolder}), carried in workflow files as {@code glyco.added_*}
 * properties. A result's fragpipe.workflow then records the definitions its search used for tools that
 * run on it outside FragPipe (e.g. FragViz), and loading that workflow puts them back into the internal
 * definition files.
 * <p>
 * Each property holds one entry per non-default table line, in the table file's column order: fields
 * separated by tabs, entries by {@code ;}. Residues and mods are compared after parsing, so a table
 * re-saved by the definitions editor (which reformats every line) does not count as changed; oxonium
 * ions are compared line by line, ignoring whitespace around fields and how numbers and true/false are
 * written, so a table re-saved by the editor or edited by hand matches its default too.
 */
public final class AddedGlycanDefinitions {

  private static final Logger log = LoggerFactory.getLogger(AddedGlycanDefinitions.class);

  public static final String PROP_ADDED_RESIDUES = "glyco.added_glycan_residues";
  public static final String PROP_ADDED_MODS = "glyco.added_glycan_mods";
  public static final String PROP_ADDED_OXONIUM_IONS = "glyco.added_oxonium_ions";
  static final String ENTRY_SEPARATOR = ";";
  static final String BACKUP_PREFIX = "backup_";

  private AddedGlycanDefinitions() {
  }

  /**
   * Workflow properties for each definition table in {@code glycanDbDir} that has entries not in its
   * built-in default. Empty if every table matches its default. A table that cannot be read, or whose
   * default copy is missing, is skipped (and logged) rather than failing the workflow save.
   */
  public static Map<String, String> find(Path glycanDbDir) {
    final Map<String, String> props = new TreeMap<>();
    final Path backupDir = glycanDbDir.resolve(TabGlyco.backupFilesFolder);
    final Path residuesFile = glycanDbDir.resolve(GLYCAN_RESIDUES_NAME);
    final Path defaultResiduesFile = backupDir.resolve(BACKUP_PREFIX + GLYCAN_RESIDUES_NAME);
    final Path modsFile = glycanDbDir.resolve(GLYCAN_MODS_NAME);
    final Path defaultModsFile = backupDir.resolve(BACKUP_PREFIX + GLYCAN_MODS_NAME);
    final Path oxoniumFile = glycanDbDir.resolve(OXONIUM_IONS_NAME);
    final Path defaultOxoniumFile = backupDir.resolve(BACKUP_PREFIX + OXONIUM_IONS_NAME);

    // mods are parsed against the residues of their own table set, so a mod requiring a residue that
    // only the current residues table defines still parses
    HashMap<String, GlycanResidue> residues = null;
    HashMap<String, GlycanResidue> defaultResidues = null;
    if (canCompare(residuesFile, defaultResiduesFile)) {
      try {
        residues = GlycanParser.parseGlycoResiduesDB(residuesFile.toString());
        defaultResidues = GlycanParser.parseGlycoResiduesDB(defaultResiduesFile.toString());
        putIfAny(props, PROP_ADDED_RESIDUES, added(residueEntries(residues).values(), residueEntries(defaultResidues).values()));
      } catch (RuntimeException ex) {
        log.error("Could not compare glycan residue definitions to the defaults", ex);
        residues = null;
      }
    }

    if (residues != null && canCompare(modsFile, defaultModsFile)) {
      try {
        HashMap<String, GlycanMod> mods = GlycanParser.parseGlycoModsDB(modsFile.toString(), residues.size(), residues);
        HashMap<String, GlycanMod> defaultMods = GlycanParser.parseGlycoModsDB(defaultModsFile.toString(), defaultResidues.size(), defaultResidues);
        putIfAny(props, PROP_ADDED_MODS, added(modEntries(mods).values(), modEntries(defaultMods).values()));
      } catch (RuntimeException ex) {
        log.error("Could not compare glycan modification definitions to the defaults", ex);
      }
    }

    if (canCompare(oxoniumFile, defaultOxoniumFile)) {
      try {
        putIfAny(props, PROP_ADDED_OXONIUM_IONS, added(oxoniumEntries(readLines(oxoniumFile)).values(), oxoniumEntries(readLines(defaultOxoniumFile)).values()));
      } catch (IOException | RuntimeException ex) {
        log.error("Could not compare oxonium ion definitions to the defaults", ex);
      }
    }
    return props;
  }

  /**
   * Merge the {@code glyco.added_*} entries in {@code props} into the definition files in
   * {@code glycanDbDir}. An entry replaces the table's entry of the same name (for oxonium ions: the same
   * residue requirement, ion composition, and mass adjustment), or is appended if there is none. Tables
   * with nothing to change are not rewritten.
   *
   * @return one human-readable line per entry added or replaced; empty if nothing changed
   */
  public static List<String> importInto(Map<String, String> props, Path glycanDbDir) throws IOException {
    final List<String> changes = new ArrayList<>();
    final Path residuesFile = glycanDbDir.resolve(GLYCAN_RESIDUES_NAME);
    final Path modsFile = glycanDbDir.resolve(GLYCAN_MODS_NAME);
    final Path oxoniumFile = glycanDbDir.resolve(OXONIUM_IONS_NAME);

    // residues first: added mods may require an added residue
    final List<String> residueLines = splitEntries(props.get(PROP_ADDED_RESIDUES));
    if (!residueLines.isEmpty()) {
      LinkedHashMap<String, String> current = residueEntries(GlycanParser.parseGlycoResiduesDB(residuesFile.toString()));
      LinkedHashMap<String, String> added = residueEntries(GlycanParser.parseGlycoResiduesDBStream(toStream(residueLines)));
      warnUnparsed(residueLines, added, "glycan residue");
      if (merge(current, added, "glycan residue", changes)) {
        writeTable(residuesFile, TabGlyco.GLYCAN_RESIDUE_HEADER, current.values());
      }
    }

    final List<String> modLines = splitEntries(props.get(PROP_ADDED_MODS));
    if (!modLines.isEmpty()) {
      HashMap<String, GlycanResidue> residues = GlycanParser.parseGlycoResiduesDB(residuesFile.toString());
      LinkedHashMap<String, String> current = modEntries(GlycanParser.parseGlycoModsDB(modsFile.toString(), residues.size(), residues));
      LinkedHashMap<String, String> added = modEntries(GlycanParser.parseGlycoModsDBStream(toStream(modLines), residues.size(), residues));
      warnUnparsed(modLines, added, "glycan modification");
      if (merge(current, added, "glycan modification", changes)) {
        writeTable(modsFile, TabGlyco.GLYCAN_MOD_HEADER, current.values());
      }
    }

    // oxonium ions are merged line by line, keeping the file's header and every untouched line as written
    final List<String> oxoniumLines = splitEntries(props.get(PROP_ADDED_OXONIUM_IONS));
    if (!oxoniumLines.isEmpty()) {
      final List<String> lines = readLines(oxoniumFile);
      final LinkedHashMap<String, Integer> lineIndexByKey = new LinkedHashMap<>();
      for (int i = 0; i < lines.size(); i++) {
        String key = oxoniumKey(normalizeOxoniumLine(lines.get(i)));
        if (key != null) {
          lineIndexByKey.putIfAbsent(key, i);
        }
      }
      boolean changed = false;
      for (String entry : oxoniumLines) {
        String normalized = normalizeOxoniumLine(entry);
        String key = oxoniumKey(normalized);
        if (key == null) {
          log.warn("Skipping oxonium ion definition from workflow that has too few fields: {}", entry);
          continue;
        }
        Integer index = lineIndexByKey.get(key);
        if (index == null) {
          lineIndexByKey.put(key, lines.size());
          lines.add(normalized);
          changes.add("Added oxonium ion " + describeOxonium(normalized));
          changed = true;
        } else if (!normalizeOxoniumLine(lines.get(index)).equals(normalized)) {
          lines.set(index, normalized);
          changes.add("Replaced oxonium ion " + describeOxonium(normalized));
          changed = true;
        }
      }
      if (changed) {
        Files.write(oxoniumFile, lines, StandardCharsets.UTF_8);
      }
    }
    return changes;
  }

  /** Residue name to its table line, in table order. Lines the parser rejected (no name) are dropped. */
  static LinkedHashMap<String, String> residueEntries(Map<String, GlycanResidue> residues) {
    LinkedHashMap<String, String> entries = new LinkedHashMap<>();
    residues.values().stream().filter(r -> r.name != null).sorted()
        .forEach(r -> entries.put(r.name, stripTrailingTabs(r.printToDatabaseFile())));
    return entries;
  }

  /** Mod name to its table line, in table order. Lines the parser rejected (no name) are dropped. */
  static LinkedHashMap<String, String> modEntries(Map<String, GlycanMod> mods) {
    LinkedHashMap<String, String> entries = new LinkedHashMap<>();
    mods.values().stream().filter(m -> m.name != null).sorted()
        .forEach(m -> entries.put(m.name, stripTrailingTabs(m.printToDatabase())));
    return entries;
  }

  /** Oxonium ion key to its normalized table line, in table order. Header, blank, and malformed lines are dropped. */
  static LinkedHashMap<String, String> oxoniumEntries(List<String> lines) {
    LinkedHashMap<String, String> entries = new LinkedHashMap<>();
    for (String line : lines) {
      String normalized = normalizeOxoniumLine(line);
      String key = oxoniumKey(normalized);
      if (key != null) {
        entries.putIfAbsent(key, normalized);
      }
    }
    return entries;
  }

  /**
   * Trim every field and drop trailing empty ones (the parser ignores those too, since it splits with
   * {@code String.split}). The mass adjustment is written without trailing zeros and a true/false field
   * in upper case, as {@link OxoniumIonDefinition#toLine()} writes them. Header and blank lines become empty.
   */
  static String normalizeOxoniumLine(String line) {
    if (line.trim().isEmpty() || line.startsWith("#")) {
      return "";
    }
    String[] fields = line.split("\t");
    int n = fields.length;
    for (int i = 0; i < n; i++) {
      fields[i] = fields[i].trim();
      if (i == 2 && GlycanDefinition.parseDouble(fields[i]) != null) {
        fields[i] = OxoniumIonDefinition.formatNumber(GlycanDefinition.parseDouble(fields[i]));
      } else if (i > 2 && (fields[i].equalsIgnoreCase("true") || fields[i].equalsIgnoreCase("false"))) {
        fields[i] = fields[i].toUpperCase(Locale.ROOT);
      }
    }
    while (n > 0 && fields[n - 1].isEmpty()) {
      n--;
    }
    return String.join("\t", Arrays.copyOf(fields, n));
  }

  /** Residue requirement, ion composition, and mass adjustment: what identifies an oxonium ion. Null if the line has fewer fields. */
  static String oxoniumKey(String normalizedLine) {
    String[] fields = normalizedLine.split("\t");
    if (fields.length < 3) {
      return null;
    }
    return fields[0] + "\t" + fields[1] + "\t" + fields[2];
  }

  /**
   * Put every {@code added} entry into {@code current}: replacing the entry with the same key in place,
   * or appending it. Records each change in {@code changes}.
   *
   * @return true if {@code current} changed
   */
  private static boolean merge(LinkedHashMap<String, String> current, LinkedHashMap<String, String> added, String what, List<String> changes) {
    boolean changed = false;
    for (Map.Entry<String, String> e : added.entrySet()) {
      String existing = current.put(e.getKey(), e.getValue());
      if (existing == null) {
        changes.add("Added " + what + " " + e.getKey());
        changed = true;
      } else if (!existing.equals(e.getValue())) {
        changes.add("Replaced " + what + " " + e.getKey());
        changed = true;
      }
    }
    return changed;
  }

  /** Entries of {@code current} that {@code defaults} does not contain verbatim, in order. */
  private static List<String> added(Iterable<String> current, Iterable<String> defaults) {
    Set<String> defaultSet = new LinkedHashSet<>();
    defaults.forEach(defaultSet::add);
    List<String> added = new ArrayList<>();
    for (String entry : current) {
      if (!defaultSet.contains(entry)) {
        added.add(entry);
      }
    }
    return added;
  }

  private static void putIfAny(Map<String, String> props, String key, List<String> entries) {
    if (!entries.isEmpty()) {
      props.put(key, String.join(ENTRY_SEPARATOR, entries));
    }
  }

  private static boolean canCompare(Path current, Path defaults) {
    if (!Files.exists(current)) {
      log.warn("Glycan definitions file not found: {}", current);
      return false;
    }
    if (!Files.exists(defaults)) {
      log.warn("Default glycan definitions file not found, cannot tell which definitions were added: {}", defaults);
      return false;
    }
    return true;
  }

  static List<String> splitEntries(String value) {
    List<String> entries = new ArrayList<>();
    if (StringUtils.isBlank(value)) {
      return entries;
    }
    for (String entry : value.split(ENTRY_SEPARATOR)) {
      if (!entry.trim().isEmpty()) {
        entries.add(entry.trim());
      }
    }
    return entries;
  }

  private static void warnUnparsed(List<String> entries, Map<String, String> parsed, String what) {
    if (parsed.size() < entries.size()) {
      log.warn("Some {} definitions from the workflow could not be read and were skipped: {}", what, String.join(ENTRY_SEPARATOR, entries));
    }
  }

  private static String describeOxonium(String normalizedLine) {
    String[] fields = normalizedLine.split("\t");
    return String.format("%s for %s (mass adjustment %s)", fields[1], fields[0], fields[2]);
  }

  private static String stripTrailingTabs(String s) {
    int end = s.length();
    while (end > 0 && s.charAt(end - 1) == '\t') {
      end--;
    }
    return s.substring(0, end);
  }

  private static ByteArrayInputStream toStream(List<String> entries) {
    return new ByteArrayInputStream(String.join("\n", entries).getBytes(StandardCharsets.UTF_8));
  }

  private static List<String> readLines(Path file) throws IOException {
    return new ArrayList<>(Files.readAllLines(file, StandardCharsets.UTF_8));
  }

  private static void writeTable(Path file, String header, Iterable<String> lines) throws IOException {
    List<String> output = new ArrayList<>();
    output.add(header);
    lines.forEach(output::add);
    Files.write(file, output, StandardCharsets.UTF_8);
  }
}
