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

import com.google.common.collect.Table;
import com.google.common.collect.TreeBasedTable;
import umich.ms.fileio.filetypes.unimod.UnimodOboReader;
import umich.ms.fileio.filetypes.unimod.UnimodOboReader.Precursor;

import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.util.*;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static org.nesvilab.fragpipe.cmd.CmdDiann.labelPattern;
import static org.nesvilab.fragpipe.cmd.ToolingUtils.UNIMOD_OBO;
import static org.nesvilab.fragpipe.cmd.ToolingUtils.getUnimodOboPath;

public class Propagation {

  private static final Pattern pattern = Pattern.compile("([ncA-Z]+):([\\d.-]+)");
  /** An {@code Assigned Modifications} entry: {@code N-term(42.0106)}, or position, residue and mass as in {@code 6H(4.9735)}. */
  private static final Pattern assignedModPattern = Pattern.compile("N-term\\(([\\d.-]+)\\)|(\\d+)([A-Z])\\(([\\d.-]+)\\)");
  /** A modification token in a report's modified sequence, as {@link Precursor} reads one. */
  private static final Pattern modTokenPattern = Pattern.compile("\\(([^()]+)\\)");
  /** Two or more modification tokens stacked on one site, e.g. {@code (UniMod:385)(UniMod:4)}. */
  private static final Pattern stackedModTokensPattern = Pattern.compile("(?:\\([^()]+\\)){2,}");
  /**
   * A summed site closer to zero than this is unmodified on both sides. {@link Precursor} keys a mass to two decimals and
   * drops a zero one, and cancelling mods (+57.0215 and -57.0214) leave float noise that is neither.
   */
  private static final float ZERO_MASS = 1e-3f;

  /**
   * How far a report's modification mass can sit from the mass psm.tsv searched it as: FragSpecLib
   * swaps a searched mass for the closest UniMod entry within 0.02 Da (its
   * {@code --max-delta-unimod} default, which FragPipe does not override).
   */
  static final double SEARCHED_MASS_TOLERANCE = 0.02;

  private final UnimodOboReader unimodOboReader;
  private final Map<String, Float> diannLabelMassMap = new HashMap<>();


  public static void main(String[] args) {
    Locale.setDefault(Locale.US);
    long startTime = System.nanoTime();

    Path wd = Paths.get(args[0].trim());
    String lightString = args[1].trim();
    String mediumString = args[2].trim();
    String heavyString = args[3].trim();

    if (lightString.contentEquals("-")) {
      lightString = "";
    }
    if (mediumString.contentEquals("-")) {
      mediumString = "";
    }
    if (heavyString.contentEquals("-")) {
      heavyString = "";
    }

    Path psmPath = null;

    try {
      List<Path> tt = Files.walk(wd).filter(Files::isRegularFile).filter(path -> path.getFileName().toString().equals("psm.tsv")).collect(Collectors.toList());
      if (tt.isEmpty()) {
        System.out.println("Could not find psm.tsv in " + wd);
        System.exit(0);
      } else if (tt.size() > 1) {
        System.out.println("Found more than one psm.tsv in " + wd + " but the DIA workflow should only have one,");
        System.exit(0);
      } else {
        psmPath = tt.get(0);
      }

      Propagation propagation = new Propagation(lightString, mediumString, heavyString);
      propagation.propagate(psmPath, wd.resolve("dia-quant-output"));
    } catch (Exception ex) {
      ex.printStackTrace();
      System.exit(1);
    }

    System.out.printf("Done in %.2f seconds.\n", (System.nanoTime() - startTime) * 1e-9);
  }

  public Propagation(String lightString, String mediumString, String heavyString) throws Exception {
    Path unimodPath = getUnimodOboPath(UNIMOD_OBO);
    unimodOboReader = new UnimodOboReader(unimodPath);

    if (lightString != null && !lightString.isEmpty()) {
      convertLabelString("L", lightString, diannLabelMassMap);
    }
    if (mediumString != null && !mediumString.isEmpty()) {
      convertLabelString("M", mediumString, diannLabelMassMap);
    }
    if (heavyString != null && !heavyString.isEmpty()) {
      convertLabelString("H", heavyString, diannLabelMassMap);
    }
  }

  public void propagate(Path psm_path, Path diann_directory) throws Exception {
    TreeBasedTable<Precursor, String, LocalizedPeptide> precursorModificationLocalizationTable = TreeBasedTable.create();
    Map<String, String[]> precursorProteinGeneMap = new HashMap<>();
    Map<String, String[]> proteinIdEntryDescMap = new HashMap<>();
    Map<Character, NavigableMap<Double, String>> searchedMasses = new HashMap<>();

    int scanNameColumnIdx = -1;
    int peptideColumnIdx = -1;
    int assignedModificationsColumnIdx = -1;
    int chargeColumnIdx = -1;
    int proteinColumnIdx = -1;
    int geneColumnIdx = -1;
    int mappedProteinsColumnIdx = -1;
    int mappedGenesColumnIdx = -1;
    int entryNameColumnIdx = -1;
    int proteinDescriptionColumnIdx = -1;
    int proteinIdColumnIdx = -1;
    Map<String, Integer> modificationColumnIdxMap = new TreeMap<>();

    String line;
    BufferedReader reader = Files.newBufferedReader(psm_path);
    while ((line = reader.readLine()) != null) {
      line = line.trim();
      if (line.isEmpty()) {
        continue;
      }

      String[] parts = line.split("\t");
      if (line.startsWith("Spectrum\tSpectrum File\t")) {
        for (int i = 0; i < parts.length; ++i) {
          if (parts[i].trim().contentEquals("Spectrum")) {
            scanNameColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Peptide")) {
            peptideColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Assigned Modifications")) {
            assignedModificationsColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Charge") || parts[i].trim().contentEquals("Precursor.Charge")) {
            chargeColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Protein")) {
            proteinColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Gene")) {
            geneColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Mapped Proteins")) {
            mappedProteinsColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Mapped Genes")) {
            mappedGenesColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Entry Name")) {
            entryNameColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Protein Description")) {
            proteinDescriptionColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Protein ID")) {
            proteinIdColumnIdx = i;
          } else {
            Matcher matcher = pattern.matcher(parts[i].trim());
            if (matcher.matches()) {
              modificationColumnIdxMap.put(parts[i].trim(), i);
            }
          }
        }
      } else {
        if (scanNameColumnIdx < 0 ||
            peptideColumnIdx < 0 ||
            assignedModificationsColumnIdx < 0 ||
            chargeColumnIdx < 0 ||
            proteinColumnIdx < 0 ||
            geneColumnIdx < 0 ||
            mappedProteinsColumnIdx < 0 ||
            mappedGenesColumnIdx < 0) {
          System.err.println("Missing column in " + psm_path + ": " + line);
          System.exit(1);
        }

        Precursor precursor = unimodOboReader.convertPrecursor(parts[peptideColumnIdx].trim(), sumModificationsPerPosition(parts[assignedModificationsColumnIdx].trim()), Integer.parseInt(parts[chargeColumnIdx]));
        collectSearchedMasses(parts[assignedModificationsColumnIdx], searchedMasses);

        for (Map.Entry<String, Integer> e : modificationColumnIdxMap.entrySet()) {
          // A PSM without this modification leaves the column empty, and split() drops trailing
          // empty fields, so a row can be shorter than the header. Same guard the protein and
          // gene columns below already carry.
          if (e.getValue() >= parts.length || parts[e.getValue()].trim().isEmpty()) {
            continue;
          }
          LocalizedPeptide localizedPeptide1 = new LocalizedPeptide(parts[e.getValue()].trim(), parts[scanNameColumnIdx].trim(), 0.75f); // Use 0.75 to get the number of confidently localized sites
          LocalizedPeptide localizedPeptide2 = precursorModificationLocalizationTable.get(precursor, e.getKey());
          if (localizedPeptide2 == null || localizedPeptide2.compareTo(localizedPeptide1) < 0) {
            precursorModificationLocalizationTable.put(precursor, e.getKey(), localizedPeptide1);
          }
        }

        Set<String> allMappedProteins = new TreeSet<>();
        if (parts.length > proteinColumnIdx && !parts[proteinColumnIdx].trim().isEmpty()) {
          allMappedProteins.add(parts[proteinColumnIdx].trim());
        }
        if (parts.length > mappedProteinsColumnIdx && !parts[mappedProteinsColumnIdx].trim().isEmpty()) {
          for (String s : parts[mappedProteinsColumnIdx].trim().split(",")) {
            allMappedProteins.add(s.trim());
          }
        }
        String allMappedProteinsStr = String.join(",", allMappedProteins);

        Set<String> allMappedGenes = new TreeSet<>();
        if (parts.length > geneColumnIdx && !parts[geneColumnIdx].trim().isEmpty()) {
          allMappedGenes.add(parts[geneColumnIdx].trim());
        }
        if (parts.length > mappedGenesColumnIdx && !parts[mappedGenesColumnIdx].trim().isEmpty()) {
          for (String s : parts[mappedGenesColumnIdx].trim().split(",")) {
            allMappedGenes.add(s.trim());
          }
        }
        String allMappedGenesStr = String.join(",", allMappedGenes);

        String entryName = "";
        if (entryNameColumnIdx >= 0 && parts.length > entryNameColumnIdx && !parts[entryNameColumnIdx].trim().isEmpty()) {
          entryName = parts[entryNameColumnIdx].trim();
        }

        String proteinDescription = "";
        if (proteinDescriptionColumnIdx >= 0 && parts.length > proteinDescriptionColumnIdx && !parts[proteinDescriptionColumnIdx].trim().isEmpty()) {
          proteinDescription = parts[proteinDescriptionColumnIdx].trim();
        }

        if (proteinIdColumnIdx >= 0 && parts.length > proteinIdColumnIdx) {
          String proteinId = parts[proteinIdColumnIdx].trim();
          String[] existing = proteinIdEntryDescMap.get(proteinId);
          if (existing == null) {
            proteinIdEntryDescMap.put(proteinId, new String[]{entryName, proteinDescription});
          } else {
            if (!existing[0].contentEquals(entryName)) {
              System.err.println("Inconsistent Entry Name for protein " + proteinId + " in " + psm_path + ": " + existing[0] + " vs " + entryName);
            }
            if (!existing[1].contentEquals(proteinDescription)) {
              System.err.println("Inconsistent Protein Description for protein " + proteinId + " in " + psm_path + ": " + existing[1] + " vs " + proteinDescription);
            }
          }
        }

        String[] ss = precursorProteinGeneMap.get(precursor.getSequence());
        if (ss == null) {
          precursorProteinGeneMap.put(precursor.getSequence(), new String[]{allMappedProteinsStr, allMappedGenesStr});
        } else {
          if (!ss[0].contentEquals(allMappedProteinsStr) || !ss[1].contentEquals(allMappedGenesStr)) {
            System.err.println("Inconsistent protein or gene mapping for sequence " + precursor.getSequence() + " in " + psm_path + ": " +
                    ss[0] + " vs " + allMappedProteinsStr + ", " + ss[1] + " vs " + allMappedGenesStr);
          }
        }
      }
    }
    reader.close();

    String[] modificationArray = null;
    if (!precursorModificationLocalizationTable.isEmpty()) {
      modificationArray = precursorModificationLocalizationTable.columnKeySet().toArray(new String[0]);
    }

    Path p = diann_directory.resolve("report.tsv");
    if (Files.exists(p) && Files.isReadable(p)) {
      editReport(p, precursorModificationLocalizationTable, modificationArray, precursorProteinGeneMap, proteinIdEntryDescMap, searchedMasses, 1);
    }

    p = diann_directory.resolve("report.pr_matrix.tsv");
    if (Files.exists(p) && Files.isReadable(p)) {
      editReport(p, precursorModificationLocalizationTable, modificationArray, precursorProteinGeneMap, proteinIdEntryDescMap, searchedMasses, 2);
    }

    p = diann_directory.resolve("report.pg_matrix.tsv");
    if (Files.exists(p) && Files.isReadable(p)) {
      editPgMatrix(p, proteinIdEntryDescMap);
    }
  }

  private void editReport(Path p, Table<Precursor, String, LocalizedPeptide> precursorModificationLocalizationTable, String[] modificationArray, Map<String, String[]> precursorProteinGeneMap, Map<String, String[]> proteinIdEntryDescMap, Map<Character, NavigableMap<Double, String>> searchedMasses, int type) throws Exception {
    String s = "";
    if (type == 1) {
      s = "report2.tsv";
    } else if (type == 2) {
      s = "report.pr_matrix2.tsv";
    }
    Path p2 = p.toAbsolutePath().getParent().resolve(s);

    int strippedSequenceColumnIdx = -1;
    int modifiedSequenceColumnIdx = -1;
    int chargeColumnIdx = -1;
    int proteinIdsColumnIdx = -1;
    int proteinNamesColumnIdx = -1;
    int firstProteinDescriptionColumnIdx = -1;

    String line;
    String[] columnArray = null;
    BufferedWriter writer = Files.newBufferedWriter(p2);
    BufferedReader reader = Files.newBufferedReader(p);
    while ((line = reader.readLine()) != null) {
      line = line.trim();
      if (line.isEmpty()) {
        continue;
      }

      String[] parts = line.split("\t");
      if (line.contains("Protein.Group") && line.contains("Protein.Ids")) {
        for (int i = 0; i < parts.length; ++i) {
          if (parts[i].trim().contentEquals("Stripped.Sequence")) {
            strippedSequenceColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Modified.Sequence")) {
            modifiedSequenceColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Precursor.Charge")) {
            chargeColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Protein.Ids")) {
            proteinIdsColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Protein.Names")) {
            proteinNamesColumnIdx = i;
          } else if (parts[i].trim().contentEquals("First.Protein.Description")) {
            firstProteinDescriptionColumnIdx = i;
          }
        }

        columnArray = new String[parts.length];
        System.arraycopy(parts, 0, columnArray, 0, parts.length);

        writer.write(line);
        writer.write("\tAll Mapped Proteins\tAll Mapped Genes");

        if (!precursorModificationLocalizationTable.isEmpty() && modificationArray != null) {
          for (String modification : modificationArray) {
            writer.write("\t");
            writer.write(modification);
            writer.write("\t");
            writer.write(modification + " Best Localization");
            writer.write("\t");
            writer.write(modification + " Best Scan");
          }
        }

        writer.write("\n");
      } else {
        if (strippedSequenceColumnIdx < 0 || modifiedSequenceColumnIdx < 0 || chargeColumnIdx < 0) {
          System.err.printf("Missing %s, %s, or %s in %s.", "Stripped.Sequence", "Modified.Sequence", "Charge", p);
          System.exit(1);
        }

        // Make sure that all rows have the same number of columns.
        Arrays.fill(columnArray, "");
        System.arraycopy(parts, 0, columnArray, 0, parts.length);

        Precursor precursor = null;
        try {
          precursor = new Precursor(sumStackedModifications(toSearchedMasses(stripTerminalModMarker(parts[modifiedSequenceColumnIdx]), searchedMasses, unimodOboReader.unimodMassMap), unimodOboReader.unimodMassMap, diannLabelMassMap),
              parts[strippedSequenceColumnIdx].length(),
              Integer.parseInt(parts[chargeColumnIdx]),
              unimodOboReader.unimodMassMap,
              diannLabelMassMap);
        } catch (NumberFormatException e) {
          System.out.println("Skipping propagation.");
          reader.close();
          writer.close();
          Files.deleteIfExists(p2);
          return;
        } catch (Exception e) {
          System.err.println("Something was wrong with the file " + p.toAbsolutePath() + "; line: " + line);
          e.printStackTrace();
          System.exit(1);
        }

        String[] ss = precursorProteinGeneMap.get(precursor.getSequence());

        if (proteinIdsColumnIdx >= 0) {
          String proteinId = columnArray[proteinIdsColumnIdx].trim();
          if (!proteinId.isEmpty()) {
            String[] ed = proteinIdEntryDescMap.get(proteinId);
            if (ed != null) {
              if (proteinNamesColumnIdx >= 0 && !ed[0].isEmpty()) {
                columnArray[proteinNamesColumnIdx] = ed[0];
              }
              if (firstProteinDescriptionColumnIdx >= 0 && !ed[1].isEmpty()) {
                columnArray[firstProteinDescriptionColumnIdx] = ed[1];
              }
            }
          }
        }

        writer.write(String.join("\t", columnArray));

        if (ss == null) {
          writer.write("\t\t");
        } else {
          writer.write("\t");
          writer.write(ss[0]);
          writer.write("\t");
          writer.write(ss[1]);
        }

        if (!precursorModificationLocalizationTable.isEmpty() && modificationArray != null) {
          Map<String, LocalizedPeptide> tt = precursorModificationLocalizationTable.row(precursor);
          if (tt.isEmpty()) {
            for (int i = 0; i < modificationArray.length; ++i) {
              writer.write("\t\t\t");
            }
          } else {
            for (String modification : modificationArray) {
              writer.write("\t");
              LocalizedPeptide localizedPeptide = tt.get(modification);
              if (localizedPeptide == null) {
                writer.write("\t\t");
              } else {
                writer.write(localizedPeptide.localizedPeptide);
                writer.write("\t");
                writer.write(String.valueOf(localizedPeptide.getBestLocalization()));
                writer.write("\t");
                writer.write(localizedPeptide.scanName);
              }
            }
          }
        }

        writer.write("\n");
      }
    }

    reader.close();
    writer.close();

    Files.move(p2, p, StandardCopyOption.REPLACE_EXISTING);
  }

  private void editPgMatrix(Path p, Map<String, String[]> proteinIdEntryDescMap) throws Exception {
    Path p2 = p.toAbsolutePath().getParent().resolve("report.pg_matrix2.tsv");

    int proteinGroupColumnIdx = -1;
    int proteinIdsColumnIdx = -1;
    int proteinNamesColumnIdx = -1;
    int firstProteinDescriptionColumnIdx = -1;

    String line;
    String[] columnArray = null;
    BufferedWriter writer = Files.newBufferedWriter(p2);
    BufferedReader reader = Files.newBufferedReader(p);
    while ((line = reader.readLine()) != null) {
      line = line.trim();
      if (line.isEmpty()) {
        continue;
      }

      String[] parts = line.split("\t");
      if (line.startsWith("Protein.Group\t")) {
        for (int i = 0; i < parts.length; ++i) {
          if (parts[i].trim().contentEquals("Protein.Group")) {
            proteinGroupColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Protein.Ids")) {
            proteinIdsColumnIdx = i;
          } else if (parts[i].trim().contentEquals("Protein.Names")) {
            proteinNamesColumnIdx = i;
          } else if (parts[i].trim().contentEquals("First.Protein.Description")) {
            firstProteinDescriptionColumnIdx = i;
          }
        }

        // DIA-NN 2.x dropped Protein.Ids from report.pg_matrix.tsv. Protein.Group carries the same protein IDs.
        if (proteinIdsColumnIdx < 0) {
          proteinIdsColumnIdx = proteinGroupColumnIdx;
        }

        columnArray = new String[parts.length];
        System.arraycopy(parts, 0, columnArray, 0, parts.length);

        writer.write(line);
        writer.write("\n");
      } else {
        if (proteinIdsColumnIdx < 0) {
          reader.close();
          writer.close();
          Files.deleteIfExists(p2);
          System.err.printf("Missing %s or %s in %s.%n", "Protein.Ids", "Protein.Group", p);
          System.exit(1);
        }

        Arrays.fill(columnArray, "");
        System.arraycopy(parts, 0, columnArray, 0, parts.length);

        String proteinId = columnArray[proteinIdsColumnIdx].trim();
        String[] ed = proteinIdEntryDescMap.get(proteinId);
        if (ed != null) {
          if (proteinNamesColumnIdx >= 0 && !ed[0].isEmpty()) {
            columnArray[proteinNamesColumnIdx] = ed[0];
          }
          if (firstProteinDescriptionColumnIdx >= 0 && !ed[1].isEmpty()) {
            columnArray[firstProteinDescriptionColumnIdx] = ed[1];
          }
        }

        writer.write(String.join("\t", columnArray));
        writer.write("\n");
      }
    }

    reader.close();
    writer.close();

    Files.move(p2, p, StandardCopyOption.REPLACE_EXISTING);
  }

  /**
   * The modified sequence with a leading terminal-modification marker removed.
   * <p>
   * FragPipe runs this step on DIA-NN's reports only ({@code CmdDiann}), and DIA-NN re-renders the
   * sequence in its own notation, with no marker, so this is a no-op for them. It is kept as a
   * tolerance for a report that copies a library's modified sequence unchanged, as FragDIA's does,
   * which this step does not edit: FragSpecLib and FragCast write an N-terminal modification as
   * {@code n(UniMod:1)PEPTIDEK}, the marker the leading {@code n}; an older library may have a
   * {@code _} or a {@code .}, and FragCast 0.6.0 and older wrote no marker. {@link Precursor} only
   * recognises a modification token that opens the string, so with the marker in front it falls
   * through to its residue pattern, reads the {@code U} and {@code M} of {@code UniMod} as two more
   * residues than the stripped sequence has, and overruns its modification array. Left alone that
   * throws, which {@link #editReport}'s catch-all turns into a {@code System.exit(1)} that fails the
   * whole run.
   * <p>
   * Only the parenthesized form is treated: {@code n[+42.0106]} parses without the marker exactly
   * as it does with it, both dropping the mass, so removing the marker there would change nothing.
   */
  static String stripTerminalModMarker(String modifiedSequence) {
    if (modifiedSequence.length() > 1 && modifiedSequence.charAt(1) == '(') {
      final char marker = modifiedSequence.charAt(0);
      if (marker == 'n' || marker == '_' || marker == '.') {
        return modifiedSequence.substring(1);
      }
    }
    return modifiedSequence;
  }

  /**
   * Add each modification mass in a psm.tsv {@code Assigned Modifications} value to
   * {@code searchedMasses}, keyed by site ({@code n} for N-term) and by value, holding the mass as
   * written. That text is what {@link UnimodOboReader#convertPrecursor} parses for the psm.tsv side
   * of the lookup, so {@link #toSearchedMasses} handing the same text to the report side makes the
   * two keys identical. A position listed more than once also adds the summed mass the psm.tsv side
   * keys it by ({@link #sumModificationsPerPosition}), which the library may carry as one UniMod
   * token. C-term is skipped because the report-side {@link Precursor} never reads one.
   */
  static void collectSearchedMasses(String assignedModifications, Map<Character, NavigableMap<Double, String>> searchedMasses) {
    for (String entries : new String[]{assignedModifications, sumModificationsPerPosition(assignedModifications)}) {
      Matcher matcher = assignedModPattern.matcher(entries);
      while (matcher.find()) {
        final char site = matcher.group(1) != null ? 'n' : matcher.group(3).charAt(0);
        final String mass = matcher.group(1) != null ? matcher.group(1) : matcher.group(4);
        searchedMasses.computeIfAbsent(site, k -> new TreeMap<>()).putIfAbsent(Double.parseDouble(mass), mass);
      }
    }
  }

  /**
   * The modified sequence with each modification written as the mass psm.tsv searched it as.
   * <p>
   * FragSpecLib replaces a searched mass with the closest UniMod entry within
   * {@link #SEARCHED_MASS_TOLERANCE}, and {@link Precursor} keys on masses formatted to two
   * decimals, so a library mass that rounds differently never finds its psm.tsv precursor: the FPOP
   * His +4.9735 offset becomes UniMod:1917 at 4.978931, "4.98" against "4.97", and the row loses
   * every localization column, not only the His one. Mapping each token back to the closest mass
   * searched on its residue (or N-term, for a leading token) puts both sides on the same text.
   * <p>
   * A token with no searched mass on its site within the tolerance, a plexDIA label, and an
   * unknown UniMod id are left as they are.
   */
  static String toSearchedMasses(String modifiedSequence, Map<Character, NavigableMap<Double, String>> searchedMasses, Map<String, Float> unimodMassMap) {
    Matcher matcher = modTokenPattern.matcher(modifiedSequence);
    StringBuilder sb = new StringBuilder(modifiedSequence.length());
    int last = 0;
    while (matcher.find()) {
      final char site = siteOf(modifiedSequence, matcher.start());
      final String searched = closestSearchedMass(matcher.group(1), searchedMasses.get(site), unimodMassMap);
      if (searched != null) {
        sb.append(modifiedSequence, last, matcher.start()).append('(').append(searched).append(')');
        last = matcher.end();
      }
    }
    return last == 0 ? modifiedSequence : sb.append(modifiedSequence, last, modifiedSequence.length()).toString();
  }

  /** The site of the modification token at {@code start}, past the tokens stacked before it: a residue, or {@code n}. */
  private static char siteOf(String modifiedSequence, int start) {
    int i = start - 1;
    while (i >= 0 && modifiedSequence.charAt(i) == ')') {
      i = modifiedSequence.lastIndexOf('(', i) - 1;
    }
    return i < 0 ? 'n' : modifiedSequence.charAt(i);
  }

  /**
   * The modified sequence with each run of tokens stacked on one site, e.g. {@code C(-17.0265)(UniMod:4)}, replaced by
   * one token holding their summed mass, or by none when they cancel. {@link Precursor} reads one token per site and
   * overruns its modification array on a second one, which {@link #editReport}'s catch-all turns into a
   * {@code System.exit(1)}. psm.tsv from MSFragger versions that reported a mass offset apart from the fixed mod of its
   * residue lists such a site twice, and {@link #sumModificationsPerPosition} sums it the same way. A plexDIA label
   * counts with its mass in {@code labelMassMap}; a run with an unknown UniMod id or label is left.
   */
  static String sumStackedModifications(String modifiedSequence, Map<String, Float> unimodMassMap, Map<String, Float> labelMassMap) {
    Matcher matcher = stackedModTokensPattern.matcher(modifiedSequence);
    StringBuilder sb = new StringBuilder(modifiedSequence.length());
    while (matcher.find()) {
      Float sum = sumTokenMasses(matcher.group(), unimodMassMap, labelMassMap);
      matcher.appendReplacement(sb, Matcher.quoteReplacement(sum == null ? matcher.group() : siteToken(sum)));
    }
    matcher.appendTail(sb);
    return sb.toString();
  }

  private static Float sumTokenMasses(String tokens, Map<String, Float> unimodMassMap, Map<String, Float> labelMassMap) {
    float sum = 0;
    Matcher matcher = modTokenPattern.matcher(tokens);
    while (matcher.find()) {
      final Double mass = tokenMass(matcher.group(1), unimodMassMap, labelMassMap);
      if (mass == null) {
        return null;
      }
      if (!mass.isNaN()) {
        sum += mass;
      }
    }
    return sum;
  }

  /**
   * The mass of one report token: a UniMod id, a plexDIA label in {@code labelMassMap}, or a number. Null when it cannot be
   * resolved; NaN for a UniMod id that unimod.obo lists without a mass.
   */
  private static Double tokenMass(String token, Map<String, Float> unimodMassMap, Map<String, Float> labelMassMap) {
    if (token.startsWith("UniMod:")) {
      final Float m = unimodMassMap.get(token.toLowerCase());
      return m == null ? null : (double) m;
    }
    if (token.startsWith("label-")) {
      final Float m = labelMassMap.get(token);
      return m == null ? null : (double) m;
    }
    try {
      return Double.parseDouble(token);
    } catch (NumberFormatException e) {
      return null;
    }
  }

  /** One site's summed mass as a token: four decimals, never scientific notation; nothing when the mods cancel. */
  private static String siteToken(float sum) {
    return Math.abs(sum) < ZERO_MASS ? "" : String.format(Locale.ROOT, "(%.4f)", sum);
  }

  /**
   * psm.tsv {@code Assigned Modifications} with the entries of a position that is listed more than once replaced by one
   * entry holding their summed mass, or by none when they cancel, as {@link #sumStackedModifications} sums the report
   * side. Unchanged otherwise.
   */
  static String sumModificationsPerPosition(String assignedModifications) {
    Map<String, Float> sums = new LinkedHashMap<>();
    int entries = 0;
    Matcher matcher = assignedModPattern.matcher(assignedModifications);
    while (matcher.find()) {
      if (matcher.group(1) == null) {
        sums.merge(matcher.group(2) + matcher.group(3), Float.parseFloat(matcher.group(4)), Float::sum);
        ++entries;
      }
    }
    if (sums.size() == entries) {
      return assignedModifications;
    }
    List<String> out = new ArrayList<>();
    for (String entry : assignedModifications.split(",")) {
      final String e = entry.trim();
      final Matcher m = assignedModPattern.matcher(e);
      if (!m.matches() || m.group(1) != null) {
        if (!e.isEmpty()) {
          out.add(e);
        }
      } else {
        final Float sum = sums.remove(m.group(2) + m.group(3));
        if (sum != null && !siteToken(sum).isEmpty()) {
          out.add(m.group(2) + m.group(3) + siteToken(sum));
        }
      }
    }
    return String.join(", ", out);
  }

  private static String closestSearchedMass(String token, NavigableMap<Double, String> searched, Map<String, Float> unimodMassMap) {
    if (searched == null || token.startsWith("label-")) {
      return null;
    }
    final Double mass = tokenMass(token, unimodMassMap, Collections.emptyMap());
    if (mass == null) {
      return null;
    }

    String best = null;
    double bestGap = Double.MAX_VALUE;
    for (Map.Entry<Double, String> e : searched.subMap(mass - SEARCHED_MASS_TOLERANCE, true, mass + SEARCHED_MASS_TOLERANCE, true).entrySet()) {
      final double gap = Math.abs(e.getKey() - mass);
      if (gap < bestGap) {
        bestGap = gap;
        best = e.getValue();
      }
    }
    return best;
  }

  private static void convertLabelString(String label, String inputStr, Map<String, Float> map) {
    Matcher matcher = labelPattern.matcher(inputStr.trim());
    while (matcher.find()) {
      char[] aas = matcher.group(1).toCharArray();
      float modMass = Float.parseFloat(matcher.group(2));
      for (char aa : aas) {
        if (aa == '*') {
          for (char c = 'A'; c < 'Z'; ++c) {
            map.put("label-" + c + "-" + label, modMass);
          }
          map.put("label-n-" + label, modMass);
          map.put("label-c-" + label, modMass);
        } else {
          map.put("label-" + aa + "-" + label, modMass);
        }
      }
    }
  }
}
