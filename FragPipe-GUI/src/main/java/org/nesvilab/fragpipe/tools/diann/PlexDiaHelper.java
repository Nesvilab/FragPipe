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

import com.google.common.collect.*;
import com.google.common.primitives.Floats;
import umich.ms.fileio.filetypes.library.Fragment;
import umich.ms.fileio.filetypes.library.LibraryTsv;
import umich.ms.fileio.filetypes.library.Peptide;
import umich.ms.fileio.filetypes.library.Transition;

import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.FileReader;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.*;
import java.util.concurrent.*;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static org.nesvilab.fragpipe.cmd.ToolingUtils.UNIMOD_OBO;
import static org.nesvilab.fragpipe.cmd.ToolingUtils.getUnimodOboPath;
import static umich.ms.fileio.filetypes.library.Utils.*;

/**
 * DIA-NN's plexDIA steps on TSV libraries, each run through {@link #main}:
 * <ul>
 *   <li>The library step, {@code --library <library.tsv> --out <library.tsv>}: the library DIA-NN is given, made
 *   light-only ({@link #generateNewLibrary}).</li>
 *   <li>The report step, {@code --library <library.tsv> --diann-report <report.tsv> --output-dir <folder>}: the
 *   combined label quant tables from DIA-NN's report ({@link #pairAndWriteReport}).</li>
 * </ul>
 * Both take the labels as {@code --light}, {@code --medium} and {@code --heavy}, at least one of them, each as sites
 * and their mass, as K8.014199;R10.008269 or nK140.094963 (n for the N terminus, * for every site), and the number
 * of threads as {@code --threads}.
 */
public class PlexDiaHelper {

  private static final Pattern labelPattern = Pattern.compile("([A-Znc*]+)([\\d.+-]+)");
  static final Pattern tabPattern = Pattern.compile("\\t");

  // LibraryTsv.aaPattern, which batmass-io keeps package-private: how Peptide reads a modified sequence, so that
  // match i is the site of Peptide.modMasses[i].
  private static final Pattern aaPattern = Pattern.compile("([A-Zn])([\\(\\[](UniMod:\\d+)[\\]\\)])?([\\(\\[]([\\d+.-]+)[\\]\\)])?");
  private static final Pattern unimodPattern = Pattern.compile("(?i)UniMod:(\\d+)");
  // A mass token, signed or not, with any digits: [+42.0106], [-0.984], [42.0106].
  private static final Pattern massTokenPattern = Pattern.compile("\\[([+-]?(?:\\d+\\.?\\d*|\\.\\d+))\\]");

  private final int nThreads;
  private final Map<Character, Float> lightAaMassMap;
  private final Map<Character, Float> mediumAaMassMap;
  private final Map<Character, Float> heavyAaMassMap;
  private final Map<String, Float> unimodMassMap;
  private final Table<Float, Character, Integer> massSiteUnimodTable;

  float[] theoModMasses;

  public static void main(String[] args) {
    Locale.setDefault(Locale.US);
    long start = System.nanoTime();

    int nThreads = Runtime.getRuntime().availableProcessors();
    Map<Character, Float> lightAaMassMap = null;
    Map<Character, Float> mediumAaMassMap = null;
    Map<Character, Float> heavyAaMassMap = null;
    Path libraryPath = null;
    Path outputLibraryPath = null;
    Path diannReportPath = null;
    Path outputDirectory = null;

    for (int i = 0; i < args.length; ++i) {
      if (args[i].trim().contentEquals("--threads")) {
        int t = Integer.parseInt(args[++i]);
        if (t > 0) {
          nThreads = t;
        }
      } else if (args[i].trim().contentEquals("--light")) {
        if (!args[i + 1].trim().startsWith("--")) {
          String s = args[++i].trim();
          lightAaMassMap = parseLabel(s);
        }
      } else if (args[i].trim().contentEquals("--medium")) {
        if (!args[i + 1].trim().startsWith("--")) {
          String s = args[++i].trim();
          mediumAaMassMap = parseLabel(s);
        }
      } else if (args[i].trim().contentEquals("--heavy")) {
        if (!args[i + 1].trim().startsWith("--")) {
          String s = args[++i].trim();
          heavyAaMassMap = parseLabel(s);
        }
      } else if (args[i].trim().contentEquals("--library")) {
        libraryPath = Paths.get(args[++i].trim());
      } else if (args[i].trim().contentEquals("--out")) {
        outputLibraryPath = Paths.get(args[++i].trim());
      } else if (args[i].trim().contentEquals("--diann-report")) {
        diannReportPath = Paths.get(args[++i].trim());
      } else if (args[i].trim().contentEquals("--output-dir")) {
        outputDirectory = Paths.get(args[++i].trim());
      }
    }

    if (lightAaMassMap == null && mediumAaMassMap == null && heavyAaMassMap == null) {
      System.err.println("There are no light, medium, or heavy labels.");
      System.exit(1);
    }

    if (libraryPath == null) {
      System.err.println("There is no library path.");
      System.exit(1);
    }

    try {
      PlexDiaHelper plexDiaHelper = new PlexDiaHelper(nThreads, lightAaMassMap, mediumAaMassMap, heavyAaMassMap);

      if (outputLibraryPath != null) {
        plexDiaHelper.generateNewLibrary(libraryPath, outputLibraryPath, true, true, 2);
      } else if (diannReportPath != null && outputDirectory != null) {
        plexDiaHelper.pairAndWriteReport(libraryPath, diannReportPath, outputDirectory);
      }
    } catch (Exception ex) {
      ex.printStackTrace();
      System.exit(1);
    }

    System.out.printf("Done in %.1f s.%n", (System.nanoTime() - start) * 1e-9f);
  }

  private static Map<Character, Float> parseLabel(String inputStr) {
    Map<Character, Float> outputMap = new TreeMap<>();
    Matcher matcher = labelPattern.matcher(inputStr.trim());
    while (matcher.find()) {
      char[] aas = matcher.group(1).toCharArray();
      float modMass = Float.parseFloat(matcher.group(2));
      for (char aa : aas) {
        if (aa == '*') {
          for (int i = 65; i < 91; ++i) {
            outputMap.put((char) i, modMass);
          }
          outputMap.put('n', modMass);
          outputMap.put('c', modMass);
        } else {
          outputMap.put(aa, modMass);
        }
      }
    }

    if (outputMap.isEmpty()) {
      return null;
    } else {
      return outputMap;
    }
  }

  PlexDiaHelper(int nThreads, Map<Character, Float> lightAaMassMap, Map<Character, Float> mediumAaMassMap, Map<Character, Float> heavyAaMassMap) throws Exception {
    this.nThreads = nThreads;
    this.lightAaMassMap = lightAaMassMap;
    this.mediumAaMassMap = mediumAaMassMap;
    this.heavyAaMassMap = heavyAaMassMap;

    LibraryTsv libraryTsv = new LibraryTsv(getUnimodOboPath(UNIMOD_OBO).toString());
    unimodMassMap = libraryTsv.unimodMassMap;
    massSiteUnimodTable = libraryTsv.massSiteUnimodTable;
  }

  /**
   * DIA-NN's plexDIA library {@code outputPath}, written from {@code libraryPath}, a TSV library read by
   * {@link #readTsvLibrary}, in DIA-NN's notation, which marks no terminal modification, as
   * (UniMod:1)PEPTIDEK(UniMod:2), whatever marker the library gives it, with each mass signed with 4 decimals, as
   * [+42.0106], whatever digits the library gives it ({@link #diannSequence}). The precursors whose modified sequence
   * has two modifications on one site are left out, with a warning ({@link LeftOutSequences}).
   *
   * @return in mode 2, what became of the library's precursors, which is printed too; null in mode 1
   * @throws IllegalStateException when no precursor is left to write
   */
  PrecursorCounts generateNewLibrary(Path libraryPath, Path outputPath, boolean removeUnlabeledTransitions, boolean replaceLabelMods, int mode) throws Exception {
    TsvLibrary library = readTsvLibrary(libraryPath);
    library.leftOut().warn(libraryPath, System.out);
    Multimap<String, Transition> transitions = library.transitions();
    correctLabelMasses(library.modMasses());

    PrecursorCounts counts = null;
    if (mode == 1) {
      appendComplementTransitions(transitions);
    } else if (mode == 2) {
      counts = generateLightOnlyTransitions(transitions, removeUnlabeledTransitions);
      counts.leftOut = library.leftOut().precursors;
      counts.read += counts.leftOut;
      counts.print(System.out);
    }

    if (transitions.isEmpty()) {
      long leftOut = library.leftOut().precursors;
      throw noPrecursorsLeft(libraryPath, counts == null ? leftOut : counts.read, leftOut);
    }
    writeLibrary(transitions, outputPath, replaceLabelMods, library.massTokenValues());
    return counts;
  }

  /**
   * Corrects the label masses to the closest of {@code libraryModMasses}, the library's modification masses its
   * peptides were read with, and the labels' own, keeping one of any two that are closer than the threshold
   * ({@code theoModMasses}).
   */
  private void correctLabelMasses(float[] libraryModMasses) {
    Set<Float> modMasses = new HashSet<>(Floats.asList(libraryModMasses));

    if (lightAaMassMap != null) {
      modMasses.addAll(lightAaMassMap.values());
    }
    if (mediumAaMassMap != null) {
      modMasses.addAll(mediumAaMassMap.values());
    }
    if (heavyAaMassMap != null) {
      modMasses.addAll(heavyAaMassMap.values());
    }

    theoModMasses = removeClosedModifications(modMasses);

    if (lightAaMassMap != null) {
      Map<Character, Float> t = new HashMap<>();
      for (Map.Entry<Character, Float> e : lightAaMassMap.entrySet()) {
        t.put(e.getKey(), correctModMass(e.getValue(), theoModMasses));
      }
      lightAaMassMap.putAll(t);
    }

    if (mediumAaMassMap != null) {
      Map<Character, Float> t = new HashMap<>();
      for (Map.Entry<Character, Float> e : mediumAaMassMap.entrySet()) {
        t.put(e.getKey(), correctModMass(e.getValue(), theoModMasses));
      }
      mediumAaMassMap.putAll(t);
    }

    if (heavyAaMassMap != null) {
      Map<Character, Float> t = new HashMap<>();
      for (Map.Entry<Character, Float> e : heavyAaMassMap.entrySet()) {
        t.put(e.getKey(), correctModMass(e.getValue(), theoModMasses));
      }
      heavyAaMassMap.putAll(t);
    }
  }

  private static IllegalStateException noPrecursorsLeft(Path libraryPath, long read, long leftOut) {
    if (read == 0) {
      return new IllegalStateException("The spectral library " + libraryPath + " has no precursors.");
    }
    if (leftOut == read) {
      return new IllegalStateException("No precursors are left for the plexDIA library: each of the " + read + " precursors in " + libraryPath
          + " has two modifications on one site, " + LeftOutSequences.WHY + ".");
    }
    return new IllegalStateException("No precursors are left for the plexDIA library: of the " + read + " precursors in " + libraryPath
        + ", none is light, or medium or heavy with a light form to be converted to. Please check the light, medium and heavy labels against the library's modifications.");
  }

  void pairAndWriteReport(Path libraryPath, Path diannReportPath, Path outputDirectory) throws Exception {
    Set<Float> modMasses = new HashSet<>(Floats.asList(readTsvLibrary(libraryPath).modMasses()));

    if (lightAaMassMap != null) {
      modMasses.addAll(lightAaMassMap.values());
    }
    if (mediumAaMassMap != null) {
      modMasses.addAll(mediumAaMassMap.values());
    }
    if (heavyAaMassMap != null) {
      modMasses.addAll(heavyAaMassMap.values());
    }

    theoModMasses = removeClosedModifications(modMasses);

    Table<String, String, IonEntry> diannTable = HashBasedTable.create();
    Map<String, String[]> sequenceProteinMap = readDiannReport(diannReportPath, diannTable);

    Table<String, String, IonPair> ionRunPairTable = pairIons(diannTable);

    WriteCombinedLabelQuantTables writeCombinedLabelQuantTables = new WriteCombinedLabelQuantTables(lightAaMassMap, mediumAaMassMap, heavyAaMassMap, ionRunPairTable, sequenceProteinMap);
    writeCombinedLabelQuantTables.writeCombinedIonLabelQuant(outputDirectory.resolve("combined_ion_label_quant.tsv"));
    writeCombinedLabelQuantTables.writeCombinedModifiedPeptideLabelQuant(outputDirectory.resolve("combined_modified_peptide_label_quant.tsv"));
    writeCombinedLabelQuantTables.writeCombinedSequenceLabelQuant(outputDirectory.resolve("combined_peptide_label_quant.tsv"));
    writeCombinedLabelQuantTables.writeCombinedProteinLabelQuant(outputDirectory.resolve("combined_protein_label_quant.tsv"));
  }

  private Table<String, String, IonPair> pairIons(Table<String, String, IonEntry> diannTable) throws Exception {
    String[] runArray = diannTable.rowKeySet().toArray(new String[0]);
    ExecutorService executorService = Executors.newFixedThreadPool(nThreads);
    int multi = Math.min(nThreads * 8, runArray.length);
    List<Future<Table<String, String, IonPair>>> futureList = new ArrayList<>(multi);
    for (int i = 0; i < multi; ++i) {
      final int currentThread = i;
      futureList.add(executorService.submit(() -> {
        Table<String, String, IonPair> localTable = HashBasedTable.create();
        int start = (int) ((currentThread * ((long) runArray.length)) / multi);
        int end = (int) (((currentThread + 1) * ((long) runArray.length)) / multi);
        for (int j = start; j < end; ++j) {
          String run = runArray[j];
          Collection<IonEntry> ionEntries = diannTable.row(run).values();
          Map<String, List<IonEntry>> labelFreeIonEntryMap = ionEntries.stream().collect(Collectors.groupingBy(e -> e.labelFreeIonID));
          for (Map.Entry<String, List<IonEntry>> e : labelFreeIonEntryMap.entrySet()) {
            String labelFreeIonID = e.getKey();
            Map<Integer, List<IonEntry>> labelTypeIonEntryMap = e.getValue().stream().collect(Collectors.groupingBy(ee -> ee.labelType));
            IonPair ionPair = null;
            if (labelTypeIonEntryMap.size() == 3) {
              IonEntry[] bestPair = findBestPair(labelTypeIonEntryMap.get(0), labelTypeIonEntryMap.get(1), labelTypeIonEntryMap.get(2));
              ionPair = new IonPair(bestPair[0], bestPair[1], bestPair[2]);
            } else if (labelTypeIonEntryMap.size() == 2) {
              Integer[] keyArray = labelTypeIonEntryMap.keySet().toArray(new Integer[0]);
              IonEntry[] bestPair = findBestPair(labelTypeIonEntryMap.get(keyArray[0]), labelTypeIonEntryMap.get(keyArray[1]));
              if (keyArray[0] == 1 && keyArray[1] == 2) {
                ionPair = new IonPair(bestPair[0], bestPair[1], null);
              } else if (keyArray[0] == 1 && keyArray[1] == 3) {
                ionPair = new IonPair(bestPair[0], null, bestPair[1]);
              } else if (keyArray[0] == 2 && keyArray[1] == 3) {
                ionPair = new IonPair(null, bestPair[0], bestPair[1]);
              }
            } else if (labelTypeIonEntryMap.size() == 1) {
              float tt = 0;
              IonEntry bestIonEntry = null;
              for (IonEntry ionEntry : labelTypeIonEntryMap.values().iterator().next()) {
                if (ionEntry.intensity > tt) {
                  tt = ionEntry.intensity;
                  bestIonEntry = ionEntry;
                }
              }

              Integer[] keyArray = labelTypeIonEntryMap.keySet().toArray(new Integer[0]);
              if (keyArray[0] == 1) {
                ionPair = new IonPair(bestIonEntry, null, null);
              } else if (keyArray[0] == 2) {
                ionPair = new IonPair(null, bestIonEntry, null);
              } else if (keyArray[0] == 3) {
                ionPair = new IonPair(null, null, bestIonEntry);
              }
            }

            if (ionPair != null) {
              IonPair old = localTable.get(run, labelFreeIonID);
              if (old == null || old.getTotalIntensity() < ionPair.getTotalIntensity()) {
                localTable.put(run, labelFreeIonID, ionPair);
              }
            }
          }
        }

        return localTable;
      }));
    }

    Table<String, String, IonPair> ionRunPairTable = TreeBasedTable.create();
    for (Future<Table<String, String, IonPair>> future : futureList) {
      ionRunPairTable.putAll(Tables.transpose(future.get()));
    }

    executorService.shutdown();
    if (!executorService.awaitTermination(10, TimeUnit.SECONDS)) {
      executorService.shutdownNow();
      if (!executorService.awaitTermination(10, TimeUnit.SECONDS)) {
        throw new InterruptedException("Thread pool did not terminate normally.");
      }
    }

    return ionRunPairTable;
  }

  private IonEntry[] findBestPair(List<IonEntry> list1, List<IonEntry> list2, List<IonEntry> list3) {
    float gap = Float.MAX_VALUE;
    float summedIntensity = 0;
    IonEntry[] pickedPair = new IonEntry[3];
    for (IonEntry x : list1) {
      for (IonEntry y : list2) {
        for (IonEntry z : list3) {
          float rtDiff = Math.abs(x.apexRt - y.apexRt) + Math.abs(y.apexRt - z.apexRt) + Math.abs(z.apexRt - x.apexRt);
          float tt = x.intensity + y.intensity + z.intensity;
          if (rtDiff < gap || (rtDiff == gap && tt > summedIntensity)) {
            gap = rtDiff;
            summedIntensity = tt;
            pickedPair[0] = x;
            pickedPair[1] = y;
            pickedPair[2] = z;
          }
        }
      }
    }
    return pickedPair;
  }

  private IonEntry[] findBestPair(List<IonEntry> list1, List<IonEntry> list2) {
    float gap = Float.MAX_VALUE;
    float summedIntensity = 0;
    IonEntry[] pickedPair = new IonEntry[2];
    for (IonEntry x : list1) {
      for (IonEntry y : list2) {
        float rtDiff = Math.abs(x.apexRt - y.apexRt);
        float tt = x.intensity + y.intensity;
        if ((rtDiff < gap) || (rtDiff == gap && tt > summedIntensity)) {
          gap = rtDiff;
          summedIntensity = tt;
          pickedPair[0] = x;
          pickedPair[1] = y;
        }
      }
    }
    return pickedPair;
  }

  private Map<String, Integer> getColumnIndexMap(Path path, String[] header) {
    if(!header[0].contains("Protein.Group") || !header[0].contains("Protein.Ids")) {
      throw new RuntimeException(path.toAbsolutePath() + " does not contains Protein.Group and Protein.Ids columns");
    }

    Map<String, Integer> columnNameToIndex = new HashMap<>();
    for (int i = 0; i < header.length; i++) {
      columnNameToIndex.put(header[i], i);
    }
    return columnNameToIndex;
  }

  private void appendComplementTransitions(Multimap<String, Transition> transitions) {
    Multimap<String, Transition> complementaryTransitions = HashMultimap.create();
    for (Map.Entry<String, Transition> e : transitions.entries()) {
      Transition transition1 = e.getValue();
      Peptide peptide1 = transition1.peptide;
      int labelType = peptide1.detectLabelTypes(lightAaMassMap, mediumAaMassMap, heavyAaMassMap);
      if (labelType == 1) {
        if (mediumAaMassMap != null && lightAaMassMap != null) {
          sub(transitions, peptide1, transition1, complementaryTransitions, lightAaMassMap, mediumAaMassMap);
        }
        if (heavyAaMassMap != null && lightAaMassMap != null) {
          sub(transitions, peptide1, transition1, complementaryTransitions, lightAaMassMap, heavyAaMassMap);
        }
      } else if (labelType == 2) {
        if (mediumAaMassMap != null && lightAaMassMap != null) {
          sub(transitions, peptide1, transition1, complementaryTransitions, mediumAaMassMap, lightAaMassMap);
        }
        if (mediumAaMassMap != null && heavyAaMassMap != null) {
          sub(transitions, peptide1, transition1, complementaryTransitions, mediumAaMassMap, heavyAaMassMap);
        }
      } else if (labelType == 3) {
        if (heavyAaMassMap != null && lightAaMassMap != null) {
          sub(transitions, peptide1, transition1, complementaryTransitions, heavyAaMassMap, lightAaMassMap);
        }
        if (heavyAaMassMap != null && mediumAaMassMap != null) {
          sub(transitions, peptide1, transition1, complementaryTransitions, heavyAaMassMap, mediumAaMassMap);
        }
      }
    }
    transitions.putAll(complementaryTransitions);
  }

  private PrecursorCounts generateLightOnlyTransitions(Multimap<String, Transition> transitions, boolean removeUnlabeledTransitions) { // remove heavy precursors and append light precursors if there are only heavy ones
    // assume that the light label always exist. Generate light precursors for all medium and heavy ones
    // The counts are by precursor, the key of transitions: a modified sequence with its C-terminal modification,
    // and charge. Converted counts the medium and heavy precursors converted. sub() converts each whose light form
    // the library lacks, so a medium and a heavy one with the same light form both are, into one light precursor
    // written with the fragments of both: written is then less than light plus converted.
    PrecursorCounts counts = new PrecursorCounts();
    counts.read = transitions.keySet().size();
    counts.unlabelledAndMixedKept = !removeUnlabeledTransitions;
    Set<String> lightKeys = new HashSet<>();
    Set<String> convertedKeys = new HashSet<>();
    Set<String> notConvertedKeys = new HashSet<>();
    Set<String> unlabelledKeys = new HashSet<>();
    Set<String> mixedKeys = new HashSet<>();

    Multimap<String, Transition> complementaryLightTransitions = HashMultimap.create();
    Set<String> transitionsToRemove = new HashSet<>();
    for (Map.Entry<String, Transition> e : transitions.entries()) {
      Transition transition1 = e.getValue();
      Peptide peptide1 = transition1.peptide;
      int labelType = peptide1.detectLabelTypes(lightAaMassMap, mediumAaMassMap, heavyAaMassMap);
      if (labelType == 1) {
        lightKeys.add(e.getKey());
      } else if (labelType == 2) {
        transitionsToRemove.add(e.getKey());
        if (mediumAaMassMap != null && lightAaMassMap != null && sub(transitions, peptide1, transition1, complementaryLightTransitions, mediumAaMassMap, lightAaMassMap)) {
          convertedKeys.add(e.getKey());
        } else {
          notConvertedKeys.add(e.getKey());
        }
      } else if (labelType == 3) {
        transitionsToRemove.add(e.getKey());
        if (heavyAaMassMap != null && lightAaMassMap != null && sub(transitions, peptide1, transition1, complementaryLightTransitions, heavyAaMassMap, lightAaMassMap)) {
          convertedKeys.add(e.getKey());
        } else {
          notConvertedKeys.add(e.getKey());
        }
      } else if (labelType == 0) {
        (hasLabel(peptide1) ? mixedKeys : unlabelledKeys).add(e.getKey());
        if (removeUnlabeledTransitions) {
          transitionsToRemove.add(e.getKey());
        }
      }
    }

    // remove medium and heavy precursors
    for (String key : transitionsToRemove) {
      transitions.removeAll(key);
    }
    transitions.putAll(complementaryLightTransitions);

    counts.light = lightKeys.size();
    counts.converted = convertedKeys.size();
    counts.lightExists = notConvertedKeys.size();
    counts.unlabelled = unlabelledKeys.size();
    counts.mixed = mixedKeys.size();
    counts.written = transitions.keySet().size();
    return counts;
  }

  /**
   * Adds the complementary transition of {@code transition1}, its peptide with the label {@code aaMassMap1} replaced
   * by {@code aaMassMap2}, unless the library has that precursor already.
   *
   * @return whether it was added
   */
  private static boolean sub(Multimap<String, Transition> transitions, Peptide peptide1, Transition transition1, Multimap<String, Transition> complementaryTransitions, Map<Character, Float> aaMassMap1, Map<Character, Float> aaMassMap2) {
    Peptide peptide2 = peptide1.getComplementaryPeptide(aaMassMap1, aaMassMap2);

    String key2 = precursorKey(peptide2, cTermKey(transition1), transition1.peptideCharge);
    Collection<Transition> tt = transitions.get(key2);
    if (tt.isEmpty()) {
      Transition transition2 = getComplementaryTransition(transition1, peptide1, peptide2);
      complementaryTransitions.put(key2, transition2);
      return true;
    }
    return false;
  }

  /** Whether any site of {@code peptide} carries the light, medium or heavy label, as detectLabelTypes reads them. */
  private boolean hasLabel(Peptide peptide) {
    char[] aaArray = ("n" + peptide.peptideSequence).toCharArray();
    for (int i = 0; i < aaArray.length; ++i) {
      if (carriesLabel(lightAaMassMap, aaArray[i], peptide.modMasses[i])
          || carriesLabel(mediumAaMassMap, aaArray[i], peptide.modMasses[i])
          || carriesLabel(heavyAaMassMap, aaArray[i], peptide.modMasses[i])) {
        return true;
      }
    }
    return false;
  }

  /** Whether a site {@code aa} (n for the N terminus) of modification mass {@code modMass} carries the label {@code aaMassMap}. */
  private static boolean carriesLabel(Map<Character, Float> aaMassMap, char aa, float modMass) {
    Float labelMass = aaMassMap == null ? null : aaMassMap.get(aa);
    return labelMass != null && Math.abs(modMass - labelMass) < threshold;
  }

  private static Transition getComplementaryTransition(Transition transition1, Peptide peptide1, Peptide peptide2) {
    float[] modMasses1 = peptide1.modMasses;
    float[] modMasses2 = peptide2.modMasses;
    float[] massDiffArray = new float[modMasses1.length];
    for (int i = 0; i < modMasses1.length; ++i) {
      massDiffArray[i] = modMasses2[i] - modMasses1[i];
    }

    float precursorMz2 = transition1.precursorMz;
    for (float deltaMass : massDiffArray) {
      precursorMz2 += deltaMass / transition1.peptideCharge;
    }

    float[] bIonMassDiffArray = new float[massDiffArray.length];
    bIonMassDiffArray[1] = massDiffArray[0]; // add N-term mod
    for (int i = 1; i < bIonMassDiffArray.length; ++i) {
      bIonMassDiffArray[i] += bIonMassDiffArray[i - 1] + massDiffArray[i];
    }

    float[] yIonMassDiffArray = new float[massDiffArray.length];
    yIonMassDiffArray[yIonMassDiffArray.length - 1] = massDiffArray[0]; // add N-term mod
    for (int i = 1; i < yIonMassDiffArray.length; ++i) {
      yIonMassDiffArray[i] += yIonMassDiffArray[i - 1] + massDiffArray[massDiffArray.length - i];
    }

    // Use a float[] instead of a Map for fragments2
    Fragment[] fragments2 = new Fragment[transition1.fragments.length];
    int index = 0;
    for (Fragment fragment1 : transition1.fragments) {
      float mz2 = fragment1.mz;

      if (fragment1.type == 'a' || fragment1.type == 'b' || fragment1.type == 'c') {
        mz2 += bIonMassDiffArray[fragment1.ordinal] / fragment1.charge;
      } else {
        mz2 += yIonMassDiffArray[fragment1.ordinal] / fragment1.charge;
      }
      fragments2[index++] = new Fragment(mz2, fragment1.intensity, fragment1.type, fragment1.charge, fragment1.ordinal, fragment1.lossType);
    }

    return new TsvTransition(precursorMz2, fragments2, transition1.proteinId, transition1.geneName, peptide2, transition1.peptideCharge, transition1.normalizedRetentionTime, transition1.precursorIonMobility, transition1.averageExperimentRetentionTime, cTermKey(transition1), cTerm(transition1));
  }

  /**
   * The TSV library {@code libraryPath} as LibraryTsv reads it, but for its modified sequences, which
   * {@link #parseSequence} reads: a terminal modification marked as FragSpecLib and FragCast write it, with 'n'
   * before an N-terminal modification and 'c' before a C-terminal one, or as an older library marks it,
   * with '_' or '.', and at the N terminus with no marker, as FragCast 0.6.0 and older wrote it; a mass signed or not,
   * with any digits. The C-terminal modification is kept apart from the residues, where LibraryTsv would read the
   * capitals of its UniMod as residues. The rows of a precursor are grouped as LibraryTsv groups them,
   * by precursor m/z, modified sequence, charge, retention time and ion mobility, keeping the most intense fragment of
   * each m/z, and each precursor is keyed by {@link #precursorKey}. The columns are read by the names LibraryTsv reads
   * them by ({@link #TSV_COLUMN_ALIASES}). The rows of a modified sequence with two modifications on one site are
   * left out ({@link #hasTwoModificationsOnOneSite}), and neither their precursors nor their masses are read.
   *
   * @throws IllegalArgumentException when the library has no header or lacks a column it is read by, or a modified
   *     sequence cannot be read
   */
  private TsvLibrary readTsvLibrary(Path libraryPath) throws IOException {
    Set<String> modifiedSequences = new HashSet<>();
    LeftOutSequences leftOut = new LeftOutSequences();
    try (BufferedReader reader = new BufferedReader(new FileReader(libraryPath.toFile()), 1 << 24)) {
      int modifiedSequenceIdx = tsvColumn(tsvColumns(reader.readLine(), libraryPath), "ModifiedPeptideSequence", libraryPath);
      String line;
      while ((line = reader.readLine()) != null) {
        if (!line.isEmpty()) {
          String modifiedSequence = tabPattern.split(line, -1)[modifiedSequenceIdx];
          if (hasTwoModificationsOnOneSite(modifiedSequence)) {
            leftOut.addSequence(modifiedSequence);
          } else {
            modifiedSequences.add(modifiedSequence);
          }
        }
      }
    }
    float[] modMasses = collectModMasses(modifiedSequences);
    // A left-out precursor: its modified sequence, as written, and its charge.
    Set<String> leftOutPrecursors = new HashSet<>();

    Map<TsvKey, TsvPrecursor> precursors = new HashMap<>();
    Map<String, ParsedSequence> parsedSequences = new HashMap<>();
    // one copy of each protein, gene and loss type, as LibraryTsv keeps them
    Map<String, String> texts = new HashMap<>();
    try (BufferedReader reader = new BufferedReader(new FileReader(libraryPath.toFile()), 1 << 24)) {
      Map<String, Integer> columns = tsvColumns(reader.readLine(), libraryPath);
      int precursorMzIdx = tsvColumn(columns, "PrecursorMz", libraryPath);
      int modifiedSequenceIdx = tsvColumn(columns, "ModifiedPeptideSequence", libraryPath);
      int precursorChargeIdx = tsvColumn(columns, "PrecursorCharge", libraryPath);
      int normalizedRetentionTimeIdx = tsvColumn(columns, "NormalizedRetentionTime", libraryPath);
      int precursorIonMobilityIdx = columns.getOrDefault("PrecursorIonMobility", -1);
      int productMzIdx = tsvColumn(columns, "ProductMz", libraryPath);
      int libraryIntensityIdx = tsvColumn(columns, "LibraryIntensity", libraryPath);
      int fragmentTypeIdx = tsvColumn(columns, "FragmentType", libraryPath);
      int fragmentChargeIdx = tsvColumn(columns, "FragmentCharge", libraryPath);
      int fragmentSeriesNumberIdx = tsvColumn(columns, "FragmentSeriesNumber", libraryPath);
      int fragmentLossTypeIdx = tsvColumn(columns, "FragmentLossType", libraryPath);
      int proteinIdIdx = tsvColumn(columns, "ProteinId", libraryPath);
      int geneNameIdx = columns.getOrDefault("GeneName", -1);
      int averageExperimentalRetentionTimeIdx = columns.getOrDefault("AverageExperimentalRetentionTime", -1);

      String line;
      while ((line = reader.readLine()) != null) {
        if (line.isEmpty()) {
          continue;
        }
        String[] ss = tabPattern.split(line, -1);
        if (leftOut.contains(ss[modifiedSequenceIdx])) {
          leftOutPrecursors.add(ss[modifiedSequenceIdx] + "\t" + ss[precursorChargeIdx].trim());
          continue;
        }
        ParsedSequence parsed = parsedSequences.computeIfAbsent(ss[modifiedSequenceIdx], s -> parseSequence(s, modMasses));
        TsvKey key = new TsvKey(Float.parseFloat(ss[precursorMzIdx]), parsed.peptide.modifiedPeptide + parsed.cTermKey,
            Byte.parseByte(ss[precursorChargeIdx]), floatOrZero(ss, normalizedRetentionTimeIdx), floatOrZero(ss, precursorIonMobilityIdx));
        TsvPrecursor precursor = precursors.computeIfAbsent(key, k -> {
          String proteinId = texts.computeIfAbsent(ss[proteinIdIdx], t -> t);
          String geneName = geneNameIdx < 0 ? proteinId : texts.computeIfAbsent(ss[geneNameIdx], t -> t);
          return new TsvPrecursor(parsed, proteinId, geneName, floatOrZero(ss, averageExperimentalRetentionTimeIdx));
        });
        Fragment fragment = new Fragment(Float.parseFloat(ss[productMzIdx]), Float.parseFloat(ss[libraryIntensityIdx]),
            ss[fragmentTypeIdx].charAt(0), Byte.parseByte(ss[fragmentChargeIdx]), Integer.parseInt(ss[fragmentSeriesNumberIdx]),
            texts.computeIfAbsent(ss[fragmentLossTypeIdx], t -> t));
        Fragment old = precursor.fragments.get(fragment.mz);
        if (old == null || old.intensity < fragment.intensity) {
          precursor.fragments.put(fragment.mz, fragment);
        }
      }
    }

    Multimap<String, Transition> transitions = HashMultimap.create();
    for (Map.Entry<TsvKey, TsvPrecursor> e : precursors.entrySet()) {
      TsvKey key = e.getKey();
      TsvPrecursor precursor = e.getValue();
      ParsedSequence parsed = precursor.parsed;
      transitions.put(precursorKey(parsed.peptide, parsed.cTermKey, key.charge()),
          new TsvTransition(key.precursorMz(), precursor.fragments.values().toArray(new Fragment[0]), precursor.proteinId,
              precursor.geneName, parsed.peptide, key.charge(), key.normalizedRetentionTime(), key.precursorIonMobility(),
              precursor.averageExperimentRetentionTime, parsed.cTermKey, cTermText(parsed)));
    }
    leftOut.precursors = leftOutPrecursors.size();
    return new TsvLibrary(transitions, modMasses, massTokenValues(modifiedSequences), leftOut);
  }

  /** Column names of a TSV library, each with the other name LibraryTsv reads it by when the first is not there. */
  private static final String[][] TSV_COLUMN_ALIASES = {{"ModifiedPeptideSequence", "ModifiedPeptide"},
      {"FragmentSeriesNumber", "FragmentNumber"}, {"ProductMz", "FragmentMz"}, {"ProteinId", "ProteinID"},
      {"LibraryIntensity", "RelativeIntensity"}, {"NormalizedRetentionTime", "Tr_recalibrated"}};

  /** The columns of a TSV library by name, as {@code headerLine} gives them, and by the names of {@link #TSV_COLUMN_ALIASES}. */
  private static Map<String, Integer> tsvColumns(String headerLine, Path libraryPath) {
    if (headerLine == null) {
      throw new IllegalArgumentException("The spectral library " + libraryPath + " is empty.");
    }
    Map<String, Integer> columns = new HashMap<>();
    String[] header = tabPattern.split(headerLine, -1);
    for (int i = 0; i < header.length; ++i) {
      columns.put(header[i], i);
    }
    for (String[] names : TSV_COLUMN_ALIASES) {
      if (!columns.containsKey(names[0]) && columns.containsKey(names[1])) {
        columns.put(names[0], columns.get(names[1]));
      }
    }
    return columns;
  }

  private static int tsvColumn(Map<String, Integer> columns, String name, Path libraryPath) {
    Integer idx = columns.get(name);
    if (idx == null) {
      throw new IllegalArgumentException("The spectral library " + libraryPath + " has no column " + name + ".");
    }
    return idx;
  }

  /** The number in column {@code idx} of a TSV row, or 0 when there is no such column or it holds no number, as LibraryTsv reads it. */
  private static float floatOrZero(String[] ss, int idx) {
    if (idx < 0 || idx >= ss.length) {
      return 0;
    }
    try {
      return Float.parseFloat(ss[idx]);
    } catch (NumberFormatException ex) {
      return 0;
    }
  }

  /** A precursor of a TSV library: its sequence, its C-terminal modification ({@link ParsedSequence#cTermKey}) and its charge. */
  private static String precursorKey(Peptide peptide, String cTermKey, byte charge) {
    return peptide.modifiedPeptide + cTermKey + charge;
  }

  /**
   * The C-terminal modification of {@code parsed} as DIA-NN's library writes it, without a marker: (UniMod:2) for
   * c(UniMod:2), and a mass signed with 4 decimals, [-0.9840] for c[-0.9840] and for FragSpecLib 0.6.0's _[-0.984]
   * ({@link #signedMass}); "" for none.
   */
  private static String cTermText(ParsedSequence parsed) {
    if (parsed.cTermKey.isEmpty()) {
      return "";
    }
    String token = parsed.tail.substring(firstBracket(parsed.tail));
    Matcher matcher = massTokenPattern.matcher(token);
    return matcher.matches() ? "[" + signedMass(Double.parseDouble(matcher.group(1))) + "]" : token;
  }

  /**
   * {@code peptide} as DIA-NN's library writes it, as {@link Peptide#getUnimodPeptide} writes it but for a mass: with
   * {@code replaceLabelMods}, a site carrying the light, medium or heavy label as [label], [label_M] or [label_H]; else
   * a modification as the UniMod id of the closest mass at its site within the threshold, as (UniMod:35), and a mass
   * no UniMod id has at that site signed with 4 decimals, as [+123.4567] ({@link #signedMass}), where Peptide writes
   * the float as it is, [123.4567]. The mass is the one the library's token writes ({@code massTokenValues}), not
   * Peptide's float, which is too coarse for 4 decimals above 1024 Da; a mass no token writes, as a label's, is the
   * float. DIA-NN takes a mass token's text for the modification's name, and the --mod a user gives it names one as
   * FragSpecLib and FragCast write it.
   */
  private String diannSequence(Peptide peptide, boolean replaceLabelMods, Map<Float, Double> massTokenValues) {
    StringBuilder sb = new StringBuilder();
    char[] aaArray = ("n" + peptide.peptideSequence).toCharArray();
    for (int i = 0; i < aaArray.length; ++i) {
      char aa = aaArray[i];
      float modMass = peptide.modMasses[i];
      if (i > 0) {
        sb.append(aa);
      }
      // Some labels, such as light SILAC, have 0 modification mass.
      String label = replaceLabelMods ? labelToken(aa, modMass) : null;
      if (label != null) {
        sb.append(label);
      } else if (Math.abs(modMass) > 0) {
        Integer unimod = unimodId(modMass, aa);
        if (unimod == null) {
          Double written = massTokenValues.get(modMass);
          sb.append("[").append(signedMass(written == null ? modMass : written)).append("]");
        } else {
          sb.append("(UniMod:").append(unimod).append(")");
        }
      }
    }
    return sb.toString();
  }

  /** The token of the light, medium or heavy label site {@code aa} of mass {@code modMass} carries, as getUnimodPeptide writes it; null for none. */
  private String labelToken(char aa, float modMass) {
    if (carriesLabel(lightAaMassMap, aa, modMass)) {
      return "[label]";
    } else if (carriesLabel(mediumAaMassMap, aa, modMass)) {
      return "[label_M]";
    } else if (carriesLabel(heavyAaMassMap, aa, modMass)) {
      return "[label_H]";
    }
    return null;
  }

  /** The UniMod id of the mass closest to {@code modMass} within the threshold that has one at site {@code aa}, as getUnimodPeptide picks it; null for none. */
  private Integer unimodId(float modMass, char aa) {
    Float selected = null;
    double gap = threshold;
    for (Float mass : massSiteUnimodTable.rowKeySet()) {
      if (Math.abs(modMass - mass) < gap && massSiteUnimodTable.contains(mass, aa)) {
        gap = Math.abs(modMass - mass);
        selected = mass;
      }
    }
    return selected == null ? null : massSiteUnimodTable.get(selected, aa);
  }

  /**
   * A modification mass as a mass token writes it, signed with 4 decimals, as +123.4567 and -12.3456: the notation of
   * FragSpecLib's and FragCast's libraries. A mass that rounds to zero is +0.0000.
   */
  static String signedMass(double mass) {
    String text = String.format(Locale.ROOT, "%+.4f", mass);
    return text.equals("-0.0000") ? "+0.0000" : text;
  }

  private static String cTermKey(Transition transition) {
    return transition instanceof TsvTransition ? ((TsvTransition) transition).cTermKey : "";
  }

  private static String cTerm(Transition transition) {
    return transition instanceof TsvTransition ? ((TsvTransition) transition).cTerm : "";
  }

  private void writeLibrary(Multimap<String, Transition> transitions, Path outputPath, boolean replaceLabelMods, Map<Float, Double> massTokenValues) throws Exception {
    BufferedWriter writer = Files.newBufferedWriter(outputPath);
    writer.write("PrecursorMz\t"
        + "ProductMz\t"
        + "Annotation\t"
        + "ProteinId\t"
        + "GeneName\t"
        + "PeptideSequence\t"
        + "ModifiedPeptideSequence\t"
        + "PrecursorCharge\t"
        + "LibraryIntensity\t"
        + "NormalizedRetentionTime\t"
        + "PrecursorIonMobility\t"
        + "FragmentType\t"
        + "FragmentCharge\t"
        + "FragmentSeriesNumber\t"
        + "FragmentLossType\t"
        + "AverageExperimentalRetentionTime\n");

    List<Transition> allTransitions = new ArrayList<>(transitions.values());
    allTransitions.sort(Comparator.naturalOrder());

    // Create a single StringBuilder instance
    StringBuilder sb = new StringBuilder();

    for (Transition transition : allTransitions) {
      String peptideSequence = transition.peptide.peptideSequence;
      String unimodPeptide = diannSequence(transition.peptide, replaceLabelMods, massTokenValues) + cTerm(transition);

      for (Fragment fragment : transition.fragments) {
        // Reset the StringBuilder
        sb.setLength(0);

        // Use the StringBuilder to build the output line
        sb.append(transition.precursorMz).append("\t")
            .append(fragment.mz).append("\t")
            .append(fragment).append("\t")
            .append(transition.proteinId).append("\t")
            .append(transition.geneName).append("\t")
            .append(peptideSequence).append("\t")
            .append(unimodPeptide).append("\t")
            .append(transition.peptideCharge).append("\t")
            .append(fragment.intensity).append("\t")
            .append(transition.normalizedRetentionTime).append("\t")
            .append(Math.abs(transition.precursorIonMobility) > threshold ? transition.precursorIonMobility : "").append("\t")
            .append(fragment.type).append("\t")
            .append(fragment.charge).append("\t")
            .append(fragment.ordinal).append("\t")
            .append(fragment.lossType).append("\t")
            .append(transition.averageExperimentRetentionTime).append("\n");

        // Write the output line
        writer.write(sb.toString());
      }
    }

    writer.close();
  }

  /**
   * The library's modification masses, collected as LibraryTsv collects a TSV library's (near-equal ones merged by
   * removeClosedModifications), its C-terminal ones too.
   */
  private float[] collectModMasses(Collection<String> modifiedSequences) {
    Set<Float> modMasses = new HashSet<>();
    for (String modifiedSequence : modifiedSequences) {
      int cTerm = cTermStart(modifiedSequence);
      Matcher matcher = aaPattern.matcher(LibraryTsv.unifyTermini(modifiedSequence.substring(0, cTerm)));
      while (matcher.find()) {
        if (matcher.group(2) != null) {
          modMasses.add(unimodMass(matcher.group(3), modifiedSequence));
        } else if (matcher.group(4) != null) {
          modMasses.add(deltaMass(matcher.group(5), modifiedSequence));
        }
      }
      Float cTermMass = cTermMass(modifiedSequence.substring(cTerm), modifiedSequence);
      if (cTermMass != null) {
        modMasses.add(cTermMass);
      }
    }
    return removeClosedModifications(modMasses);
  }

  /**
   * The value each mass token of {@code modifiedSequences} writes, as [+1234.5678], by the float Peptide reads it as:
   * above 1024 Da floats are about 0.0001 apart, so the float written with 4 decimals can differ from the token in
   * the last digit, as +1234.5677. The first token read as a float gives its value.
   */
  private static Map<Float, Double> massTokenValues(Collection<String> modifiedSequences) {
    Map<Float, Double> values = new HashMap<>();
    for (String modifiedSequence : modifiedSequences) {
      Matcher matcher = massTokenPattern.matcher(modifiedSequence);
      while (matcher.find()) {
        values.putIfAbsent(Float.parseFloat(matcher.group(1)), Double.parseDouble(matcher.group(1)));
      }
    }
    return values;
  }

  private float unimodMass(String unimod, String modifiedSequence) {
    Float mass = unimodMassMap.get(unimod.toLowerCase(Locale.ROOT));
    if (mass == null) {
      throw new IllegalArgumentException("Unknown modification " + unimod + " in " + modifiedSequence + ".");
    }
    return mass;
  }

  private static float deltaMass(String delta, String modifiedSequence) {
    try {
      return Float.parseFloat(delta);
    } catch (NumberFormatException ex) {
      throw new IllegalArgumentException("Could not read the modification mass " + delta + " in " + modifiedSequence + ".", ex);
    }
  }

  /**
   * Where the C terminus of {@code modifiedSequence} starts: after its last residue and that residue's annotations,
   * as the c(UniMod:2) of PEPTIDEKc(UniMod:2) and of PEPTIDEK(UniMod:121)c(UniMod:2), or, in an older library, the
   * _(UniMod:2) of PEPTIDEK_(UniMod:2) and the .(UniMod:2) of PEPTIDEK.(UniMod:2).
   * Peptide reads no C-terminal modification, and would take the capitals of its UniMod for residues.
   */
  static int cTermStart(String modifiedSequence) {
    int depth = 0;
    int lastResidue = -1;
    for (int i = 0; i < modifiedSequence.length(); ++i) {
      char c = modifiedSequence.charAt(i);
      if (isOpeningBracket(c)) {
        ++depth;
      } else if (c == ')' || c == ']' || c == '}') {
        depth = Math.max(0, depth - 1);
      } else if (depth == 0 && c >= 'A' && c <= 'Z') {
        lastResidue = i;
      }
    }
    if (lastResidue < 0) {
      return modifiedSequence.length();
    }
    int end = lastResidue + 1;
    while (end < modifiedSequence.length() && isOpeningBracket(modifiedSequence.charAt(end))) {
      int close = closingBracket(modifiedSequence, end);
      end = close < 0 ? modifiedSequence.length() : close + 1;
    }
    return end;
  }

  private static boolean isOpeningBracket(char c) {
    return c == '(' || c == '[' || c == '{';
  }

  /** The index of the first opening bracket in {@code s}, or its length when it has none. */
  private static int firstBracket(String s) {
    for (int i = 0; i < s.length(); ++i) {
      if (isOpeningBracket(s.charAt(i))) {
        return i;
      }
    }
    return s.length();
  }

  /** The index of the bracket that closes the one at {@code open}, or -1 when none does. */
  private static int closingBracket(String s, int open) {
    int depth = 0;
    for (int i = open; i < s.length(); ++i) {
      char c = s.charAt(i);
      if (isOpeningBracket(c)) {
        ++depth;
      } else if ((c == ')' || c == ']' || c == '}') && --depth == 0) {
        return i;
      }
    }
    return -1;
  }

  /** The mass of the C-terminal modification in {@code tail} (from cTermStart): null for none, or one named otherwise than by UniMod id or mass. */
  private Float cTermMass(String tail, String modifiedSequence) {
    int open = firstBracket(tail);
    if (open == tail.length()) {
      return null;
    }
    int close = closingBracket(tail, open);
    String content = tail.substring(open + 1, close < 0 ? tail.length() : close).trim();
    Matcher matcher = unimodPattern.matcher(content);
    if (matcher.matches()) {
      return unimodMass("UniMod:" + matcher.group(1), modifiedSequence);
    }
    try {
      return Float.parseFloat(content);
    } catch (NumberFormatException ex) {
      return null;
    }
  }

  /**
   * Whether {@code modifiedSequence} has two modifications on one site: two tokens in a row, as the
   * C[-43.0058](UniMod:4) FragSpecLib writes for a mass offset on a fixed modification, or the
   * K(UniMod:121)(UniMod:2) FragCast 0.6.0 wrote for a C-terminal modification after one on the last residue, with no
   * marker. Peptide reads one modification per site: it reads the first token of C(UniMod:4)[+123.4567] and drops
   * the mass, and the capitals of a second UniMod as residues. Such a sequence's precursors are left out
   * ({@link LeftOutSequences}).
   */
  static boolean hasTwoModificationsOnOneSite(String modifiedSequence) {
    int depth = 0;
    boolean afterToken = false;
    for (int i = 0; i < modifiedSequence.length(); ++i) {
      char c = modifiedSequence.charAt(i);
      if (isOpeningBracket(c)) {
        if (depth == 0 && afterToken) {
          return true;
        }
        ++depth;
      } else if (c == ')' || c == ']' || c == '}') {
        depth = Math.max(0, depth - 1);
        afterToken = depth == 0;
      } else if (depth == 0) {
        afterToken = false;
      }
    }
    return false;
  }

  private ParsedSequence parseSequence(String modifiedSequence, float[] libraryModMasses) {
    int cTerm = cTermStart(modifiedSequence);
    String head = modifiedSequence.substring(0, cTerm);
    String tail = modifiedSequence.substring(cTerm);
    Peptide peptide = new Peptide(head, unimodMassMap, libraryModMasses);
    if (peptide.modMasses.length != peptide.peptideLength + 1) {
      throw new IllegalArgumentException("Could not read the modified sequence " + modifiedSequence + ".");
    }

    Float cTermMass = cTermMass(tail, modifiedSequence);
    String cTermKey;
    if (cTermMass != null) {
      float mass = correctModMass(cTermMass, libraryModMasses);
      cTermKey = mass == 0 ? "" : "c[" + mass + "]";
    } else {
      cTermKey = firstBracket(tail) < tail.length() ? "c" + tail : "";
    }
    return new ParsedSequence(tail, peptide, cTermKey);
  }

  private Map<String, String[]> readDiannReport(Path path, Table<String, String, IonEntry> diannTable) throws Exception {
    BufferedReader reader = Files.newBufferedReader(path);
    ForkJoinPool forkJoinPool = new ForkJoinPool(nThreads);
    List<String[]> diann = forkJoinPool.submit(() ->
        reader.lines()
            .parallel()
            .filter(l -> !l.isEmpty())
            .map(l -> tabPattern.split(l, -1)) // -1 to keep trailing empty strings
            .collect(Collectors.toList())
    ).get();
    forkJoinPool.shutdown();
    reader.close();

    Map<String, Integer> columnNameToIndex = getColumnIndexMap(path, diann.get(0));

    int runIdx = columnNameToIndex.get("Run");
    int modifiedSequenceIdx = columnNameToIndex.get("Modified.Sequence");
    int strippedSequenceIdx = columnNameToIndex.get("Stripped.Sequence");
    int precursorChargeIdx = columnNameToIndex.get("Precursor.Charge");
    int rtIdx = columnNameToIndex.get("RT");
    int precursorNormalisedIdx = columnNameToIndex.get("Precursor.Normalised");
    int proteinGroupIdx = columnNameToIndex.get("Protein.Group");
    int proteinIdsIdx = columnNameToIndex.get("Protein.Ids");
    int proteinNamesIdx = columnNameToIndex.get("Protein.Names");
    int genesIdx = columnNameToIndex.get("Genes");

    forkJoinPool = new ForkJoinPool(nThreads);
    List<IonEntry> ionEntryList = forkJoinPool.submit(() ->
        diann.parallelStream()
            .skip(1)
            .map(l -> new IonEntry(
                l[runIdx],
                new Peptide(l[modifiedSequenceIdx], unimodMassMap, theoModMasses),
                Byte.parseByte(l[precursorChargeIdx]),
                Float.parseFloat(l[rtIdx]),
                Float.parseFloat(l[precursorNormalisedIdx]),
                lightAaMassMap,
                mediumAaMassMap,
                heavyAaMassMap
            ))
            .collect(Collectors.toList())
    ).get();
    forkJoinPool.shutdown();

    for (IonEntry ionEntry : ionEntryList) {
      IonEntry tt = diannTable.get(ionEntry.run, ionEntry.ion);
      if (tt == null || tt.intensity < ionEntry.intensity) {
        diannTable.put(ionEntry.run, ionEntry.ion, ionEntry);
      }
    }

    forkJoinPool = new ForkJoinPool(nThreads);
    Map<String, String[]> sequenceProteinMap = forkJoinPool.submit(() ->
        diann.parallelStream()
            .skip(1)
            .collect(Collectors.groupingBy(
                l -> l[strippedSequenceIdx],
                HashMap::new,
                Collectors.mapping(l -> new String[]{
                    l[proteinGroupIdx],
                      l[proteinIdsIdx],
                      l[proteinNamesIdx],
                      l[genesIdx]},
                    Collectors.collectingAndThen(Collectors.toList(), list -> list.get(0)))))
    ).get();
    forkJoinPool.shutdown();

    return sequenceProteinMap;
  }

  /**
   * What the library step did with the library's precursors (a modified sequence with its C-terminal modification,
   * and charge). Printed to stdout.
   */
  static final class PrecursorCounts {
    long read;
    long light;
    /** Medium and heavy precursors converted to light: each whose light form the library lacks, though another may share it. */
    long converted;
    /** Medium and heavy precursors not converted, their light form being in the library already. */
    long lightExists;
    long unlabelled;
    long mixed;
    /** The unlabelled and mixed precursors are written rather than dropped. */
    boolean unlabelledAndMixedKept;
    /** Precursors left out, their modified sequence having two modifications on one site ({@link LeftOutSequences}). */
    long leftOut;
    long written;

    void print(PrintStream out) {
      String unlabelledAndMixed = unlabelledAndMixedKept ? "kept" : "dropped";
      out.println("Precursors read: " + read);
      out.println("Light precursors kept: " + light);
      out.println("Medium/heavy precursors converted to light: " + converted);
      out.println("Medium/heavy precursors dropped, their light form already in the library: " + lightExists);
      out.println("Unlabelled precursors " + unlabelledAndMixed + ": " + unlabelled);
      out.println("Mixed-label precursors " + unlabelledAndMixed + ": " + mixed);
      if (leftOut > 0) {
        out.println("Precursors left out, with two modifications on one site: " + leftOut);
      }
      out.println("Precursors written: " + written);
    }
  }

  /**
   * The modified sequences of a library whose precursors are left out, having two modifications on one site
   * ({@link #hasTwoModificationsOnOneSite}), and the number of their precursors.
   */
  private static final class LeftOutSequences {
    /** Why a sequence is left out, after "two modifications on one site". */
    static final String WHY = "which the plexDIA library conversion cannot write";

    /** In the library's order. */
    private final Set<String> sequences = new LinkedHashSet<>();
    long precursors;

    void addSequence(String modifiedSequence) {
      sequences.add(modifiedSequence);
    }

    boolean contains(String modifiedSequence) {
      return sequences.contains(modifiedSequence);
    }

    /** Prints one warning for {@code libraryPath}: how many sequences are left out, why, and the first; nothing when none is. */
    void warn(Path libraryPath, PrintStream out) {
      int n = sequences.size();
      if (n == 0) {
        return;
      }
      out.println("Warning: left out " + n + (n == 1 ? " modified sequence" : " modified sequences") + " of " + libraryPath
          + " with two modifications on one site, " + WHY + (n == 1 ? ": " : ", such as ") + sequences.iterator().next() + ".");
    }
  }

  /**
   * A TSV library as {@link #readTsvLibrary} reads it, its modification masses, the C-terminal ones among them, the
   * value each of its mass tokens writes ({@link #massTokenValues}), and the sequences left out.
   */
  private record TsvLibrary(Multimap<String, Transition> transitions, float[] modMasses, Map<Float, Double> massTokenValues, LeftOutSequences leftOut) {
  }

  /** What tells the precursors of a TSV library apart, as LibraryTsv tells them; the sequence includes its C-terminal modification. */
  private record TsvKey(float precursorMz, String sequence, byte charge, float normalizedRetentionTime, float precursorIonMobility) {
  }

  /** A precursor of a TSV library as its rows are read: what its first row says, and its fragments by m/z. */
  private static final class TsvPrecursor {
    final ParsedSequence parsed;
    final String proteinId;
    final String geneName;
    final float averageExperimentRetentionTime;
    final TreeMap<Float, Fragment> fragments = new TreeMap<>();

    TsvPrecursor(ParsedSequence parsed, String proteinId, String geneName, float averageExperimentRetentionTime) {
      this.parsed = parsed;
      this.proteinId = proteinId;
      this.geneName = geneName;
      this.averageExperimentRetentionTime = averageExperimentRetentionTime;
    }
  }

  /** A precursor of a TSV library with its C-terminal modification, which {@link Peptide} does not read. */
  private static final class TsvTransition extends Transition {
    /** The C-terminal modification in the precursor's key ({@link ParsedSequence#cTermKey}); "" for none. */
    final String cTermKey;
    /** The C-terminal modification as DIA-NN's library writes it ({@link #cTermText}); "" for none. */
    final String cTerm;

    TsvTransition(float precursorMz, Fragment[] fragments, String proteinId, String geneName, Peptide peptide, byte peptideCharge,
        float normalizedRetentionTime, float precursorIonMobility, float averageExperimentRetentionTime, String cTermKey, String cTerm) {
      super(precursorMz, fragments, proteinId, geneName, peptide, peptideCharge, normalizedRetentionTime, precursorIonMobility,
          averageExperimentRetentionTime);
      this.cTermKey = cTermKey;
      this.cTerm = cTerm;
    }
  }

  /** A modified sequence read as {@link Peptide} reads one, but for its C terminus, which Peptide does not read. */
  private static final class ParsedSequence {
    /** The C terminus, as c(UniMod:2), or "". */
    final String tail;
    final Peptide peptide;
    /** The C-terminal modification in a precursor's key ({@link #precursorKey}); "" for none. */
    final String cTermKey;

    ParsedSequence(String tail, Peptide peptide, String cTermKey) {
      this.tail = tail;
      this.peptide = peptide;
      this.cTermKey = cTermKey;
    }
  }
}
