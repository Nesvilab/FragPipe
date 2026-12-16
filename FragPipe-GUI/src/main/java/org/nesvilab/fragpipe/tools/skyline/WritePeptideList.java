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

package org.nesvilab.fragpipe.tools.skyline;

import java.io.*;
import java.nio.file.Path;
import java.util.*;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

public class WritePeptideList {

    private static Map<String, Integer> columns;
    private static final Pattern varModPattern = Pattern.compile("([0-9]+)([A-Z])\\(([\\d.-]+)\\)");
    private static final Pattern nTermModPattern = Pattern.compile("N-term\\(([\\d.-]+)\\)");
    private static final Pattern cTermModPattern = Pattern.compile("C-term\\(([\\d.-]+)\\)");

    public static final String COL_ASSIGNED_MODS = "Assigned Modifications";
    public static final String COL_PEPTIDE = "Peptide";
    public static final String COL_CHARGE = "Charge";
    public static final String COL_PROTEIN = "Protein";
    public static final String COL_HYPERSCORE = "Hyperscore";
    public static final String COL_PROBABILITY = "Probability";
    public static final String COL_PROBABILITY_2 = "PeptideProphet Probability";
    /** The verdict column FragNovo's merge adds to psm.tsv, DB vs FragNovo (see CmdDeNovoMerge). */
    public static final String COL_DB_VS_DE_NOVO = "DB vs FragNovo";


    public Map<Float, Set<String>> writePeptideList(Set<Path> psmtsvFiles, Path outputPath) throws IOException {
        Map<String, Set<String>> proteinMap = new HashMap<>();
        Map<Float, Set<String>> additiveMods = new HashMap<>();

        for (Path psmtsv: psmtsvFiles) {
            BufferedReader reader = new BufferedReader(new FileReader(psmtsv.toFile()));
            String headerLine = reader.readLine();
            if (headerLine == null) {
                // an empty file has no PSMs to list; WriteSSL says it skipped it
                reader.close();
                continue;
            }
            initHeader(headerLine);

            String line;
            while ((line = reader.readLine()) != null) {
                String[] splits = line.split("\t");
                if (isDeNovoRow(splits, columns)) {
                    continue;
                }
                String protein = splits[columns.get(COL_PROTEIN)];
                String modpep = generateModifiedPeptide(splits, columns, true, additiveMods);
                if (proteinMap.containsKey(protein)) {
                    proteinMap.get(protein).add(modpep);
                } else {
                    // initialize new protein and peptide
                    Set<String> peptides = new HashSet<>();
                    peptides.add(modpep);
                    proteinMap.put(protein, peptides);
                }
            }

            reader.close();
        }

        // write output
        BufferedWriter writer = new BufferedWriter(new FileWriter(outputPath.toFile()));
        // list proteins by most to least peptides to make the skyline document easier to read
        List<Map.Entry<String, Set<String>>> sortedEntries = new ArrayList<>(proteinMap.entrySet());
        sortedEntries.sort((a, b) -> b.getValue().size() - a.getValue().size());
        for (Map.Entry<String, Set<String>> entry : sortedEntries) {
            writer.write(String.format(">>%s\n", entry.getKey()));
            List<String> sortedPeptides = new ArrayList<>(entry.getValue());
            Collections.sort(sortedPeptides);   // sort alphabetically so the skyline document is easier to read
            for (String pep : sortedPeptides) {
                writer.write(pep + "\n");
            }
        }
        writer.close();
        return additiveMods;
    }

    /**
     * Whether the row is one FragNovo's merge appended to psm.tsv: the best de novo candidate of a run, scan and
     * charge without a database PSM, with placeholder search scores, which no FDR control validated, so Skyline does
     * not take it. As CmdDeNovoMerge describes, such a row is denovo_only, or agree_different_scan with Probability
     * and Hyperscore both 0; a database PSM keeps its search scores whatever its verdict. A psm.tsv without the
     * DB vs FragNovo column has no such row.
     */
    static boolean isDeNovoRow(String[] splits, Map<String, Integer> columns) {
        Integer verdictColumn = columns.get(COL_DB_VS_DE_NOVO);
        if (verdictColumn == null || verdictColumn >= splits.length) {
            return false;
        }
        String verdict = splits[verdictColumn].trim();
        if (verdict.equals("denovo_only")) {
            return true;
        }
        Integer probabilityColumn = columns.containsKey(COL_PROBABILITY) ? columns.get(COL_PROBABILITY) : columns.get(COL_PROBABILITY_2);
        return verdict.equals("agree_different_scan") && isZero(splits, probabilityColumn) && isZero(splits, columns.get(COL_HYPERSCORE));
    }

    private static boolean isZero(String[] splits, Integer column) {
        if (column == null || column >= splits.length) {
            return false;
        }
        try {
            return Double.parseDouble(splits[column].trim()) == 0;
        } catch (NumberFormatException e) {
            return false;
        }
    }

    /**
     * Generate a Skyline-compatible modified peptide entry from the information in the PSM.
     * Format is PEPT[79.9663]IDE (mods as delta mass in square brackets), optionally with charge appended as a series
     * of "+" characters.
     * @return
     */
    public static String generateModifiedPeptide(String[] psmSplits, Map<String, Integer> columns, boolean addCharge, Map<Float, Set<String>> additiveMods) {
        String peptide = psmSplits[columns.get(COL_PEPTIDE)];
        String mods = psmSplits[columns.get(COL_ASSIGNED_MODS)].trim();
        Map<Integer, Float> modMap = new HashMap<>();

        Matcher m = nTermModPattern.matcher(mods);
        while (m.find()) {
            Float f = modMap.get(1);
            if (f != null) {
                f += Float.parseFloat(m.group(1));
                modMap.put(1, f);
                additiveMods.computeIfAbsent(f, k -> new HashSet<>()).add("n^");
            } else {
                modMap.put(1, Float.parseFloat(m.group(1)));
            }
        }

        m = cTermModPattern.matcher(mods);
        while (m.find()) {
            Float f = modMap.get(peptide.length());
            if (f != null) {
                f += Float.parseFloat(m.group(1));
                modMap.put(peptide.length(), f);
                additiveMods.computeIfAbsent(f, k -> new HashSet<>()).add("c^");
            } else {
                modMap.put(peptide.length(), Float.parseFloat(m.group(1)));
            }
        }

        m = varModPattern.matcher(mods);
        while (m.find()) {
            int site = Integer.parseInt(m.group(1));
            Float f = modMap.get(site);
            if (f != null) {
                f += Float.parseFloat(m.group(3));
                modMap.put(site, f);
                additiveMods.computeIfAbsent(f, k -> new HashSet<>()).add(m.group(2));
            } else {
                modMap.put(site, Float.parseFloat(m.group(3)));
            }
        }

        String modPep = insertMods(peptide, modMap);
        int charge = Integer.parseInt(psmSplits[columns.get(COL_CHARGE)]);
        String chargeStr = addCharge ? "+".repeat(charge) : "";
        return String.format("%s%s", modPep, chargeStr);
    }

    /**
     * Generate a modified peptide String with all Assigned modifications placed within it
     */
    private static String insertMods(String peptide, Map<Integer, Float> modMap) {
        StringBuilder modifiedPeptide = new StringBuilder(peptide.length());
        char[] aas = peptide.toCharArray();
        for (int i = 0; i < aas.length; ++i) {
            Float f = modMap.get(i + 1);
            if (f != null) {
                // With more decimal digits, there will be mismatches between the floating point values from FragPipe and Skyline.
                modifiedPeptide.append(String.format("%c[%.1f]", aas[i], f));
            } else {
                modifiedPeptide.append(aas[i]);
            }
        }
        return modifiedPeptide.toString();
    }

    private String initHeader(String header) {
        columns = new HashMap<>();
        String[] splits = header.split("\t");
        for (int i = 0 ; i < splits.length ; i++) {
            columns.put(splits[i], i);
        }
        return header;
    }
}
