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
import java.nio.file.Paths;
import java.util.*;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.cmd.CmdUmpireSe;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracerOutput;


public class WriteSSL {

    private static Map<String, Integer> columns;
    public static final String COL_SCANID = "Spectrum";
    public static final String COL_CHARGE = "Charge";
    public static final String COL_SCORE = "Probability";
    public static final String COL_SCORE_2 = "PeptideProphet Probability";
    public static final String COL_RT = "Retention";
    public static final String COL_IONMOBILITY = "Ion Mobility";
    public static final String COL_RT_START = "Retention Time Start";
    public static final String COL_RT_END = "Retention Time End";
    public static final String COL_CV = "Compensation Voltage";

    /** What DIA-Umpire adds to the name of a DIA file for the pseudo-MS/MS files it writes from it (see CmdUmpireSe). */
    private static final String[] UMPIRE_SUFFIXES = {"_Q1", "_Q2", "_Q3"};
    /** The native id of a DIA-Umpire pseudo-MS/MS spectrum up to its scan number (see mzXMLParser.to_mzML in DIA-Umpire). */
    private static final String UMPIRE_NATIVE_ID = "controllerType=0 controllerNumber=1 scan=";
    /** How many spectrum file names the error for an unknown one lists. */
    private static final int MAX_NAMES_LISTED = 10;

    public boolean hasCv = false;
    public boolean hasIm = false;
    /** How many PSM rows writeSSL wrote, over every psm.tsv. */
    public int psms = 0;
    /** How many rows FragNovo's merge appended writeSSL left out, over every psm.tsv. */
    public int deNovoRows = 0;


    /**
     * Generate SSL file for Skyline from psm.tsv file(s). Format: (tab delim)
     * file     scan    charge  sequence    score-type  score   RT  IM
     * Sequence includes all mods. IM is optional. Score-type can be PERCOLATOR QVALUE or PEPTIDE PROPHET SOMETHING
     * lcmsFiles holds every input file of the manifest, with its data type, and diaUmpire is whether the workflow
     * runs DIA-Umpire. A PSM whose spectrum file no input file gives throws an IllegalStateException that names the
     * spectrum file. The rows FragNovo's merge appended are left out (WritePeptideList.isDeNovoRow). A psm.tsv with no
     * row under its header, or no header, is skipped. psms and deNovoRows count the rows written and left out.
     */
    public void writeSSL(Set<Path> psmtsvFiles, Path outputPath, boolean isPercolator, Map<String, String> lcmsFiles, boolean diaUmpire) throws IOException {
        ArrayList<String> output = new ArrayList<>();
        int deNovoRowsLeftOut = 0;

        boolean useIonQuantPeaks = true;
        for (Path psmtsv: psmtsvFiles) {
            // DIA-Umpire output sits next to the psm.tsv that lists it, so each psm.tsv has its own map
            Map<String, SpectrumFile> lcmsFileNames = spectrumFiles(lcmsFiles, psmtsv.toAbsolutePath().getParent(), diaUmpire);

            BufferedReader reader = new BufferedReader(new FileReader(psmtsv.toFile()));
            String header = reader.readLine();
            String firstRow = reader.readLine();
            reader.close();
            if (firstRow == null) {
                System.out.printf("Skipped %s, which holds no PSMs.%n", psmtsv);
                continue;
            }
            initHeader(header, firstRow);

            reader = new BufferedReader(new FileReader(psmtsv.toFile()));
            int deNovoRows = 0;
            String line;
            while ((line = reader.readLine()) != null) {
                if (line.startsWith("Spectrum\tSpectrum File")) {
                    continue;
                }

                String[] splits = line.split("\t");
                if (WritePeptideList.isDeNovoRow(splits, columns)) {
                    ++deNovoRows;
                    continue;
                }
                StringBuilder sslLine = new StringBuilder();

                String[] scanSplits = splits[columns.get(COL_SCANID)].split("\\.");
                SpectrumFile spectrumFile = lcmsFileNames.get(scanSplits[0]);
                if (spectrumFile == null) {
                    reader.close();
                    throw new IllegalStateException(String.format("Error writing SSL file: could not find spectrum file %s of PSM entry %s in %s. "
                            + "The spectrum files the input files give are: %s",
                            scanSplits[0], splits[columns.get(COL_SCANID)], psmtsv, listed(lcmsFileNames.keySet())));
                }
                sslLine.append(spectrumFile.path()).append("\t");     // rawfile
                sslLine.append(spectrumFile.scan(scanSplits[1])).append("\t");     // scan num
                sslLine.append(splits[columns.get(COL_CHARGE)]).append("\t");
                String modpep = WritePeptideList.generateModifiedPeptide(splits, columns, false, new HashMap<>());
                sslLine.append(modpep).append("\t");
                String scoreType = isPercolator ? "PERCOLATOR QVALUE" : "PEPTIDE PROPHET SOMETHING";
                sslLine.append(scoreType).append("\t");
                if (columns.containsKey(COL_SCORE)) {
                    if (isPercolator) {
                        sslLine.append(1 - Float.parseFloat(splits[columns.get(COL_SCORE)])).append("\t");
                    } else {
                        sslLine.append(splits[columns.get(COL_SCORE)]).append("\t");
                    }
                } else {
                    if (isPercolator) {
                        sslLine.append(1 - Float.parseFloat(splits[columns.get(COL_SCORE_2)])).append("\t");
                    } else {
                        sslLine.append(splits[columns.get(COL_SCORE_2)]).append("\t");
                    }
                }
                sslLine.append(Float.parseFloat(splits[columns.get(COL_RT)]) / 60).append("\t");      // RT in minutes

                // If there are LC-MS runs with and without ion mobility, the following block of the code might crash.
                // It is an intentional design to let the user know that they should not mixture the runs with and without ion mobility.
                if (hasCv) {
                    sslLine.append(splits[columns.get(COL_CV)]).append("\t");
                    sslLine.append("V").append("\t");
                } else if (hasIm) {
                    sslLine.append(splits[columns.get(COL_IONMOBILITY)]).append("\t");
                    sslLine.append("1/K0").append("\t");
                }

                if (!columns.containsKey(COL_RT_START) || !columns.containsKey(COL_RT_END)) {
                    useIonQuantPeaks = false;
                } else {
                    sslLine.append(Float.parseFloat(splits[columns.get(COL_RT_START)]) / 60).append("\t");
                    sslLine.append(Float.parseFloat(splits[columns.get(COL_RT_END)]) / 60).append("\t");
                }
    
                output.add(sslLine.toString());
            }

            reader.close();
            if (deNovoRows > 0) {
                System.out.printf("Left out the %d de novo rows FragNovo appended to %s, which no FDR control validated.%n", deNovoRows, psmtsv);
            }
            deNovoRowsLeftOut += deNovoRows;
        }
        this.psms = output.size();
        this.deNovoRows = deNovoRowsLeftOut;

        // write output
        BufferedWriter writer = new BufferedWriter(new FileWriter(outputPath.toFile()));
        String IMstr = (hasCv || hasIm) ? "\tion-mobility\tion-mobility-units" : "";
        String peakBoundsStr = useIonQuantPeaks ? "\tstart-time\tend-time" : "";
        String sslHeader = String.format("file\tscan\tcharge\tsequence\tscore-type\tscore\tretention-time%s%s\n", IMstr, peakBoundsStr);
        writer.write(sslHeader);
        for (String line: output) {
            writer.write(line + "\n");
        }
        writer.close();
    }

    /**
     * The spectrum files SSL rows point to, by the name psm.tsv gives each one (the Spectrum value up to its first
     * dot). A DDA file is named after itself, and a DDA .d or .D points to the _uncalibrated.mzML MSFragger writes
     * next to it. A DIA file MSFragger searches directly is named after itself, and a DIA .d points to its diaTracer
     * output. When the workflow runs DIA-Umpire, a file DIA-Umpire converts gives three more names, which point to the
     * pseudo-MS/MS files DIA-Umpire writes into psmTsvDir: run1.mzML gives run1_Q1, run1_Q2 and run1_Q3 for
     * run1_Q1.mzML, run1_Q2.mzML and run1_Q3.mzML. The scan numbers psm.tsv gives these rows are those of the
     * pseudo-MS/MS files, not of the DIA file, and BiblioSpec finds them by native id (SpectrumFile.scan). Each file is DIA
     * or DDA by its own data type in the manifest: DIA when the type has DIA in it.
     */
    static Map<String, SpectrumFile> spectrumFiles(Map<String, String> lcmsFiles, Path psmTsvDir, boolean diaUmpire) {
        Map<String, SpectrumFile> lcmsFileNames = new HashMap<>();
        Map<String, SpectrumFile> umpireOutputs = new HashMap<>();
        for (Map.Entry<String, String> e : lcmsFiles.entrySet()) {
            String lcmsFile = e.getKey();
            Path path = Paths.get(lcmsFile);
            String fileName = path.getFileName().toString();
            String baseName = fileName.substring(0, fileName.lastIndexOf('.'));
            if (e.getValue().contains("DIA")) {
                // diaTracer converts only a .d in lower case, and FragPipe stops a run with a .D typed DIA, GPF-DIA or DIA-Lib
                if (lcmsFile.endsWith(".d")) {
                    lcmsFileNames.put(baseName + "_diatracer", new SpectrumFile(DiaTracerOutput.of(path).toString().replace("\\", "/"), false));
                } else {
                    lcmsFileNames.put(baseName, new SpectrumFile(lcmsFile.replace("\\", "/"), false));
                }
                if (diaUmpire && CmdUmpireSe.isConverted(new InputLcmsFile(path, null, null, e.getValue()))) {
                    for (String suffix : UMPIRE_SUFFIXES) {
                        umpireOutputs.put(baseName + suffix, new SpectrumFile(psmTsvDir.resolve(baseName + suffix + ".mzML").toString().replace("\\", "/"), true));
                    }
                }
            } else {
                lcmsFileNames.put(baseName, new SpectrumFile(lcmsFile.replace("\\", "/").replaceFirst("(?i)\\.d$", "_uncalibrated.mzML"), false));
            }
        }
        // an input file named like DIA-Umpire output keeps its own name
        umpireOutputs.forEach(lcmsFileNames::putIfAbsent);
        return lcmsFileNames;
    }

    /** A spectrum file SSL rows point to, by its path with forward slashes, and whether it is DIA-Umpire pseudo-MS/MS. */
    record SpectrumFile(String path, boolean diaUmpire) {

        /**
         * The scan column of a row for the scan number psm.tsv gives. DIA-Umpire pseudo-MS/MS mzML names no nativeID
         * format, so BiblioSpec finds its spectra by their full native id only, such as
         * "controllerType=0 controllerNumber=1 scan=2" for 00002. Every other file keeps the scan number.
         */
        String scan(String scanNum) {
            return diaUmpire ? UMPIRE_NATIVE_ID + Integer.parseInt(scanNum) : scanNum;
        }
    }

    /** The names in alphabetical order, up to MAX_NAMES_LISTED of them, with how many more there are. */
    private static String listed(Set<String> names) {
        List<String> sorted = new ArrayList<>(new TreeSet<>(names));
        String listed = String.join(", ", sorted.subList(0, Math.min(sorted.size(), MAX_NAMES_LISTED)));
        return sorted.size() > MAX_NAMES_LISTED ? listed + " (and " + (sorted.size() - MAX_NAMES_LISTED) + " more)" : listed;
    }

    private void initHeader(String header, String firstRow) {
        columns = new HashMap<>();
        boolean hasCv = false;
        boolean hasIm = false;
        String[] splits = header.split("\t");
        String[] splits2 = firstRow.split("\t");
        for (int i = 0 ; i < splits.length ; i++) {
            columns.put(splits[i], i);
            if (splits[i].equals(COL_CV) && !splits2[i].trim().isEmpty() && Float.parseFloat(splits2[i]) != 0) {
                hasCv = true;
            } else if (splits[i].equals(COL_IONMOBILITY) && !splits2[i].trim().isEmpty() && Float.parseFloat(splits2[i]) != 0) {
                hasIm = true;
            }
        }

        if (hasCv && hasIm) {
            throw new RuntimeException("There are both compensation voltages and ion mobilities in the input file:\n" + header + "\n" + firstRow);
        }

        this.hasCv = this.hasCv || hasCv;
        this.hasIm = this.hasIm || hasIm;
    }

}
