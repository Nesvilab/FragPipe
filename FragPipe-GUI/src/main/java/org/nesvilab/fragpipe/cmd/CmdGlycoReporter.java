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

package org.nesvilab.fragpipe.cmd;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.tools.diann.FragReporterPanel;
import org.nesvilab.fragpipe.tools.glycoreporter.GlycoReporterParams;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;

import java.awt.Component;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.jooq.lambda.Seq;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Runs GlycoReporter, the post-quant glyco report generator. GlycoReporter rolls up FragPipe
 * glycoproteomics results to glycoform / glycosite / glycopeptide / glycoprotein / gene level
 * reports. It mirrors the processing/filtering settings of the upstream quant tool that produced the
 * data (IonQuant for LFQ, TMT-Integrator for TMT, FragReporter or FragDIA for DIA), so
 * {@code configure} sources those parameters from the corresponding tool's GUI settings for every
 * option the user did not explicitly override in the advanced-options box. It requires only its own
 * parameters — no raw data reader libraries. It must run after all other quant tools have finished.
 */
public class CmdGlycoReporter extends CmdBase {
    private static final Logger log = LoggerFactory.getLogger(CmdGlycoReporter.class);
    public static final String NAME = "GlycoReporter";
    public static final String JAR_NAME = "tools/supporting/glyco-reporter/glycoreporter-*.jar";
    private static final String JAR_MAIN_CLASS = "glycoreporter.GlycoReporter";
    private static final String[] JAR_DEPS = {ToolingUtils.BATMASS_IO_JAR, ToolingUtils.COMMONS_MATH3_JAR};
    private static final String OUTPUT_DIR_NAME = "glycoreporter-output";

    /**
     * The DIA engine's settings GlycoReporter's DIA mode mirrors, as its {@code --maxlfq},
     * {@code --normalize}, {@code --qvalue}, {@code --pg-qvalue}, {@code --global-qvalue} and
     * {@code --global-pg-qvalue}.
     *
     * @param fragDia the engine is FragDIA, whose {@code combined_precursor.tsv} GlycoReporter reads
     *     whatever FragDIA's intensity mode, so it is given no {@code --quant}, which picks
     *     DIA-NN's quantity
     */
    public record DiaSettings(boolean fragDia, boolean useMaxLfq, boolean normalize, double qvalue,
                              double pgQvalue, double globalQvalue, double globalPgQvalue) {

        /**
         * DIA-NN, whose {@code report.tsv} FragReporter rolls up: the settings of DIA-NN's Reports group,
         * with the normalization FragReporter is given ({@code FragpipeRun.resolveDiaNormalizeIntensity}).
         */
        public static DiaSettings ofFragReporter(FragReporterPanel panel, boolean normalize) {
            return new DiaSettings(false, panel.isUseMaxLFQ(), normalize,
                    panel.getRunSpecificPrecursorQvalue(), panel.getRunSpecificProteinQvalue(),
                    panel.getGlobalPrecursorQvalue(), panel.getGlobalProteinQvalue());
        }

        /**
         * FragDIA, which writes its own precursor table and reports: the settings of FragDIA's
         * Quantification and FDR filters groups, its "Cross-run normalization" among them, which
         * decides whether the table's intensities are normalized across runs or raw. MaxLFQ is
         * FragDIA's Use MaxLFQ, and the q-values are FragDIA's own. GlycoReporter applies only the
         * experiment-wide precursor and protein ones to the table. FragDIA has already applied the
         * precursor and peptide ones to the precursors it wrote, and the protein ones too while
         * protein inference is on. With "Reuse existing precursor.parquet" the table keeps the
         * normalization of the search that wrote it, which the greyed-out box still names as long as
         * it has not been changed since.
         * <p>
         * GlycoReporter 0.1.10 treats a FragDIA precursor table as normalized whatever
         * {@code --normalize} says: given {@code false}, it warns that it cannot honour it and
         * quantifies anyway. With the box cleared its DIA reports are therefore named {@code _Norm}
         * though the intensities are raw ({@code FragpipeRun} warns when that happens).
         */
        public static DiaSettings ofFragDia(CmdFragDia.Settings fragDia) {
            return new DiaSettings(true, fragDia.maxlfq(), fragDia.normalization(),
                    fragDia.runPrecursorQ(), fragDia.runProteinQ(),
                    fragDia.globalPrecursorQ(), fragDia.globalProteinQ());
        }
    }

    public CmdGlycoReporter(boolean isRun, Path workDir) {
        super(isRun, workDir);
    }

    @Override
    public String getCmdName() {
        return NAME;
    }

    /**
     * @param sourceToolRunning whether the quant tool matching the selected mode is enabled in the
     *                          workflow (IonQuant for LFQ, TMT-Integrator for TMT, DIA-NN or FragDIA
     *                          for DIA). GlycoReporter rolls up that tool's output, so it must run.
     * @param ionquantMap       {@code quantPanelLabelfree.toMap()} (LFQ source params), keyed {@code ionquant.*}.
     * @param tmtConfig         {@code tmtiPanel.formToConfig(...)} (TMT source params), keyed by TMT-Integrator config name; may be null when not in TMT mode.
     * @param diaSettings       the DIA engine's settings GlycoReporter mirrors in DIA mode; may be null otherwise.
     * @param diaQuantDir       the DIA engine's {@code dia-quant-output} folder. GlycoReporter reads
     *                          whichever input it holds: FragDIA's {@code combined_precursor.tsv},
     *                          whatever FragDIA's intensity mode, or DIA-NN's {@code report.tsv}.
     * @param diaFastaFile      the protein FASTA used for DIA glycosite resolution.
     * @param glycanTypes       the Glyco tab's glycan types in their compact form ({@code GlycanTypes}), given as
     *                          {@code --glycan-types}; null while they are the defaults, which GlycoReporter has built in.
     */
    public boolean configure(Component comp,
                             Path workdir,
                             int ramGb,
                             GlycoReporterParams params,
                             boolean sourceToolRunning,
                             Map<String, String> ionquantMap,
                             Map<String, String> tmtConfig,
                             DiaSettings diaSettings,
                             Path diaQuantDir,
                             String diaFastaFile,
                             String glycanTypes) {
        initPreConfig();

        final List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(JAR_NAME).concat(JAR_DEPS));
        if (classpathJars == null) {
            return false;
        }

        final GlycoReporterParams.Mode mode = params.getMode();

        // GlycoReporter is a pure rollup over the upstream quant tool's output, so that tool must run.
        // do not prevent the run in case the quant tool was previously run, but do warn the user
        if (!sourceToolRunning) {
            String tool;
            switch (mode) {
                case TMT:
                    tool = "TMT-Integrator";
                    break;
                case DIA:
                    tool = "DIA-NN or FragDIA (DIA quantification)";
                    break;
                case LFQ:
                default:
                    tool = "IonQuant";
                    break;
            }
            String msg = String.format("%s is set to run in %s mode, but %s is not enabled in the workflow. "
                            + "GlycoReporter rolls up that tool's output, so it must run or have been run previously in this result folder. "
                            + "Please confirm that %s was previously run, or enable it.",
                    NAME, mode.name(), tool, tool);
            if (Fragpipe.headless) {
                log.warn(msg);
            } else {
                SwingUtils.showInfoDialog(comp, msg, NAME + " warning");
            }
        }

        // Internal glycan residue/mod definitions (shared by all glyco tools) for glycan-type classification.
        final Path glycanDbDir = FragpipeLocations.get().getDirGlycanDatabases();
        final Path residuesFile = glycanDbDir.resolve("glycan_residues.txt");
        final Path modsFile = glycanDbDir.resolve("glycan_mods.txt");
        if (!Files.exists(residuesFile) || !Files.exists(modsFile)) {
            String msg = String.format("Internal FragPipe glycan definition files not found (%s, %s). Please check your FragPipe configuration.",
                    residuesFile, modsFile);
            if (Fragpipe.headless) {
                log.error(msg);
            } else {
                SwingUtils.showErrorDialog(comp, msg, NAME + " error");
            }
            return false;
        }

        final Path outDir = workdir.resolve(OUTPUT_DIR_NAME);

        List<String> cmd = new ArrayList<>();
        cmd.addAll(Fragpipe.getJavaCmd());
        cmd.add("-Xmx" + ramGb + "G");
        cmd.add("-cp");
        cmd.add(constructClasspathString(classpathJars));
        cmd.add(JAR_MAIN_CLASS);

        cmd.add("--mode");
        cmd.add(mode.cliValue());
        cmd.add("--out");
        cmd.add(outDir.toAbsolutePath().normalize().toString());
        cmd.add("--residues");
        cmd.add(residuesFile.toAbsolutePath().normalize().toString());
        cmd.add("--mods");
        cmd.add(modsFile.toAbsolutePath().normalize().toString());
        // custom glycan types only: the defaults are GlycoReporter's own
        addOpt(cmd, "--glycan-types", glycanTypes);

        switch (mode) {
            case LFQ:
                cmd.add("--folder");
                cmd.add(workdir.toAbsolutePath().normalize().toString());
                addGlycoFilters(cmd, params);
                // IonQuant settings GlycoReporter mirrors (GlycoReporter accepts true/false or 0/1 for booleans).
                addOpt(cmd, "--maxlfq", mapVal(ionquantMap, "ionquant.maxlfq"));
                addOpt(cmd, "--normalize", mapVal(ionquantMap, "ionquant.normalization"));
                addOpt(cmd, "--top-ions", mapVal(ionquantMap, "ionquant.tp"));
                addOpt(cmd, "--min-freq", mapVal(ionquantMap, "ionquant.minfreq"));
                break;
            case TMT:
                cmd.add("--folder");
                cmd.add(workdir.toAbsolutePath().normalize().toString());
                addGlycoFilters(cmd, params);
                // TMT-Integrator settings GlycoReporter mirrors.
                addOpt(cmd, "--ref-tag", mapVal(tmtConfig, "ref_tag"));
                addOpt(cmd, "--virtual-ref", addRefToVirtualRef(mapVal(tmtConfig, "add_Ref")));
                addOpt(cmd, "--normalization", protNormToCli(mapVal(tmtConfig, "prot_norm")));
                addOpt(cmd, "--aggregation", mapVal(tmtConfig, "aggregation_method"));
                addOpt(cmd, "--log2", mapVal(tmtConfig, "log2transformed"));
                addOpt(cmd, "--min-prob", mapVal(tmtConfig, "min_pep_prob"));
                addOpt(cmd, "--min-purity", mapVal(tmtConfig, "min_purity"));
                addOpt(cmd, "--min-percent", mapVal(tmtConfig, "min_percent"));
                addOpt(cmd, "--min-best-prob", mapVal(tmtConfig, "max_pep_prob_thres"));
                addOpt(cmd, "--min-ntt", mapVal(tmtConfig, "min_ntt"));
                addOpt(cmd, "--min-resolution", mapVal(tmtConfig, "min_resolution"));
                addOpt(cmd, "--min-snr", mapVal(tmtConfig, "min_snr"));
                addOpt(cmd, "--best-psm", mapVal(tmtConfig, "best_psm"));
                addOpt(cmd, "--allow-overlabel", mapVal(tmtConfig, "allow_overlabel"));
                addOpt(cmd, "--allow-unlabeled", mapVal(tmtConfig, "allow_unlabeled"));
                break;
            case DIA:
                // DIA is given the dia-quant-output folder rather than a file, and picks the input
                // itself: FragDIA's combined_precursor.tsv or DIA-NN's report.tsv. --quant picks
                // DIA-NN's MS1 or MS2 quantity, so it is given over DIA-NN alone: FragDIA's table
                // holds the one quantity its intensity mode names. glyco-qval/confidence/MBG filters
                // are not supported in DIA (neither input carries a glycan q-value or confidence level).
                cmd.add("--report");
                cmd.add(diaQuantDir.toAbsolutePath().normalize().toString());
                if (StringUtils.isNotBlank(diaFastaFile)) {
                    cmd.add("--fasta");
                    cmd.add(diaFastaFile);
                }
                if (!diaSettings.fragDia()) {
                    cmd.add("--quant");
                    cmd.add(params.getDiaQuantChannel().cliValue());
                }
                // The DIA engine's settings GlycoReporter mirrors.
                addOpt(cmd, "--maxlfq", String.valueOf(diaSettings.useMaxLfq()));
                addOpt(cmd, "--normalize", String.valueOf(diaSettings.normalize()));
                addOpt(cmd, "--qvalue", String.valueOf(diaSettings.qvalue()));
                addOpt(cmd, "--pg-qvalue", String.valueOf(diaSettings.pgQvalue()));
                addOpt(cmd, "--global-qvalue", String.valueOf(diaSettings.globalQvalue()));
                addOpt(cmd, "--global-pg-qvalue", String.valueOf(diaSettings.globalPgQvalue()));
                break;
        }

        // User-provided advanced options are appended last so they override all derived values
        // (GlycoReporter's option parser keeps the last occurrence of each --option).
        cmd.addAll(tokenizeAdvancedOptions(params.getAdvancedOptions()));

        ProcessBuilder pb = new ProcessBuilder(cmd);
        pb.directory(wd.toFile());
        pbis.add(PbiBuilder.from(pb));

        isConfigured = true;
        return true;
    }

    /** Append the glyco-specific filter options (LFQ and TMT only). */
    private void addGlycoFilters(List<String> cmd, GlycoReporterParams params) {
        cmd.add("--glyco-qval");
        cmd.add(String.valueOf(params.getAdditionalGlycanQval()));
        String confidence = params.confidenceFilterArg();
        if (confidence != null) {
            cmd.add("--filter");
            cmd.add(confidence);
        }
        String mbg = params.mbgFilterArg();
        if (mbg != null) {
            cmd.add("--mbg-filter");
            cmd.add(mbg);
        }
        if (params.getMax138144() >= 0) {
            cmd.add("--max-138-144");
            cmd.add(String.valueOf(params.getMax138144()));
        }
        if (params.isNoNglycSequon()) {
            cmd.add("--no-nglyc-sequon");
        }
        if (params.getMinLocDelta() > 0) {
            cmd.add("--min-loc-delta");
            cmd.add(String.valueOf((int) params.getMinLocDelta()));
        }
        if (params.getMinCompDelta() > 0) {
            cmd.add("--min-comp-delta");
            cmd.add(String.valueOf((int) params.getMinCompDelta()));
        }
    }

    private static String mapVal(Map<String, String> map, String key) {
        return map == null ? null : map.get(key);
    }

    /** Add {@code --flag value} only when a value is present. */
    private static void addOpt(List<String> cmd, String flag, String value) {
        if (StringUtils.isNotBlank(value)) {
            cmd.add(flag);
            cmd.add(value.trim());
        }
    }

    /**
     * Map TMT-Integrator's {@code prot_norm} (0 none, 1 median-centering/MD, 2 GN, -1 all) to
     * GlycoReporter's {@code --normalization none|md}. GlycoReporter only implements none/MD, so any
     * other selection falls back to none.
     */
    private static String protNormToCli(String protNorm) {
        if (protNorm == null) {
            return null;
        }
        return "1".equals(protNorm.trim()) ? "md" : "none";
    }

    /**
     * Map TMT-Integrator's {@code add_Ref} (-2 export raw abundance, -1 use the real reference channel,
     * 0/1/2 sum/average/median virtual reference) to GlycoReporter's {@code --virtual-ref sum|average|median}.
     * -1 and -2 have no virtual-reference equivalent, so {@code --ref-tag} (the real reference channel)
     * is used instead in those cases.
     */
    private static String addRefToVirtualRef(String addRef) {
        if (addRef == null) {
            return null;
        }
        switch (addRef.trim()) {
            case "0":
                return "sum";
            case "1":
                return "average";
            case "2":
                return "median";
            default:
                return null;
        }
    }

    /** Split the free-form advanced-options string into individual command-line tokens. */
    private static List<String> tokenizeAdvancedOptions(String advancedOptions) {
        List<String> tokens = new ArrayList<>();
        if (StringUtils.isBlank(advancedOptions)) {
            return tokens;
        }
        for (String token : advancedOptions.trim().split("\\s+")) {
            if (!token.isEmpty()) {
                tokens.add(token);
            }
        }
        return tokens;
    }
}
