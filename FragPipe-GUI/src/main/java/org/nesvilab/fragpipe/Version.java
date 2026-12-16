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

import static org.nesvilab.fragpipe.params.ThisAppProps.LOCAL_PATH_BUNDLE;

import java.util.Locale;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.utils.VersionComparator;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Properties;
import java.util.ResourceBundle;
import java.util.TreeMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * @author Dmitry Avtonomov
 */
public class Version {

  private static final Logger log = LoggerFactory.getLogger(Version.class);
  public static final String PROGRAM_TITLE = Edition.CURRENT.programTitle();
  public static final String PROP_ANNOUNCE = "fragpipe.announcements";
  public static final String PROP_VER = "msfragger.gui.version";
  public static final String PROP_LAST_RELEASE_VER = "fragpipe.last.release.version";
  public static final String PROP_DOWNLOAD_URL = "msfragger.gui.download-url";
  public static final String PROP_ISSUE_TRACKER_URL = "msfragger.gui.issue-tracker";
  public static final String PROP_ISSUE_TRACKER_URL_DEV = "msfragger.gui.issue-tracker-dev";
  public static final String PROP_DOWNLOAD_MESSAGE = "msfragger.gui.download-message";
  public static final String PROP_IMPORTANT_UPDATES = "msfragger.gui.important-updates";
  public static final String PROP_CRITICAL_UPDATES = "msfragger.gui.critical-updates";

  private static final TreeMap<String, List<String>> CHANGELOG = new TreeMap<>(
      new VersionComparator());

  static {
        CHANGELOG.put("25.0", Arrays.asList(
        "FragPipe GUI:",
        "Add FragDIA, the default engine for peptide identification and quantification in the built-in DIA workflows ('Quant' tab, 'DIA' sub-tab)",
        "Add FragCast, the default prediction model of MSBooster and the engine of 'Transfer Learning' and 'Predicted Library' on the 'Library Builder' tab; it runs fast on the CPU, without a GPU or Python",
        "Add FragNovo, a de novo peptide sequencing engine that supports LoRA fine-tuning, on the new 'De Novo' tab; it runs fast on the CPU, without a GPU or Python",
        "Add FragViz, a viewer of FragPipe results, opened with 'Open FragViz' on the 'Downstream' tab",
        "Add FragSpecLib to build empirical spectral libraries ('Empirical Library' on the 'Library Builder' tab)",
        "Add PTMProphet-rs for 'PTM site localization' on the 'Validation' tab",
        "Add GlycoShepherd for glycan composition assignment and FDR on the 'Glyco' tab",
        "Add GlycoReporter and FPOP-Reporter on the new 'Special Reports' tab",
        "Add FragDbSplitter for 'Split database' searches on the 'MSFragger' tab",
        "Bundle MSFragger, IonQuant and diaTracer with FragPipe, so they are no longer downloaded, registered or updated separately; FragPipe is downloaded from https://fragpipe.info/fragpipe/",
        "Remove Crystal-C, as MSFragger now removes open search artifacts itself",
        "Merge the 'Quant (MS1)', 'Quant (Isobaric)' and 'Quant (DIA)' tabs into one 'Quant' tab; one quantification step runs at a time",
        "Merge the 'Spec Lib' and 'Transfer Learning' tabs into one 'Library Builder' tab with 'Empirical Library', 'Transfer Learning' and 'Predicted Library'",
        "Add the 'Special Reports' tab with 'Glyco', 'FPOP' and 'Open Search' sub-tabs; PTM-Shepherd moves there from the removed 'PTMs' tab",
        "Replace the 'Batch' tab with a run queue on the 'Run' tab; a failed or stopped run can be resumed from its first unfinished step (--resume in headless mode)",
        "Restyle the GUI (FlatLaf theme, one row of tabs, a compact layout that fits a 1280-pixel-wide screen), and rebuild the 'Config' tab with one tile per engine",
        "Remove FreeQuant; workflows that selected it run IonQuant",
        "Replace the MSFragger tab's mass offset list and 'Labile modification search mode' with a 'Mass offsets and labile modifications' group of per-offset sites, diagnostic ions and remainder ions; older workflows and .params files are converted on load",
        "Support regex sequons such as `{N[^P][ST]}` as mass offset sites, now the default N-glycan site of the glycan database loader",
        "Add the 'HTA' enzyme (cuts after E, L and F), and 'Add common mod...' and 'Add common offset(s)...' to the modification tables",
        "Add 'PSM', 'Ion', 'Peptide' and 'Protein' FDR boxes, 'Method', 'Picked protein FDR', 'Group FDR' and presets (whole proteome, no filtering, purified protein) to 'FDR filter and report'",
        "Add 'Hyperplexing' light, medium and heavy labels to TMT-Integrator, and check before a TMT run that MSFragger searches the TMT mass",
        "Give mod tags and IonQuant labels on residues with a fixed modification as the whole site mass, e.g. K(343.2059) for GG on TMT-labelled K, and pick them with 'Choose mods...'; update custom workflows",
        "Replace DIA-NN's 'FDR' and 'Apply run-specific protein FDR' with FragReporter's 'Q-value filters', add 'DIA-NN normalize intensity across runs', and extend DIA-NN support through version 2.7",
        "Add 'Mass analyzer' and 'Run FragReporter to generate additional reports' to the 'Skyline' tab, and skip decoys and mProphet peak reintegration for DDA data",
        "Add 'Custom modifications' with an 'Edit mods...' editor, 'Save model as (optional)' and 'Save library as (optional)' to the 'Library Builder' tab",
        "Write predicted spectral libraries in parquet by default, and remove the .speclib format",
        "Apply 'Keep decoys' to libraries predicted from 'All FASTA-derived peptides' too, and turn it on for 'MSFragger-screened peptides'",
        "Name the spectral libraries EmpLib, PredLib and Screened PredLib throughout the GUI",
        "Run diaTracer automatically on .d files typed DIA, GPF-DIA or DIA-Lib, and reuse the mzML it wrote in an earlier run",
        "Detect the data type (DDA, DDA+ or DIA) of added LC-MS files from their contents; the 'Regular MS' and 'IM-MS' buttons are removed, and only Bruker .d input counts as ion mobility",
        "Add 'Edit Glycan Definitions...' and 'Edit Glycan Types...' to the 'Glyco' tab, save glycan definitions in workflow files, and load glycan databases with fewer Y and oxonium ions by default",
        "Add the human N-glycan reference database (144 glycans), used in the glyco-N-HCD, glyco-N-Hybrid, glyco-N-TMT and glyco-N-DIA workflows",
        "Delete calibrated spectra and other temp files after every run; 'Delete temp files' now controls pepXML, pin and per-file .tsv files",
        "Turn off the analytics of Percolator and the telemetry of the .NET CLI",
        "Add the DIA-PredLib (recommended for tryptic DIA), DIA-TL-PredLib_Phospho, MultiplexedDIA-EmpLib, MultiplexedDIA-TL-PredLib, chemprot-ABPP-IADTB_DIA-TL-PredLib, chemprot-ABPP-isoDTB_DIA-EmpLib, chemprot-ABPP-isoDTB_DIA-TL-PredLib, Nonspecific-HLA_DIA, Nonspecific-HLA-denovo, TMT35-Astral-HR and HiP-Frag workflows",
        "Rename the DIA_SpecLib_Quant workflows to DIA-EmpLib, DIA-EmpLib_Phospho and DIA-EmpLib_Ubiq, which also take diaPASEF data",
        "Update the DIA workflows (peptides of up to 35 residues, precursor charges 1 to 4), the HLA workflows (7 to 15 residues), the TMT workflows (MSBooster on), glyco-O-open-HCD (now runs IonQuant), Mass-Offset-CommonPTMs, Open, and every workflow description",
        "Remove the glyco-N-LFQ, glyco-O-open-Hybrid, Open-quickscan, TMT10-acetyl-noloc, TMT16-acetyl-noloc, TMT10-ubiquitin, TMT10-phospho-bridge and WWA workflows, and the old diaPASEF, DIA-Umpire and HLA DIA variants",

        "MSFragger version 4.5 full changelog can be found at https://msfragger.nesvilab.org/CHANGELOG.html. Major changes:",
        "Remove open search artifacts in DDA open searches, replacing Crystal-C",
        "Support mass-offset searches with sites, diagnostic and remainder ions, and 'Localize mass shift (LOS)', on DIA, GPF-DIA and DDA+ data",
        "Detect in-source fragments and report them in the tsv and pepXML output",
        "Support regex sequons such as `{N[^P][ST]}` as sites of variable modifications and mass offsets",
        "Add 'Precursor m/z (Th)' (default 300-1800), replacing 'Peptide mass range (Da)'",
        "Add 'Combine MS3' to merge MS3 scans into the MS2 scan of their precursor, and 'Min intensity' to drop MS2 peaks below an absolute intensity",
        "Support prm-PASEF .d files, and 'Activation type filter' for Bruker .d files (TDF 5.0 or newer)",
        "Read Thermo .raw files with RawFileReader 8.0.42; Linux no longer needs Mono",

        "IonQuant version 1.17.3 full changelog can be found at https://ionquant.nesvilab.org/CHANGELOG.html. Major changes:",
        "Add 'MBR only within the same Experiment', which takes MBR donor runs only from runs of the same Experiment",
        "Filter the combined tables at the peptide-level FDR across all experiments",
        "Write all modification sites to one combined_site.tsv with a Modification column",
        "Support TMT hyperplexing (light, medium and heavy labels)",
        "Improve 'Labeling' quantification, which now quantifies more labeled pairs with fewer outliers",
        "Fix several match-between-runs bugs (decoy handling, ion mobility checks, mass shift estimation)",

        "diaTracer version 3.1.5 full changelog can be found at https://diatracer.nesvilab.org/CHANGELOG.html. Major changes:",
        "Rewrite diaTracer in Rust as a native executable for Windows and Linux (glibc 2.28 or newer on Linux), ~5 times faster than the Java version",
        "Improve precursor charge state determination, especially for singly charged precursors such as HLA class I peptides",

        "FragDIA:",
        "FragDIA searches DIA data (mzML, Thermo .raw and Bruker .d, including diaPASEF and FAIMS data) against empirical or predicted spectral libraries in TSV or parquet format",
        "FragDIA calibrates retention time and precursor and fragment masses, narrows the mass tolerances after calibration ('Automatic mass tolerance'), and controls the run-specific and global precursor and protein FDR with target-decoy competition",
        "FragDIA can generate decoys internally or use externally supplied decoys from the spectral library",
        "FragDIA supports sequential FDR filtering at the precursor, peptide and protein levels",
        "FragDIA's two-pass search builds an experiment-specific library from first-pass identifications and searches each run again against that library. DIA-Lib runs help build the library and are not reported",
        "FragDIA can cache and reuse first-pass results for large-scale and distributed data processing",
        "FragDIA infers proteins by parsimony with protein-level FDR",
        "FragDIA quantifies each precursor from one set of fragments across runs, and reports precursor, peptide, protein and gene quantities, with MaxLFQ or top-N protein quantification and optional cross-run normalization",
        "FragDIA localizes the sites of 'Target modifications' from the DIA data and writes site-level reports",
        "FragDIA quantifies multiplexed DIA data (mTRAQ, dimethyl or SILAC channels) with 'Multiplexed DIA'",
        "FragDIA writes MSstats input (msstats.csv, and msstats_ptm.csv for target modifications) and a per-run QC report (fragdia-report.pdf)",

        "FragCast:",
        "FragCast predicts retention time, ion mobility (1/K0) and MS2 b/y ion intensities",
        "FragCast runs on the CPU, without a GPU or Python",
        "FragCast fine-tunes its retention time, ion mobility and MS2 models on the user's data ('Transfer Learning'), leaving out in-source fragments and precursors with poorly localized sites",
        "FragCast predicts spectral libraries (TSV or parquet) from the whole FASTA or from MSFragger-screened peptides ('Predicted Library'), within the precursor charges and m/z range set by the user",
        "FragCast supports modifications defined in UniMod and custom modifications given by elemental composition ('Custom modifications')",
        "MSBooster rescores PSMs with FragCast's predictions by default, or with a fine-tuned FragCast model ('Custom')",

        "FragNovo:",
        "FragNovo predicts peptide sequences from MS/MS spectra with beam search and precursor mass control (~600 spectra/s on 64 CPU threads)",
        "FragNovo offers six models: tryptic Orbitrap DDA, Orbitrap DIA and timsTOF diaPASEF, and nonspecific (e.g. HLA) Orbitrap DDA, timsTOF ddaPASEF and timsTOF diaPASEF",
        "FragNovo fine-tunes a model with LoRA on the run's database search results. In internal benchmarks, two epochs of fine-tuning on a few tens of thousands of spectra improved peptide precision by 3 to 6 percentage points",
        "FragNovo can use the calibrated retention time as an additional input ('Use RT')",
        "FragNovo merges its predictions into `psm.tsv` by default. For scans with a database PSM, it indicates whether the predicted sequence agrees with the database search. For scans without a database PSM, it appends only confident de novo predictions",
        "FragNovo classifies each prediction against the proteome (database peptide, isobaric variant or novel), and writes a FASTA augmented with the de novo peptides for a second search",
        "FragNovo runs on the CPU, or on a GPU server through FragNovo-client for selected collaborators",
        "The new Nonspecific-HLA-denovo workflow runs FragNovo after a nonspecific HLA search, fine-tuning its model on the run's search results",

        "FragViz:",
        "FragViz opens a FragPipe result as linked protein, peptide and PSM tables, with a sites table for localization searches",
        "FragViz shows each PSM's annotated MS2 spectrum (fragment ladder, ion table, mass errors, and glyco, TMT and labile-modification ions), mirror plots against predicted or library spectra, the sequence coverage, and MS1 and MS2 extracted-ion chromatograms",
        "FragViz has tabs for GlycoReporter, FPOP-Reporter and FragDIA results, including ion mobility views of timsTOF DIA data",
        "FragViz's 'Analyst' tab runs differential expression, QC and pathway enrichment on the quantitative reports",
        "FragViz's 'Explore' tab checks named peptides or diagnostic ions in the raw files, and annotates any scan with any peptide",
        "FragViz writes the summary report fragpipe-report.pdf after every run, also in headless mode, and annotates matched fragments in psm.tsv ('Export matched fragments')",
        "FragViz packs a result, with links to its raw data or with the spectra embedded, into a .fragviz project that opens on another computer",

        "FragSpecLib:",
        "FragSpecLib builds an empirical spectral library from psm.tsv, peptide.tsv and the spectra of the search",
        "FragSpecLib annotates fragments with the ion types, fragment charges and labile modification rules of the MSFragger search, so glyco and other labile-modification libraries need no extra settings",
        "FragSpecLib aligns retention time and ion mobility across runs to a reference run, an iRT kit or a user file with a monotone spline, and writes the alignment figures",
        "FragSpecLib forms one consensus spectrum per peptide ion from the best replicate of each run",
        "FragSpecLib writes library.parquet, flagging in-source fragments and recording site localization probabilities for transfer learning; a library.tsv copy is written only when DIA-NN is selected for DIA quantification",
        "FragSpecLib is multi-threaded, needs no Python, and is 26 times faster than EasyPQP (13 s versus 337 s on four ccRCC DIA files)",

        "PTMProphet-rs:",
        "PTMProphet-rs localizes variable modifications from MS/MS fragment-ion evidence: it enumerates the candidate sites, scores each with PTMProphet's O-score, and turns the scores into site probabilities with an EM mixture model",
        "PTMProphet-rs writes the per-site probabilities to `interact-*.mod.pep.xml`, which Philosopher reports in psm.tsv",
        "PTMProphet-rs is multi-threaded, gives the same output at any thread count, and is 40 times faster than PTMProphet (25 s versus 1,000 s on 13 ccRCC phospho DDA files)",
        "By default, 'Mods affecting cleavage' places a modification that blocks cleavage, such as K-GG, on the cut residue only at probability 0.9 or more",
        "FragPipe loads workflows saved by 24.0 or earlier with 'PTM site localization' off, and warns",

        "GlycoShepherd:",
        "GlycoShepherd assigns glycan compositions to glycopeptide PSMs of MSFragger glyco searches, for N-glycans ('N-Glycan mode') and O-glycans, from a built-in or custom glycan database",
        "GlycoShepherd scores each candidate composition on fragment ions (Y and oxonium ions) and on MS1 precursor features from IonQuant, and estimates glycan q-values with decoy glycans ('Glycan FDR')",
        "GlycoShepherd's two-pass mode scores a second pass against a glycan library built from the confident assignments of the first",
        "GlycoShepherd chooses the precursor isotope errors from the data, and takes the mass tolerances from MSFragger and the feature detection settings from IonQuant",
        "GlycoShepherd writes each PSM's glycan composition, score and q-value to psm.tsv, and moves PSMs failing the glycan FDR to the unfiltered psm.tsv unless 'Skip FDR Filtering' is checked",

        "GlycoReporter:",
        "GlycoReporter summarizes LFQ (IonQuant, with MBR), TMT (TMT-Integrator) and DIA (FragDIA) glyco results at the glycoform, glycosite, glycopeptide, glycoprotein, gene, glycan and glycan-type levels",
        "GlycoReporter classifies glycans into types ('Edit Glycan Types...'), and reports glycan-type fractions and glycosite occupancy per experiment",
        "GlycoReporter filters by glycan q-value and, for O-Pair searches, by localization confidence, and reports O-Pair site probabilities",
        "GlycoReporter reports O-glycans not localized to a residue in separate glycosite tables",
        "All glyco workflows run GlycoReporter",

        "FPOP-Reporter:",
        "FPOP-Reporter reports the FPOP extent of modification (modified intensity divided by modified plus unmodified intensity) at the peptide and site levels",
        "FPOP-Reporter reads LFQ, TMT and DIA (FragDIA) results",
        "FPOP-Reporter supports hydroxyl radical, trifluoromethyl and custom labels, and filters sites by localization probability",
        "FPOP-Reporter subtracts the background of control samples ('Sample labels' and 'Background labels')",
        "FPOP settings of 24.0 workflows do not carry over",

        "FragDbSplitter:",
        "FragDbSplitter splits the FASTA into parts with the same target-to-decoy ratio, searches each part with MSFragger, and merges the pepXML and pin files into one result per spectral file, for databases too large to search at once",
        "FragDbSplitter recomputes the expectation values from the score histograms of all parts, so the merged result approximates an unsplit search",
        "FragDbSplitter supports mass calibration, and searches that report more than one rank per spectrum (DIA, GPF-DIA, DIA-Lib and DDA+)",

        "MSBooster:",
        "Pick predictions with one 'Model' dropdown: FragCast (default), 'Custom' (a FragCast model fine-tuned in 'Transfer Learning') or 'Koina'",
        "Add eight Koina models, including Chronologer RT, Prosit 2025 and Altimeter 2024",
        "Fit RT and IM calibration curves with spline regression, and score in-source fragments against the parent peptide's RT",
        "Make rescoring reproducible across runs and thread counts, and reduce memory use",
        "Fix per-mass-offset RT and IM calibration, which ignored detailed mass offsets",
        "Release MSBooster under the Apache License 2.0",

        "Philosopher:",
        "Rework group FDR ('Group FDR' on the 'Validation' tab) to group PSMs by enzymatic termini, protein evidence or modifications, at PSM, ion and peptide levels",
        "Make the 'Sequential' filter keep only PSMs and ions whose peptide passes the peptide FDR, and write peptide_target_decoy.parquet for IonQuant",
        "Add 'Protein Evidence Class', 'BCS', 'fI_nterm', 'Is In-Source Fragmented Peptide' and 'Parent Peptide' columns to psm.tsv",
        "Give identical reports and q-values on every run of the same input",
        "Fix razor peptide assignment, and proteins missing from reports when ProteinProphet picks a decoy as the group representative",
        "Fix several q-value and filtering errors in peptide.tsv, ion.tsv and protein.tsv",

        "PTM-Shepherd:",
        "Remove glycan assignment, which moves to GlycoShepherd",
        "Add 'Prepare PSM tables for IonQuant' to quantify mass-shifted PSMs",
        "Add the disulfide (-116.0586 Da) and Mass-Offset-CommonPTMs offsets to the 'Common mass shifts' annotations",

        "MBG:",
        "Write the retention time and ion mobility shifts between glycoforms to rt_shifts.csv and im_shifts.csv",

        "O-Pair:",
        "Detect the paired scan order automatically, and pair scans of Bruker .d files (TDF 5.1 or newer)",
        "Fix scan pairing on Orbitrap Ascend data, and glycan site results changing between multi-threaded runs",

        "Isobaric Quantification:",
        "Support hyperplexing (light, medium and heavy labels combined with TMT) from IonQuant's psm_pair.tsv",
        "Replace `channel_num`, `ref_tag`, `ref_d_tag` and `is_tmt_35` with `light_subplex`, `medium_subplex` and `heavy_subplex`. TMT-Integrator reports an error if a parameter file uses the old settings",
        "Count only the filtered PSMs in Spectrum Number, and a site at exactly 'Min site probability' as localized",
        "Fix a channel named NA before the reference channel dropping most PSMs, and several modified-peptide report errors",

        "FragReporter:",
        "Add 'Q-value filters' for run-specific and global precursor and protein q-values, and 'Re-calculate q-values (if the results have decoys)'",
        "Add 'Use MaxLFQ', and write reports from normalized or raw intensities as 'Use normalized intensities across runs' sets",
        "Take protein information from the FASTA file, and support 'Mod tag' reports for DIA-NN with a predicted library",
        "Add a 'Probability' column to the peptide reports, and replace the protein probabilities with 'Global PG Q-value'",
        "Fix repeated modified-peptide rows and wrong candidate sites",

        "FragMeta:",
        "Rename FP-Meta to FragMeta, and reimplement it in Rust as a native Windows and Linux program; it no longer runs on macOS",
        "Support MGnify and custom databases with a 'Taxonomy file'",
        "Add 'Min dominance ratio' to remove shadow species and weak higher taxa; 'Q-value', 'Delta hyperscore' and the peptide minimums are removed",
        "Append the UniProt proteome of 'Host name' to the refined database (needs internet)",

        "DIA-Umpire:",
        "Fix wrong MS2 scans with empty spectra (some SCIEX data), mzML files larger than 2 GB, and results differing between multi-threaded runs",

        "Various bug fixes and improvements",

        "Miscellaneous:",
        "Require Java 17+",
        "Require glibc 2.28+ on Linux",
        "Python and Mono (Linux) are no longer required",
        "Thermo .raw files are not supported on macOS; convert them to mzML",
        "Upgrade MSFragger to 4.5",
        "Upgrade IonQuant to 1.17.3",
        "Upgrade diaTracer to 3.1.5",
        "Upgrade MSBooster to 1.18.0",
        "Upgrade Philosopher to 5.2.0-RC6",
        "Upgrade PTM-Shepherd to 3.2.1",
        "Upgrade TMT-Integrator to 6.4.2",
        "Upgrade FragReporter to 1.2.1",
        "Upgrade DIA-Umpire to 2.4.0",
        "Upgrade MBG to 0.4.0",
        "Upgrade O-Pair to 1.2.1",
        "Upgrade Batmass-IO to 1.39.2",
        "Upgrade FP-Meta to FragMeta 1.1.4",
        "Upgrade FragMeta Taxonomy to 2026-12",
        "Upgrade the Windows Java runtime to the Microsoft Build of OpenJDK 17.0.21.1",
        "Add FragDIA 0.13.0",
        "Add FragCast 0.11.1",
        "Add FragNovo 0.10.0",
        "Add FragNovo-client 2.3.0",
        "Add FragNovo models 2026-12-04",
        "Add GlycoShepherd 0.3.3",
        "Add GlycoReporter 0.3.2",
        "Add FPOP-Reporter 0.3.1",
        "Add FragDbSplitter 1.0.12",
        "Add FragViz 0.6.10",
        "Replace PTMProphet with PTMProphet-rs 0.2.3",
        "Replace FragPipe-SpecLib with FragSpecLib 0.8.1",
        "Remove Crystal-C",
        "Remove FragPipe-PDV",
        "Remove FragAnnotator"
    ));

        CHANGELOG.put("24.0", Arrays.asList(
        "FragPipe GUI:",
        "Add MSBooster transfer learning module for building in silico libraries. Requires setting up a GPU server or access to the server hosted by the Nesvizhskii lab (currently available to collaborators only)",
        "Pass predicted library to DIA-NN automatically and adjust logic for enabling 'MBR' and 'Redo protein inference' options",
        "Add Skyline quantification, export of quantification results, and report generation . As part of that process, Skyline trains an mProphet model and calculate q-values, which are then used as scores to calculate and apply precursor-level FDR by FragReporter.",
        "Make Skyline train an mProphet model and calculate q-value",
        "Add Astral Zoom TMT support",
        "Use delta RT loess in real units for Percolator output to pepXML conversion",
        "Fix passing invalid path to DIA-NN for .raw files with DIA-Quant data type",
        "Increase maximum variable modification combinations limit for MSFragger",
        "Add MBG and associated UI elements",
        "Add 'ms2pip_CID_TMT', 'ms2pip_iTRAQphospho', and 'IM2Deep' models to MSBooster panel",
        "Add 'auto' option to IonQuant's intensity mode and set it as the default value",
        "Add labile ion series parameter for MSFragger",
        "Fix bug where log file was not saved in headless mode",
        "Save cache files to version-specific directories",
        "Rename Site Reporter to FragReporter",
        "Add FragAnnotator to replace PDV for annotating fragments in PSM.tsv file",
        "Add batch table move up/down buttons",
        "Move 'Load previous job' button from Workflow tab to Run tab",
        "Add button to save glycan database to file on Glyco tab",
        "Make 'sample_name' the same as 'sample' in the experiment_annotation.tsv file",
        "Update workflows",

        "MSFragger version 4.4 full changelog can be found at https://msfragger.nesvilab.org/CHANGELOG.html. Major changes:",
        "Add 'digestion only' mode, enabled when there are no LC-MS files",
        "Support any ion series being labile in labile modification search",
        "For ddaPASEF data, use precursor ID as MS2 scan number",

        "IonQuant version 1.11.18 full changelog can be found at https://ionquant.nesvilab.org/CHANGELOG.html. Major changes:",
        "Add Astral Zoom TMT support",
        "Add iodoTMT-6 label",
        "Add 'auto' option to intensity mode",

        "diaTracer version 2.2.1 changelog can be found at https://diatracer.nesvilab.org/CHANGELOG.html. Major changes:",
        "Support Synchro-PASEF and Slice-PASEF formats",

        "MSBooster:",
        "Transfer learning workflow with server-based model training and prediction",
        "IM2Deep support for ion mobility prediction",
        "DeepLC UniMod modification reading support",
        "THERMOTOF instrument support",
        "ms2pip_CID_TMT model support",
        "ms2pip_iTRAQphospho model support",
        "z', a+1, x+1 fragment ion type support",
        "NCE and instrument parameters for trainer",
        "Cumulative QC plots for multiple mzML files",
        "Delta RT loess scoring in real units",

        "Philosopher:",
        "Allow adding contaminants to a custom database",
        "Add exit and error messages for failed peptide-protein matches when using an unmatched database",
        "Fix bug in database-origin determination for the TAIR resource",
        "Add check to avoid slice errors when extracting sequence window",
        "Remove non-razor proteins not found in PSMs after protein FDR filtering",
        "Fix bug in group FDR filtering that affects DDA+ search results",

        "PTM-Shepherd:",
        "Manually handle cys-disulfide -116 dual-site mod for mass-diff-to-varmod > 0",
        "Add option to shuffle fragment intensities instead of random masses for second pass",
        "Add Y and oxonium spectral similarity scores",
        "Add filtering options for consensus glyco spectra",
        "Support parsing multiple assigned mods on same site",
        "Handle terminal delta masses in PSMs",
        "Synchronize glyco names and remove duplicates from default glyco databases",
        "Use both glyco and common mods for annotation when glyco is selected",
        "Update common mods annotation to match UniMod",
        "Handle C-terminal assigned mods",
        "Remove glycoPSMs not passing FDR from psm.tsv; save unfiltered_psm.tsv to ptm-shepherd-output directory",
        "Add LDA target proportion filtering and parameter",
        "Add glycan frequency score",
        "Remove deprecated yCount and yHyper scores",
        "Add second pass mass and isotope scores with options",
        "Refactor glyco results to store all scores in glycan candidates",
        "Add KL and Y proportion scores with IonQuant API integration",
        "Modularize and simplify glycan FDR computation",
        "Glyco LDA scoring initial implementation",
        "Fix critical glyco bug that gave decoys the wrong mass",

        "Isobaric Quantification:",
        "Generate modified peptide reports when Mod tag is set to 'none' and Min site probability is -1",
        "Reformat index for modified peptide report",
        "Fix glycan mod parsing when more than one glycan is on a peptide",
        "Add check to prevent unsupported composition indexing for O-glyco",
        "Prevent crash when user sets mod_tag and min_site_prob is -1",

        "DIA Quantification:",
        "Expose 'MBR' and 'Protein inference' options in the GUI",
        "Generate additional reports using FragReporter",

        "Skyline:",
        "Add quantification and mProphet scoring",
        "Generate additional reports using FragReporter",

        "Various bug fixes and improvements",

        "Miscellaneous:",
        "Require Java 11+",
        "Require MSFragger 4.4+",
        "Require IonQuant 1.11.18+",
        "Require diaTracer 2.2.1+",
        "Require Python 3.9, 3.10, or 3.11",
        "Upgrade Crystal-C to 1.5.10",
        "Upgrade MSBooster to 1.4.14",
        "Upgrade Philosopher to 5.1.3-RC9",
        "Upgrade PTM-Shepherd to 3.0.11",
        "Upgrade TMT-Integrator to 6.1.3",
        "Upgrade FragPipe-PDV to 1.5.6",
        "Upgrade FragPipe-SpecLib to 0.1.58"
    ));

    CHANGELOG.put("23.1", Arrays.asList(
        "FragPipe GUI:",
        "New metaproteomics database generation module (beta)",
        "Add Prosit MultiFrag model to the MSBosoter's dropdown menu",
        "Do not run Abacus when IonQuant is used in the TMT intensity extraction",
        "Add intensity mode to IonQuant panel",
        "Add the 'export log' back",
        "Optimize the memory footprint",

        "MSFragger version 4.3 full changelog can be found in https://msfragger.nesvilab.org/CHANGELOG.html",
        "IonQuant version 1.11.11 full changelog can be found in https://ionquant.nesvilab.org/CHANGELOG.html",
        "diaTracer version 1.3.3 changelog can be found in https://diatracer.nesvilab.org/CHANGELOG.html",
        "Various bug fixes and performance improvements",

        "Miscellaneous:",
        "Require Java 11+",
        "Require MSFragger 4.3+",
        "Require IonQuant 1.11.11+",
        "Require diaTracer 1.3.3+",
        "Require Python 3.9, 3.10, or 3.11",
        "Require EasyPQP 0.1.52+",
        "Upgrade Crystal-C to 1.5.9",
        "Upgrade MSBooster to 1.3.17",
        "Upgrade Philosopher to 5.1.2",
        "Upgrade PTM-Shepherd to 3.0.2"
    ));

    CHANGELOG.put("23.0", Arrays.asList(
        "FragPipe GUI:",
        "Create an installer for the Windows version",
        "Bundle Python and Python packages. In Windows, they will be installed automatically during the installation process",
        "Add Batch tab with ability to run a series of FragPipe runs ('jobs') in a batch and save/load job files",
        "Add GUI table editor for MSFragger detailed mass offsets",
        "Add workflow for TMT-based quantification using Bruker timsTOF (ddaPASEF) platform",
        "Add workflow for TMT data on Thermo Fisher Scientific Astral platform",
        "Add workflow for TMT35-plex quantification",
        "New tool for generating summary reports ('Generate summary report' option in the 'Run' tab). It will generate a summary report for the result in the 'output dir'",
        "Add 'export matched fragments' option to the 'Run' tab",
        "Automatically load the workflow when it is selected in the dropdown menu on the 'Workflow' tab. There is no 'Load' button anymore.",
        "Adjust the 'Download' window according to the changes of the tools downloading",
        "Use '@' to replace '-' for nonspecific and nocleavage enzymes",
        "Ignore the _uncalibrated and _calibrated files when loading the LC-MS files",
        "Print tools' versions to the log and workflow files",
        "Print each task's runtime to the end of the log",
        "Allow terminal characters in mass offset sites",

        "MSFragger version 4.2 full changelog can be found in https://msfragger.nesvilab.org/CHANGELOG.html. Major changes:",
        "Write MS1 to the calibrated and uncalibrated mzML files",
        "Write MS2 after calibration, deisotoping, and neutral loss removal to calibrated.mzML file",
        "Optimize the order of search and post-processing to significantly reduce the memory usage, especially in Astral DIA data",
        "Support for low resolution MS1/MS2 DIA and GPF-DIA data (Stellar)",

        "IonQuant version 1.11.9 full changelog can be found in https://ionquant.nesvilab.org/CHANGELOG.html. Major changes:",
        "Support the timsTOF ddaPASEF isobaric-labeling quant",
        "Add the chemical formula support to the isotopic label quant with the '--formula' parameter",
        "Significantly improve the quantification accuracy and precision",
        "Significantly optimize the memory footprint and speed",

        "diaTracer version 1.2.5 changelog can be found in https://diatracer.nesvilab.org/CHANGELOG.html. Major changes:",
        "Improved isotope grouping and filtering during diaPASEF data processing, resulting in smaller extracted psedo-MS/MS (diatracer.mzML) files and cleaner data, noticably benefiting open/mass-offset PTM searches",

        "MSBooster:",
        "Add IM model to the MSBooster panel",
        "Add a panel to take spectral library file in the MSBooster panel",
        "More robust HTTP requests for Koina model requests",
        "Reimplemented ion mobility features and ion mobility best model search",
        "AlphaPeptDeep recognizes more UniMod PTM entries",
        "New Koina models: AlphaPeptDeep CCS, UniSpec, MS2PIP timsTOF, MS2PIP TTOF5600, MS2PIP Immuno HCD, Prosit citrullination models",
        "Updated figures for mass offset RT/IM calibration",
        "Reduced memory requirements for mzML initialization",
        "Better support for C-terminal PTMs",
        "Added new spectral similarity features weighted spectral entropy, hypergeometric probability, and intersection",

        "Philosopher:",
        "Add group FDR filtering support for peptide- and ion-level",
        "Add 'Intensity', 'Resolution', and 'SNR' columns to psm.tsv for isobaric labeling data",
        "Propagate various columns to psm/ion/peptide/protein reports, including 'IMScore', 'Class', 'Is Decoy', 'Is Contaminant' and 'Qvalue'",
        "Fix the issue with peptide I/L substitution after razor assignment, thanks to David Hollenstein @hollenstein",
        "Fix bugs in peptide-to-protein mapping when locating peptides within proteins",
        "Fix a bug with PTM localization",
        "Fix bugs with PTM group-FDR filtering",

        "PTM-Shepherd:",
        "Support results with delta mass reported as a variable mod from MSFragger",
        "Add option to read MSFragger localization instead of re-localizing",
        "Overhaul internal PSM handling",
        "Improve internal spectrum handling",
        "Add glyco-only run mode option",

        "Isobaric quantification:",
        "Support the timsTOF isobaric-labeling quant",
        "Support TMT 35-plex",
        "Add 'min resolution' and 'min SNR' options",
        "Remove the 'top 3 ions' option",
        "Automatically generate TMT annotation files if they are not provided",
        "Reimplemented core functionality for improved efficiency and maintainability",
        "Redesigned report generation pipeline: eliminates temporary files and improves speed by over 50%",
        "Extended 'allow_overlabel' to support for user-defined labels",
        "Added new columns to output reports to provide more comprehensive information such as mapped proteins and genes",

        "Spectral library generation:",
        "Stop using the old UniMod for EasyPQP. Upgrade pyOpenMS to 3.3.0",
        "Not include amino acid masses in the modification mass string of the spectral library",

        "DIA Quantification:",
        "Bring the GPF-DIA data type code back",
        "Support DIA-NN 1.9 to 2.1.0. Convert the report.parquet to report.tsv.",
        "Rename the 'diann-output' folder to 'dia-quant-output'",
        "Generate site reports for the DIA data analysis",

        "Skyline:",
        "Overhaul the input and logic for Skyline document generation to make it more robust and user-friendly",
        "Rename the Skyline dir name, and move mod.xml to the Skyline dir",
        "Add precursor and fragment tolerance options to Skyline tab",

        "Various bug fixes and improvements",

        "Miscellaneous:",
        "Require Java 11+",
        "Require MSFragger 4.2+",
        "Require IonQuant 1.11.9+",
        "Require diaTracer 1.2.5+",
        "Require Python 3.9, 3.10, or 3.11",
        "Require EasyPQP 0.1.52+",
        "Upgrade Crystal-C to 1.5.8",
        "Upgrade MSBooster to 1.3.9",
        "Upgrade Percolator to 3.7.1",
        "Upgrade Philosopher to 5.1.1",
        "Upgrade PTM-Shepherd to 3.0.1",
        "Upgrade TMT-Integrator to 6.1.1",
        "Upgrade FragPipe-PDV to 1.4.4"
    ));

    CHANGELOG.put("22.0", Arrays.asList(
        "diaTracer tool for generating pseudo-MS/MS spectra from diaPASEF data, enabling spectrum-centric, direct DIA analysis (including nonspecific and PTM searches).",
        "Integration of Skyline in FragPipe (supporting DIA, DDA, and DDA glycoproteomics workflows).",
        "Support for MSFragger DDA+ (full isolation window search) analysis of ddaPASEF data.",
        "Support in MSBooster for using the Koina server for deep-learning predictions. Requires specifying the Koina URL.",
        "Support user-specified glycans and glycan modifications for glycoproteomics searches.",
        "Implement DIA glycoproteomics workflows.",
        "Significantly faster loading of Thermo raw files in MSFragger and IonQuant.",
        "Calculate and report more information useful for localizing the sites of modifications identified in open and mass-offset searches.",
        "Add photo-affinity labeling (PAL) chemoproteomics workflow.",
        "For DIA analysis, propagate the site localization, protein start, and protein end information to msstats.csv file.",
        "For DIA analysis, propagate the site localization to the DIA-NN's reports.",
        "For DIA analysis, propagate `Proteotypic`, `AllMappedProteins`, and `AllMappedGenes` columns to the DIA-NN reports.",
        "Generate MSstatsPTM input files.",
        "Add `nocleavage` option to the enzyme panel in the MSFragger tab.",
        "Add `analyze filter` dropdown to the MSFragger tab to only search MS/MS scans of the specified type (ITMS or FTMS).",
        "Change the default value of the IonQuant's minions to 1 (MaxLFQ normalization).",
        "Overhaul MSFragger and IonQuant config panels. MSFragger, IonQuant, and diaTracer need to be in the same folder. Specify the folder in the Config tab.",
        "Update the tool download panel",
        "Bundle Philosopher",
        "Upgrade the bundled JRE to version 17",
        "Require Java 11+",
        "Require MSFragger 4.1+",
        "Require IonQuant 1.10.27+",
        "Require Python 3.9, 3.10, or 3.11",
        "Require EasyPQP 0.1.44+",
        "Upgrade Crystal-C to 1.5.6",
        "Upgrade MSBooster to 1.2.31",
        "Upgrade Percolator to 3.6.5",
        "Upgrade TMT-Integrator to 5.0.9",
        "Various bug fixes and improvements"
    ));


    CHANGELOG.put("21.1", Arrays.asList(
        "Fix a bug in TMT-Integrator that in the single/multi-site reports, the site, protein start, and protein end are off by 1",
        "Fix a bug in MSBooster that using `,` as the decimal points in some regions",
        "Require MSFragger 4.0+",
        "Require Philosopher 5.1.0+",
        "Require IonQuant 1.10.12+",
        "Require Python 3.9",
        "Require EasyPQP 0.1.41+",
        "Upgrade MSBooster to 1.1.28",
        "Upgrade TMT-Integrator to 5.0.7"
    ));

    CHANGELOG.put("21.0", Arrays.asList(
        "Add support for the new MSFragger-DDA+ search mode (introduced in MSFragger 4.0). Data acquired in DDA mode (including wide-window DDA data) can now be annotated as `DDA+` (Workflow tab). MSFragger will perform full isolation window search, identifying multiple co-fragmented peptides from chimeric DDA spectra. This mode significantly boosts the number of IDs compared to conventional DDA search. DDA+ mode is compatible with close search-based DDA workflows (e.g., Default, LFQ-MBR, etc.).",
        "Add support for the detailed mass offset search mode (introduced in MSFragger 4.0). Each specified mass offset can have their own modification sites, neutral losses, and diagnostic ions. The detailed mass offsets are loaded from an external file (MSFragger tab). A sample mass offset file (mass_offset_template.tsv file) is available in the FragPipe/tools folder.",
        "Add new workflow for DIA-based phosphoproteomics: `DIA_SpecLib_Quant_Phospho`. This workflow includes site localization analysis via PTMProphet. The site localization information is then propagated to the precursor-level quantification tables (additional columns with site localization added to the DIA-NN generated report.pr_matrix.tsv file).",
        "In isobaric quantification workflows, switch to IonQuant for extraction of reporter ion intensities, MS1 intensities, and precursor purity calculation (Quant(Isobaric) tab). These steps were previously done using Philosopher LabelQuant and FreeQuant modules (now available as an option). As an additional benefit of using IonQuant, isobaric quantification workflows can now be used with Thermo's RAW files (i.e., without first converting to mzML).",
        "Significantly improve the speed of spectral library building",
        "Significantly improve the timsTOF ddaPASEF .d folder loading speed",
        "Add new module for downstream analysis of FPOP data (Downstream tab)",
        "Add `MT16-ubiquitination-K_tmt_or_ubiq` and `TMT16-ubiquitination-K_tmt_plus_ubiq` workflows",
        "Adjust parameters in DIA workflows for improved analysis of Thermo Fisher's Astral narrow-window DIA data",
        "Enable MSBooster and Percolator in the analysis of endogenous peptidome data (nonspecific_peptidome workflow).",
        "Add the DIA-NN executable file box (Config tab) to support custom (user-downloaded) DIA-NN versions. If the path is left empty, FragPipe uses the default DIA-NN version 1.8.2_beta_8 included in the FragPipe.",
        "Generate MSstats formatted output files in DIA workflows",
        "Generate MSstatsPTM formatted files in DDA label-free-quantification workflows",
        "Rename DIA-NN output files (`diann-output` to `report`)",
        "Add support for DIA-NN's QuantUMS quantification option (DIA-NN tab)",
        "Add support for TMT-0 and TMT-2 isobaric labelling (Quant(Isobaric) tab)",
        "The isobaric quant annotation files can be in different folders",
        "Add SDRF table writer",
        "Add a button to load variable modifications specified in MSFragger to PTMProphet command box (Validation tab)",
        "Add a docker image: https://hub.docker.com/r/fcyucn/fragpipe",
        "Improve generation of the annotation files for FragPipe-Analyst: http://fragpipe-analyst.nesvilab.org/",
        "Remove `add top N complementary` option (MSFragger tab)",
        "Mark Philosopher FreeQuant as deprecated",
        "Require MSFragger 4.0+",
        "Require Philosopher 5.1.0+",
        "Require IonQuant 1.10.12+",
        "Require Python 3.9",
        "Require EasyPQP 0.1.41+",
        "Upgrade MSBooster to 1.1.27",
        "Upgrade Percolator to 3.6.4",
        "Upgrade PTMShepherd to 2.0.6",
        "Upgrade FragPipe-PDV to 1.1.5",
        "Upgrade O-Pair to 1.1.0",
        "Upgrade TMT-Integrator to 5.0.6",
        "Various bug fixes and improvements"
    ));

    CHANGELOG.put("20.0", Arrays.asList(
        "Require MSFragger 3.8+",
        "Require Philosopher 5.0.0+",
        "Require IonQuant 1.9.8+",
        "Require Python 3.9",
        "Require EasyPQP 0.1.34+",
        "Add MBR support for MS1-based label quantification (IonQuant in Quant(MS1) tab)",
        "Add support for fractionated data in MS1-based label quantification (IonQuant in Quant(MS1) tab)",
        "Add two-pass search support (checkbox in Run tab). Generate new calibrated mzML files with identified scans, i.e. those reported in the `PSM.tsv` file, removed. This option also saves Percolator model files from the first search to be used in the second search, as well as the \"second pass\" workflow file to be loaded and used for the second search.",
        "Add group FDR support based on the group label defined in the MSFragger tab. This complements the existing group FDR options in Philosopher for modification-based group FDR filtering in Philosopher (--mod and --delta command line options, Validation tab).",
        "Add plexDIA support (DIA-NN tab).",
        "Add `Require precursor` option for MSFragger-DIA (MSFragger tab)",
        "Add `Reuse DIA fragment peaks` option for MSFragger-DIA (MSFragger tab)",
        "Add report top-N options for DDA, DIA, and GPF-DIA, respectively (MSFragger tab)",
        "Adjust the the `spectral processing` panel (MSFragger tab)",
        "Add Oxonium ion filter (Glyco tab)",
        "Add an option to choose one of the built-in Glycan databases or load a custom list (Glyco tab)",
        "Add mass filtering option for Glycan database load when not using combinations (Glyco tab)",
        "Support parsing glycan databases in alternate (\"kind\") MetaMorpheus format (Glyco tab)",
        "Rename the old `TMT10-acetyl` and `TMT16-acetyl` workflows as `TMT10-acetyl-noloc` and `TMT16-acetyl-noloc`. Revise `TMT10-acetyl` and `TMT16-acetyl` workflows to enable PTM-Prophet site localization.",
        "Add new `TMT10-ubiquitination-K_tmt_or_ubiq`, and `TMT10-ubiquitination-K_tmt_plus_ubiq` workflows that use PTM-Prophet for localization",
        "Add new `Open-quickscan` workflow for faster (but less sensitive and less accurate) Open search",
        "Tuned parameters in some built-in workflows",
        "Faster processing speed and reduced memory usage due to major improvements in IO operations and database reading in Philosopher",
        "Generate a single combined msstats.csv file for the TMT workflows",
        "Generate `MSstatsTMT_annotation.csv` file for MSstatsTMT",
        "Improved parsing of samples/conditions when preparing `experiment_annotation.tsv` file for FragPipe-Analyst",
        "Upgrade Crystal-C to 1.5.2",
        "Upgrade Percolator Windows version to 3.06",
        "Upgrade PTMProphet to 6.3.2",
        "Upgrade PTMShepherd to 2.0.5",
        "Upgrade FragPipe-PDV to 1.1.1",
        "Upgrade O-Pair to 1.1-rc2",
        "Upgrade TMT-Integrator to 4.0.5",
        "Various bug fixes and improvements"
    ));

    CHANGELOG.put("19.1", Arrays.asList(
        "Require MSFragger 3.7+",
        "Require Philosopher 4.8.0+",
        "Require IonQuant 1.8.10+",
        "Require EasyPQP 0.1.34+",
        "Add 'write uncalibrated mgf' checkbox",
        "Add Add iTRAQ4-phospho workflow",
        "Update iTRAQ4 workflow",
        "Rename 'combined_annotation.tsv' to 'experiment_annotation.tsv'",
        "Update the format of `experiment_annotation.tsv`",
        "Allow MSBooster for mass-offset search",
        "In GUI mode, do not load the tools' config paths from the workflow file",
        "Upgrade Crystal-C to 1.5.1",
        "Upgrade MSBooster to 1.1.11",
        "Upgrade DIA-Umpire to 2.3.2",
        "Various minor bug fixes and improvements"
    ));

    CHANGELOG.put("19.0", Arrays.asList(
        "Require Java 9+",
        "Require MSFragger 3.6+",
        "Require Philosopher 4.6.0+",
        "Require IonQuant 1.8.9+",
        "Require EasyPQP 0.1.34+",
        "Add O-Pair for O-Glycan localization",
        "Add downstream analysis tool SAINT",
        "Support PTM localization using PTMProphet for timsTOF .d and Thermo .raw formats",
        "Add --config-ionquant flag in headless mode",
        "Add \"delete calibrated mzML\" and \"delete temp files\" checkboxes",
        "Add \"open FragPipe-Analyst\" button",
        "Add \"remove contaminants\" checkbox to the \"FDR filter and report\" panel",
        "Add \"neutral loss\" checkbox to the speclib tab",
        "Add glycan database loader to Glyco tab",
        "Add mass-offset list loader to MSFragger tab",
        "Put DIA-NN's output fies to \"diann-output\" folder",
        "Put EasyPQP output files to \"eaasypqp_files\" directory",
        "Rename \"Open visualization window\" button to \"Open FragPipe-PDV viewer\"",
        "Remove \"Close visualization window\" button",
        "Write all TMT annotations to a single combined_annotation.txt file",
        "Upgrade DIA-NN to 1.8.2 beta 8",
        "Upgrade PTM-Shepherd to 2.0.3",
        "Upgrade TMT-Integrator to 4.0.4",
        "Upgrade DIA-Umpire to 2.3.1",
        "Upgrade MSBooster to 1.1.10",
        "Upgrade FP-PDV to 1.0.5",
        "Add more workflows",
        "Various minor bug fixes and improvements"
    ));

    CHANGELOG.put("18.0", Arrays.asList(
        "Require Java 9+",
        "Require MSFragger 3.5+",
        "Require Philosopher 4.2.2+",
        "Require IonQuant 1.7.30+",
        "Add new FragPipe-PDV visualization module",
        "Add the IonQuant configuration panel",
        "Add more workflows",
        "Upgrade DIA-NN to 1.8.1",
        "Upgrade PTM-Shepherd to 2.0.0",
        "Upgrade TMT-Integrator to 3.3.3",
        "Upgrade DIA-Umpire to 2.2.8",
        "Upgrade MSBooster to 1.1.4",
        "Upgrade Crystal-C to 1.4.4",
        "Various minor bug fixes and improvements"
    ));

    CHANGELOG.put("17.1", Arrays.asList(
        "Require MSFragger 3.4+",
        "Require Philosopher 4.1.0+",
        "Add Pierce iRT file",
        "Add `contam_` prefix to contaminants in the downloaded database",
        "Add more workflows",
        "Upgrade PTM-Shepherd to 1.2.6",
        "Upgrade IonQuant to 1.7.17",
        "Upgrade TMT-Integrator to 3.2.1",
        "Upgrade MSBooster",
        "Various minor bug fixes and improvements"
    ));

    CHANGELOG.put("17.0", Arrays.asList(
        "Require MSFragger 3.4+",
        "Require Philosopher 4.1.0+",
        "Add MSBooster 1.0 for deep learning based rescoring (Validation)",
        "Add glycan assignment with FDR control (PTM)",
        "Add DIA quantification with DIA-NN 1.8 (DIA Quant tab)",
        "Support two enzymes and N-terminal cutting enzyme (MSFragger tab)",
        "Support DDA, DIA, GPF-DIA, and DIA-Quant data types",
        "Upgrade PTM-Shepherd to 1.2.5",
        "Upgrade DIA-Umpire to 2.2.3",
        "Upgrade IonQuant to 1.7.16",
        "Upgrade TMT-Integrator to 3.2.0",
        "Various minor bug fixes and improvements"
    ));

    CHANGELOG.put("16.0", Arrays.asList(
        "Require MSFragger 3.3+",
        "Require Philosopher 4.0.0+",
        "Upgrade Crystal-C to 1.4.2",
        "Upgrade IonQuant to 1.7.5",
        "Upgrade TMT-Integrator to 3.0.0",
        "Upgrade PTMShepherd to 1.1.0",
        "Upgrade batmass-io to 1.23.4",
        "Add Percolator as an alternative to PeptideProphet",
        "Change how files are passed to ProteinProphet, IonQuant, and EasyPQP to bypass the Windows command length limitation",
        "Various minor bug fixes and improvements"
    ));

    CHANGELOG.put("15.0", Arrays.asList(
        "Require MSFragger 3.2+.",
        "Upgrade IonQuant to 1.5.5.",
        "Upgrade TMT-Integrator to 2.4.0.",
        "Upgrade PTMShepherd to 1.0.0.",
        "Upgrade DIA-Umpire-SE to 2.2.1 (support mzML, mzXML, and raw formats natively)",
        "Support download MSFragger automatically.",
        "Add a button to install/upgrade EasyPQP.",
        "Remove 'process each experiment separately' checkbox.",
        "Don't allow space in the path of MSFragger and Philosopher.",
        "Follow XDG specification for Unix.",
        "Upgrade the bundled JRE to 11.",
        "Automatically detect data types for .d and .raw."
    ));

    CHANGELOG.put("14.0", Arrays.asList(
        "Add PTMProphet.",
        "Upgrade Crystal-C to 1.3.2.",
        "Upgrade IonQuant to 1.4.4.",
        "Upgrade TMT-Integrator to 2.1.4.",
        "Upgrade PTM-Shepherd to 0.4.0.",
        "Require MSFragger 3.1+.",
        "Retire MsAdjuster. Using MSFragger's built-in isotope error correction module.",
        "New button to add contaminants and decoys to a fasta.",
        "Correct the path in interact-*.pep.xml file.",
        "Print related references after the job."
    ));

    CHANGELOG.put("13.0", Arrays.asList(
        "Brand new fragpipe, rebuilt almost from ground up",
        "TMT-Integrator, PTM-Shepherd, IonQuant included",
        "Spectral library generation with EasyPQP",
        "Workflows for easier quick-start and sharing"
    ));
    CHANGELOG.put("12.2", Arrays.asList(
        "Check FASTA file for presence of decoys before running PeptideProphet or Report",
        "Fix some Philosopher workspace related bugs",
        "Spectral library generation update",
        "IMQuant is now IonQuant"
    ));
    CHANGELOG.put("12.1", Arrays.asList(
        "IMQuant fixes after initial release."
    ));
    CHANGELOG.put("12.0", Arrays.asList(
        "Add IMQuant - quantitation for timsTOF.",
        "PTMShepherd updates - in-depth PTM analysis and reporting.",
        "Fix running FragPipe without an internet connection.",
        "Choice of default enzyme specifications in MSFragger config."
    ));

    CHANGELOG.put("11.0", Arrays.asList(
        "Parallel execution engine. Used only for PeptideProphet now, utilizing all CPU cores.",
        "DIA-Umpire requires MSConvert from ProteoWizard on Linux."
    ));

    CHANGELOG.put("10.0", Arrays.asList(
        "Add PTMShepherd with UI.",
        "Thermo RAW files and Bruker TimsTOF .d directories are supported. They do require "
            + "new MSFragger with 'ext' directory for libraries and additional binaries.",
        "Fix for changes to modification tables not always being propagated to config files "
            + "if the user didn't leave the editing field.",
        "Saving all the FragPipe options before run + buttons to Save/Load configurations.",
        "Fix iProphet command threads and how it's invoked when multi-experiment is enabled."
    ));

    CHANGELOG
        .put("9.4", Arrays.asList("Fixes to MSFragger Split program for very large databases."));

    CHANGELOG.put("9.3", Arrays.asList(
        "Calibrate masses option in MSFragger",
        "Custom ion series option in MSFragger",
        "Turning off usage of protxml file in Filter command when ProteinProphet is not run",
        "Query user if protxml files exist while ProteinProphet is not run",
        "'Print Decoys' option/checkbox for Report command",
        "Update CrystalC-1.0.5",
        "Checkbox for generating report in mzID format",
        "UI for downloading protein databases via philosopher"));

    CHANGELOG.put("9.1", Arrays.asList(
        "Fix Abacus command bug with unrecognized options from Filter command being carried over."));

    CHANGELOG.put("9.0", Arrays.asList(
        "Downstream tab groups all downstream processing tools in one place.",
        "Simplified Config tab with more links and hint.",
        "Much improved saving and restoring of edited fields.",
        "Support MSFragger 20190222"));

    CHANGELOG.put("8.8", Arrays.asList(
        "iProphet for peptide level reports.",
        "Moved all downstream tools (Peptide/Protein Prophet, Crystal-C) to a single tab.",
        "Simplified reports tab.",
        "Ask twice about loading defaults automatically.",
        "Removed decoy tag specification from command line fields. It's now always added implicitly."));

    CHANGELOG.put("8.7", Arrays.asList(
        "Support for new Philosopher 20181119, Report Abacus --protein flag."));

    CHANGELOG.put("8.6", Arrays.asList(
        "Updated nonspecific search default options.",
        "Colorized console output.",
        "Multiple UI fixes and updates."));

    CHANGELOG.put("8.5", Arrays.asList(
        "Updated spectral library generation. LCMS files are copied and deleted from the right locations.",
        "Multi-experiment protein level report.",
        "Multi-experiment quantitation",
        "Allow separate processing of input files one-by-one."));

    CHANGELOG.put("8.4", Arrays.asList(
        "Combined protein report for multiple file groups."));

    CHANGELOG.put("8.3", Arrays.asList(
        "LCMS files can be processed in separate groups.",
        "Python detection on Windows via registry.",
        "Python binary location can be specified manually."));

    CHANGELOG.put("8.1", Arrays.asList(
        "DIA-Umpire SE added as an optional component. Mark the checkbox on Config panel to enable."));

    CHANGELOG.put("8.0", Arrays.asList(
        "Added MSAdjuster, Crystal-C. Both packaged with the release, no extra downloads."));

    CHANGELOG.put("7.2", Arrays.asList(
        "Added database slicing via a python script (Requires "
            + "Python 3, NumPy, Pandas)."));

    CHANGELOG.put("7.1", Arrays.asList(
        "Added label free quantitation."));

    CHANGELOG.put("7.0", Arrays.asList(
        "MFFragger-GUI is now calledFragPipe.",
        "Clear out Fragger modification tables when loading new parameter files to avoid ghost entries.",
        "Update the github urls for checking new versions."));

    CHANGELOG.put("6.0.1", Arrays.asList(
        "Allow loading of empty-valued parameters from fragger *.properties files.",
        "Comments in fragger.properties won't overwrite non-commented properties anymore."));

    CHANGELOG.put("6.0", Arrays.asList(
        "Automatic updates for MSFragger",
        "mass_offsets parameter for MSFragger",
        "Lower default number of fragments required in Closed search to 4",
        "Improved tooltips in MSFragger tab",
        "Initial defaults are loaded for Closed search now instead of Open"));

    CHANGELOG.put("5.4", Arrays.asList(
        "Restore last location of MSfragger params file save/load operation.",
        "Show errors from loading msfragger.params files"));

    CHANGELOG.put("5.3", Arrays.asList(
        "Button for auto-detection of decoy prefixes",
        "When sequence DB changes, display the number of proteins.",
        "Auto-detect buggy cached --clevel option and change it to -2."));

    CHANGELOG.put("5.2", Arrays.asList(
        "Revert PeptideProphet --clevel option default to '-2' for Open Searching."));

    CHANGELOG.put("5.1", Arrays.asList(
        "Bug fixes for cross-tool decoy tag updates."));

    CHANGELOG.put("5.0", Arrays.asList(
        "Separate tab for sequence database.",
        "Display info about known compatibility of newer versions of Philosopher."));

    CHANGELOG.put("4.9", Arrays.asList(
        "Stop execution of the pipeline if one of the processes returns non-zero exit code.",
        "Colorize console output a bit, red color for errors.",
        "Button that redirects to the issue tracker online for bug reporting."));

    CHANGELOG.put("4.8", Arrays.asList(
        "Introduce notifications about update contents",
        "User-message can now be shown without a newer version available",
        "Added export button and context menu item to the console to simplify bug reporting by users."));

    CHANGELOG.put("4.7", Arrays.asList(
        "Support new packaging of MSFragger jar with onejar."));

    CHANGELOG.put("4.6", Arrays.asList(
        "Fix mixed up order of philosopher calls."
    ));

    CHANGELOG.put("4.5", Arrays.asList(
        "Show parsed versions of tools in the UI.",
        "Print detected versions of tools to console before each run."
    ));

    CHANGELOG.put("4.4", Arrays.asList(
        "Only run Philosopher workspace --clean/--init once per analysis."
    ));

    CHANGELOG.put("4.3", Arrays.asList(
        "Locale dependency fix for MSfragger parameters panel.",
        "Philosopher checks version comparing to GitHub at startup."
    ));

    CHANGELOG.put("4.2", Arrays.asList(
        "Fix the issue that Fragger panel constructor could cause IOException and prevent the whole app from loading."
    ));

    CHANGELOG.put("4.1", Arrays.asList(
        "Variable mod site definition warning text if cached from older versions.",
        "Java 9 warning for Fragger.",
        "Non-symmetric precursor mass tolerance and detection of \"[*\" for var mods.",
        "Cache fragger params after a dry-run or a real run."
    ));

    CHANGELOG.put("4.0", Arrays.asList(
        "Added version check for MSFragger-GUI itself, comparing to GitHub.",
        "Two way sync of decoy/tag prefix used by PeptideProphet and Philosopher Report.",
        "Fix how msfragger jar is auto-found.",
        "Added version to msfragger properties.",
        "MSFragger version check."
    ));
  }

  public static Map<String, List<String>> getChangelog() {
    return Collections.unmodifiableMap(CHANGELOG);
  }

  public static boolean isDevBuild() {
    return version().toLowerCase().contains("build");
  }

  public static String version() {
    return version(false);
  }

  public static String version(boolean includeProgramTitle) {
    Properties p = loadPropertiesWithIdeDebugHack();
    if (!p.containsKey(Version.PROP_VER)) {
      throw new IllegalStateException(String.format("Key '%s' not found in bundle '%s'",
          Version.PROP_VER, LOCAL_PATH_BUNDLE));
    }
    String v = p.getProperty(Version.PROP_VER);
    return includeProgramTitle ? String.format("%s v%s", PROGRAM_TITLE, v) : v;
  }

  private static String chop(String original, String toChop) {
    return original.endsWith(toChop) ?
        original.substring(0, original.length() - toChop.length()) :
        original;
  }

  /**
   * The release highlights and upgrade notes that open the GitHub release body of the version being
   * released. Rewrite them for each release.
   */
  private static final String RELEASE_HIGHLIGHTS = """
      ## FragPipe 25.0 — Release highlights

      The **Nesvizhskii Lab at the University of Michigan** is pleased to announce **FragPipe 25.0**, a major update to its computational platform for mass spectrometry-based proteomics. Four new tools developed in the lab — FragDIA, FragCast, FragNovo and FragViz — expand FragPipe's DIA capabilities and integrate deep learning, de novo peptide sequencing and interactive data visualization into the platform. The release also includes major improvements to existing tools, a redesigned user interface and simplified installation.

      ### Introducing new tools in FragPipe

      **FragDIA** is a new DIA peptide identification and quantification engine developed from the ground up for FragPipe. It is now the default engine for all built-in DIA workflows. FragDIA was designed with advanced applications such as chemoproteomics, glycoproteomics, labile PTM analysis and immunopeptidomics in mind. FragDIA complements FragPipe's existing spectrum-centric tools, providing a unified computational framework spanning spectrum-centric, hybrid and fully peptide-centric approaches.

      FragDIA supports mzML, Thermo .raw and Bruker .d data, including diaPASEF and FAIMS, and three complementary spectral library strategies.

      - **EmpLib** — Empirical libraries generated from DDA, DIA or combined DDA and DIA data.
      - **PredLib** — Fully predicted libraries generated by FragCast, with or without transfer learning.
      - **Screened PredLib** — Libraries predicted by FragCast after MSFragger screening, particularly useful for large search spaces such as immunopeptidomics.

      A two-pass search builds an experiment-specific library from first-pass identifications across runs. First-pass results can be cached and reused for large-scale and distributed processing. FragDIA supports internally generated and externally supplied decoys, run-specific and global FDR control, and sequential FDR filtering at the precursor, peptide and protein levels. It performs PTM site localization directly from DIA data, generates site-level quantitative reports, and supports multiplexed DIA (mTRAQ, dimethyl and SILAC). Results can be inspected in FragViz and exported for statistical analysis with MSstats.

      **FragCast** is a new deep learning engine for predicting retention time, ion mobility (1/K0) and MS2 fragment intensities. It is now the default prediction model for MSBooster rescoring and powers the 'Transfer Learning' and 'Predicted Library' functions on the new 'Library Builder' tab.

      Both prediction and transfer learning run efficiently on the CPU, without requiring a GPU or Python. FragCast can fine-tune its models on your own data, and the resulting models can be used for both MSBooster rescoring and spectral library prediction. FragCast supports modifications defined in UniMod, as well as custom modifications specified by elemental composition.

      **FragNovo** brings de novo peptide sequencing to FragPipe through the new 'De Novo' tab. Its integration with MSFragger allows users to discover potentially novel peptides alongside conventional database search identifications. FragNovo can fine-tune its models on the database search results from the same experiment, adapting them to the instrument and samples for improved prediction accuracy.

      FragNovo predictions are integrated into `psm.tsv`, indicating whether they agree with the database search. Confident predictions are also reported for previously unidentified spectra. Each prediction is classified relative to the reference proteome as a database peptide, an isobaric variant or a novel sequence. FragNovo generates an augmented FASTA database for further evaluation of novel candidates in a second database search.

      FragNovo runs efficiently on the CPU without requiring a GPU and comes with six pretrained models.

      - **Tryptic** — Orbitrap DDA, Orbitrap DIA and timsTOF diaPASEF.
      - **Nonspecific (e.g., HLA)** — Orbitrap DDA, timsTOF ddaPASEF and timsTOF diaPASEF.

      For DIA data, FragNovo operates on pseudo-MS/MS spectra generated by diaTracer for diaPASEF data and DIA-Umpire for Orbitrap DIA data.

      **FragViz** is a new integrated viewer for exploring, validating and sharing FragPipe results, accessible through 'Open FragViz' on the 'Downstream' tab. It links protein, peptide, PSM and modification site tables to the underlying experimental evidence, including:

      - Annotated MS2 spectra
      - Mirror plots against predicted or library spectra
      - Protein sequence coverage
      - MS1 and MS2 extracted-ion chromatograms

      FragViz also provides dedicated views for FragDIA, GlycoReporter and FPOP-Reporter results, including ion mobility visualization for timsTOF DIA data. The 'Analyst' tab supports differential expression analysis, QC and pathway enrichment. The 'Explore' tab allows users to search raw data for specific peptides or diagnostic ions and annotate any spectrum with any peptide sequence.

      FragViz automatically generates a summary report (`fragpipe-report.pdf`) after each run. Results can also be packaged into portable `.fragviz` projects for sharing with collaborators.

      ### Citing FragPipe 25.0

      Manuscripts describing FragDIA, FragCast, FragNovo, FragViz and other new tools introduced in this release are in preparation. Until these manuscripts are published, please cite [FragPipe 25.0](https://fragpipe.nesvilab.org/).

      ## Upgrading from FragPipe 24.0

      - **System requirements.** Linux requires Java 17 or newer and glibc 2.28 or newer. The Windows installer includes the Java runtime. Python and Mono are no longer required.
      - **DIA workflows.** FragDIA is now the default engine for all built-in DIA workflows. When loading a saved DIA workflow, check the selected engine under **Quant > DIA**.
      - **DIA-NN** remains supported as an optional external tool. FragPipe no longer bundles it. Versions from 1.8.2 beta 8 (previously bundled with FragPipe) through 2.7 are supported, although PDF reports may not be generated with some versions. To use DIA-NN, specify the path to the executable under **Quant > DIA > DIA-NN executable**.
      - **Workflow changes.** The former `DIA_SpecLib_Quant` workflows are now `DIA-EmpLib`, `DIA-EmpLib_Phospho` and `DIA-EmpLib_Ubiq`. See the FragPipe GUI changelog for other renamed, consolidated and removed workflows.
      - **Predicted libraries.** FragPipe now writes predicted spectral libraries in Parquet format by default. If your downstream scripts expect `.speclib` files, update them to use Parquet or TSV.
      - **PTM site localization.** FragPipe loads workflows saved in 24.0 or earlier with **PTM site localization** turned off. Re-enable it on the **Validation** tab if needed.
      - **FPOP.** FPOP settings from 24.0 workflows do not carry over. Re-enter them under **Special Reports > FPOP**.
      - **TMT-Integrator.** The parameter file format has changed to support hyperplexing. If you supply a custom TMT-Integrator parameter file, update its channel and reference settings to use the new subplex parameters.
      - **Custom workflows.** If you use mod tags or IonQuant labels on residues with a fixed modification, update them to include the fixed modification mass. For example, use `K(343.2059)` for GG on TMT-labelled K.
      - **Calibrated spectra.** FragPipe now deletes calibrated spectra and certain other intermediate files after every run, even when **Delete temp files** is unchecked.
      """;

  /** A changelog line that points to a tool's own changelog, e.g. "MSFragger version 4.4 full changelog can be found at URL. Major changes:". */
  private static final Pattern TOOL_CHANGELOG_LINK = Pattern.compile(
      "(\\S+) version (\\S+) (?:full )?changelog can be found (?:at|in) (\\S+?)\\.?(?: Major changes:)?");

  /** Turns a CHANGELOG entry into Markdown: a line ending with ':' starts a section, the others are list items. */
  private static String changelogMarkdown(String change) {
    Matcher m = TOOL_CHANGELOG_LINK.matcher(change);
    if (m.matches()) {
      return "\n### " + m.group(1) + " version " + m.group(2) + "\n\n"
          + "[Full " + m.group(1) + " changelog](" + m.group(3) + ")\n\n";
    }
    if (change.endsWith(":")) {
      return "\n### " + change.substring(0, change.length() - 1) + "\n\n";
    }
    if (change.equals("Various bug fixes and improvements")) {
      return "\n" + change + "\n";
    }
    return "- " + change + "\n";
  }

  /**
   * Prints the GitHub release body in Markdown. To print it using just the jar file use:<br/>
   * <code>java -cp ./build/install/fragpipe-" + Version.version() + "/lib/* org.nesvilab.fragpipe.Version true 1</code>
   *
   * @param args The 1st param is a boolean whether to print the release highlights, download and
   *             run instructions before the changelog. Use true, to indicate "yes", any other
   *             string for "no". The 2nd parameter is an integer how many versions back worth of
   *             changelog to print.
   */
  public static void main(String[] args) {
    Locale.setDefault(Locale.US);
    int maxVersionsToPrint = 0;
    boolean printGihubPreamble = true;
    if (args != null && args.length > 0) {
      printGihubPreamble = Boolean.parseBoolean(args[0]);

      if (args.length > 1) {
        try {
          long num = Long.parseLong(args[1]);
          maxVersionsToPrint = num > Integer.MAX_VALUE ? Integer.MAX_VALUE : (int) num;
        } catch (Exception e) {
          System.err.println("Unrecognized 2nd parameter. "
              + "Should be no params or an integer for how many versions"
              + " back to print changelog for.");
        }
      }
    }

    final String version = version();
    if (printGihubPreamble) {
      final String zipFn = String.format("%s-%s-linux.zip", PROGRAM_TITLE, version);
      final String installerFn = String.format("%s-%s-installer.exe", PROGRAM_TITLE, version);
      String githubReleaseMessage = RELEASE_HIGHLIGHTS
          + "\n## Downloading\n\n"
          + "- Download FragPipe " + version + " from [https://fragpipe.info/fragpipe/](https://fragpipe.info/fragpipe/). Eligible academic users register with an institutional email address, accept the University of Michigan Academic License Agreement and the Thermo RawFileReader and Bruker TDF-SDK license agreements, and verify the email address. License keys are available for Bioconda users and web-server administrators.\n"
          + "- " + installerFn + " is for Windows. You will need to install it. Java runtime is bundled.\n"
          + "- " + zipFn + " is for Linux. You will need Java 17+ and glibc 2.28+ to run.\n"
          + "- **Commercial licensing and access.** Non-academic users must contact Fragmatics at [info@fragmatics.com](mailto:info@fragmatics.com) to purchase or confirm their license and access the tools.\n"
          + "\n## Running\n\n"
          + "- On Windows, install FragPipe using the installer. Then double-click the `FragPipe " + version + "` shortcut in the Start menu or on the desktop.\n"
          + "- On Linux, unzip the file and run the shell script in the `bin` subdirectory.\n";

      System.out.println(githubReleaseMessage);
    }

    StringBuilder sb = new StringBuilder();
    sb.append("## Changelog\n");
    int cnt = 0;
    for (Map.Entry<String, List<String>> e : CHANGELOG.descendingMap().entrySet()) {
      if (maxVersionsToPrint > 0 && ++cnt > maxVersionsToPrint) {
        break;
      }
      if (maxVersionsToPrint != 1) {
        sb.append("\n**v").append(e.getKey()).append("**\n");
      }
      for (String change : e.getValue()) {
        sb.append(changelogMarkdown(change));
      }
    }
    System.out.print(sb);
  }

  private static Properties loadPropertiesWithIdeDebugHack() {
    Properties props = new Properties();
    try {
      ResourceBundle bundle = ThisAppProps.getLocalBundle();
      bundle.keySet().forEach(k -> props.setProperty(k, bundle.getString(k)));
    } catch (Exception e) {
      log.debug("Could not load local Bundle for fragpipe, retrying with properties", e);
      try {
        Properties p = new Properties();
        Path path = Paths
            .get(".").toAbsolutePath().resolve("src").resolve(LOCAL_PATH_BUNDLE + ".properties");
        p.load(Files.newBufferedReader(path));
        p.stringPropertyNames().forEach(k -> props.setProperty(k, p.getProperty(k)));
      } catch (IOException ex) {
        log.error("Could not load local Bundle for fragpipe at all", ex);
      }
    }
    return props;
  }
}
