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

import static org.nesvilab.fragpipe.cmd.ToolingUtils.JFREECHART_JAR;
import static org.nesvilab.fragpipe.cmd.ToolingUtils.PARQUET_READER_JARS;
import static org.nesvilab.fragpipe.cmd.ToolingUtils.generateLFQExperimentAnnotation;
import static org.nesvilab.fragpipe.cmd.ToolingUtils.writeIsobaricQuantExperimentAnnotation;
import static org.nesvilab.fragpipe.messages.MessagePrintToConsole.toConsole;
import static org.nesvilab.fragpipe.tabs.TabWorkflow.manifestExt;
import static org.nesvilab.utils.SwingUtils.showErrorDialogWithStacktrace;

import java.awt.Component;
import java.io.BufferedWriter;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;
import javax.swing.JOptionPane;
import org.apache.maven.artifact.versioning.DefaultArtifactVersion;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.messages.NoteConfigIonQuant;
import org.nesvilab.fragpipe.tabs.TabRun;
import org.nesvilab.fragpipe.tabs.TabWorkflow.InputDataType;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracerOutput;
import org.nesvilab.fragpipe.tools.fragger.Mod;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class CmdIonquant extends CmdBase {
  private static final Logger log = LoggerFactory.getLogger(CmdIonquant.class);

  public static final String NAME = "IonQuant";
  public static final String JAR_IONQUANT_MAIN_CLASS = "ionquant.IonQuant";
  /** The jars ahead of IonQuant's on its class path. The Parquet ones read peptide_target_decoy.parquet for --globalpepfdr. */
  public static final String[] JAR_DEPS = Stream.concat(Stream.of(JFREECHART_JAR), Arrays.stream(PARQUET_READER_JARS)).toArray(String[]::new);
  private static final List<String> SUPPORTED_FORMATS = Arrays.asList("mzML", "mzXML");
  private static final DefaultArtifactVersion EXTENDED_AA_MIN_VERSION = new DefaultArtifactVersion("1.12.5");
  private static final DefaultArtifactVersion MBR_WITHIN_GROUP_MIN_VERSION = new DefaultArtifactVersion("1.12.7");
  private static final DefaultArtifactVersion GLOBAL_PEPTIDE_FDR_MIN_VERSION = new DefaultArtifactVersion("1.16.2");

  /** The peptide-level FDR (--pep) of the run's philosopher filter, which IonQuant applies across experiments, or null for none. */
  private Double philosopherPeptideFdr = null;

  /** The {@code --modlist} file in the work dir, shared by every IonQuant of a run. */
  public static final String MOD_MASS_LIST_FILE = "modmasses_ionquant.txt";

  // IonQuant corrects each --light, --medium, and --heavy mass to the closest --modlist mass and stops if none is within this tolerance. Masses smaller than it are treated as unmodified.
  static final double LABEL_MASS_TOLERANCE = 0.001;
  // The pattern IonQuant uses to parse --light, --medium, and --heavy.
  static final Pattern LABEL_PATTERN = Pattern.compile("([A-Znc*]+)([0-9.+-]+)");

  public CmdIonquant(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }


  @Override
  public String getCmdName() {
    return NAME;
  }

  /**
   * The masses for IonQuant's --modlist. psm.tsv reports a site's whole mod mass, so a variable mod or mass offset on a site
   * with a fixed mod or an extended amino acid is listed summed with it too. A protein terminus also carries the
   * peptide-terminal fixed mod.
   */
  public static Set<Float> modMasses(List<Mod> fixedMods, Set<Float> varModMasses, Set<Float> massOffsets, Set<Float> extendedAAMasses) {
    final Set<Float> siteMasses = new TreeSet<>(extendedAAMasses);
    final Map<String, Float> fixedMassBySite = new HashMap<>();
    for (Mod mod : fixedMods) {
      if (mod != null && mod.isEnabled && mod.sites != null && !mod.sites.trim().isEmpty() && Math.abs(mod.massDelta) > 0.01) {
        siteMasses.add(mod.massDelta);
        fixedMassBySite.put(mod.sites.trim(), mod.massDelta);
      }
    }
    for (String[] termini : new String[][]{{"N-Term Peptide", "N-Term Protein"}, {"C-Term Peptide", "C-Term Protein"}}) {
      if (fixedMassBySite.containsKey(termini[0]) && fixedMassBySite.containsKey(termini[1])) {
        siteMasses.add(fixedMassBySite.get(termini[0]) + fixedMassBySite.get(termini[1]));
      }
    }

    final Set<Float> deltas = new TreeSet<>(varModMasses);
    deltas.addAll(massOffsets);
    final Set<Float> masses = new TreeSet<>(deltas);
    masses.addAll(siteMasses);
    for (float siteMass : siteMasses) {
      for (float delta : deltas) {
        masses.add(siteMass + delta);
      }
    }
    return masses;
  }

  /**
   * Whether to pass --extended-aa 1, which keeps peptides differing only in extended amino acid (X) masses apart. IonQuant
   * before 1.12.5 exits on the unknown flag, and IonQuant exits when it is combined with labelling quantification
   * (--light, --medium, --heavy), so both quantify without it.
   */
  static boolean passExtendedAA(boolean useExtendedAAs, String ionquantVersion, boolean isLabeling) {
    if (!useExtendedAAs) {
      return false;
    }
    if (ionquantVersion == null || new DefaultArtifactVersion(ionquantVersion.trim()).compareTo(EXTENDED_AA_MIN_VERSION) < 0) {
      log.warn("IonQuant {} does not support extended amino acids ({}+ is required), so peptides differing only in extended amino acids are quantified together.", ionquantVersion, EXTENDED_AA_MIN_VERSION);
      return false;
    }
    if (isLabeling) {
      log.warn("IonQuant does not support extended amino acids with labelling quantification, so peptides differing only in extended amino acids are quantified together.");
      return false;
    }
    return true;
  }

  /**
   * Whether MBR takes the donor runs of each run only from runs with the same Experiment: MBR is on and "MBR only within
   * the same Experiment" is checked. The box is greyed out without MBR but keeps its value, which then has no effect.
   * Only then are --mbrwithingroup and --manifest passed, because IonQuant before 1.12.7 exits on unknown flags, and only
   * then is IonQuant 1.12.7 required.
   */
  static boolean isMbrWithinGroup(Map<String, String> uiCompsRepresentation) {
    return uiCompsRepresentation != null
        && "1".equals(uiCompsRepresentation.get("ionquant.mbrwithingroup"))
        && "1".equals(uiCompsRepresentation.get("ionquant.mbr"));
  }

  /**
   * Whether the IonQuant takes --mbrwithingroup. Unlike --extended-aa, a checked box is not ignored for an older IonQuant,
   * because MBR would then take donor runs from every Experiment, so the run stops instead.
   */
  static boolean supportsMbrWithinGroup(String ionquantVersion) {
    return ionquantVersion != null && new DefaultArtifactVersion(ionquantVersion.trim()).compareTo(MBR_WITHIN_GROUP_MIN_VERSION) >= 0;
  }

  /** Whether the IonQuant takes --globalpepfdr. IonQuant before 1.16.2 exits on the unknown flag. */
  static boolean supportsGlobalPeptideFdr(String ionquantVersion) {
    return ionquantVersion != null && new DefaultArtifactVersion(ionquantVersion.trim()).compareTo(GLOBAL_PEPTIDE_FDR_MIN_VERSION) >= 0;
  }

  /**
   * Makes IonQuant filter the combined tables at the peptide-level FDR of philosopher filter (--pep, the Peptide FDR of
   * the FDR filter and report panel), computed across all experiments from the peptide_target_decoy.parquet
   * philosopher filter writes in each (--globalpepfdr). Only the label-free and MS1 labeling IonQuant takes it, not the
   * TMT ones. An IonQuant before 1.16.2 runs without it, and so does an IonQuant whose run has no philosopher filter
   * step: the workspaces may hold no peptide_target_decoy.parquet, or one from another filter than the psm.tsv
   * IonQuant quantifies. A resumed run that skips the filter step it had still has that step.
   *
   * @param isFilterRun whether the run has the philosopher filter step
   * @param peptideFdr the --pep philosopher filter gets ({@link CmdPhilosopherFilter.Thresholds#pep})
   */
  public void setPhilosopherFilter(boolean isFilterRun, double peptideFdr) {
    if (isFilterRun) {
      this.philosopherPeptideFdr = peptideFdr;
    } else {
      this.philosopherPeptideFdr = null;
      toRunConsole("IonQuant: the run has no Philosopher filter step, so the combined tables are not filtered at the peptide-level FDR across experiments.");
    }
  }

  /** Prints a note to the Run tab's console. The log is no place for it: logback's root level hides info and warnings. */
  private static void toRunConsole(String message) {
    final TabRun tabRun = Bus.getStickyEvent(TabRun.class);
    if (tabRun != null) {
      toConsole(message, tabRun.console);
    }
  }

  /**
   * The flags for MBR within the same Experiment. IonQuant reads each run's Experiment from the manifest FragPipe writes to
   * the work dir after every tool is configured and before any runs, so the path is built here, not read.
   */
  static List<String> mbrWithinGroupFlags(Path wd) {
    return Arrays.asList("--mbrwithingroup", "1", "--manifest", wd.resolve("fragpipe-files" + manifestExt).toAbsolutePath().normalize().toString());
  }

  /**
   * Why IonQuant cannot quantify the LC-MS files, or null if it can. IonQuant does not support the pseudo-MS/MS spectra of
   * DIA-Umpire and diaTracer, and diaTracer output takes the place of every .d typed DIA, GPF-DIA or DIA-Lib that MSFragger
   * searches, whatever the workflow says. DIA-Umpire output is not looked for, because running DIA-Umpire disables the DDA MS1 (IonQuant) panel
   * of the Quant tab.
   */
  static String diaTracerProblem(Collection<InputLcmsFile> lcmsFiles) {
    for (InputLcmsFile f : lcmsFiles) {
      if (DiaTracerOutput.isOutput(f.getPath())) {
        return "IonQuant does not support DIA-Umpire/diaTracer pseudo-MS/MS spectra, but it would quantify the diaTracer output "
            + "of the timsTOF (.d) files typed DIA, GPF-DIA or DIA-Lib, such as <b>" + f.getPath().getFileName() + "</b>. "
            + "Uncheck <b>Run IonQuant</b> or <b>Run TMT-Integrator</b> in the Quant tab, "
            + "or change the data type of those files in the Workflow tab.";
      }
    }
    return null;
  }

  public boolean configure(Component comp,
      Path extLibsThermo,
      Path extLibsBruker,
      Path binIonQuant,
      int ramGb,
      Map<String, String> uiCompsRepresentation,
      InputDataType dataType,
      Map<InputLcmsFile, List<Path>> lcmsToFraggerPepxml,
      Map<LcmsFileGroup, Path> mapGroupsToProtxml,
      int nThreads,
      Set<Float> modMassSet,
      boolean modMassListAppendedLater,
      boolean isDryRun,
      boolean generateSiteReport,
      boolean generateMSstatsInput,
      boolean writeExperimentAnnotation,
      boolean useExtendedAAs) {
    return configure(comp,
        extLibsThermo,
        extLibsBruker,
        binIonQuant,
        ramGb,
        uiCompsRepresentation,
        dataType,
        lcmsToFraggerPepxml,
        mapGroupsToProtxml,
        nThreads,
        modMassSet,
        modMassListAppendedLater,
        isDryRun,
        true,
        false,
        generateSiteReport,
        generateMSstatsInput,
        20,
        "MS2",
        "tmt10",
        null,
        writeExperimentAnnotation,
        null,
        null,
        null,
        useExtendedAAs);
  }

  public boolean configure(Component comp,
      Path extLibsThermo,
      Path extLibsBruker,
      Path binIonQuant,
      int ramGb,
      Map<String, String> uiCompsRepresentation,
      InputDataType dataType,
      Map<InputLcmsFile, List<Path>> lcmsToFraggerPepxml,
      Map<LcmsFileGroup, Path> mapGroupsToProtxml,
      int nThreads, Set<Float> modMassSet,
      boolean modMassListAppendedLater, // more masses will be appended to the mass list at runtime (GlycoShepherd or PTM-Shepherd via AppendFile, or MBG), so it is incomplete now
      boolean isDryRun,
      boolean performMS1Quant,
      boolean performIsobaricQuant,
      boolean generateSiteReport,
      boolean generateMSstatsInput,
      float isoTol,
      String isoLevel,
      String isoType,
      Map<LcmsFileGroup, Path> annotationMap,
      boolean writeExperimentAnnotation,
      String hyperLight,
      String hyperMedium,
      String hyperHeavy,
      boolean useExtendedAAs) {

    initPreConfig();

    final String diaTracerProblem = diaTracerProblem(lcmsToFraggerPepxml.keySet());
    if (diaTracerProblem != null) {
      SwingUtils.showErrorDialog(comp, diaTracerProblem, NAME + " Error");
      return false;
    }

    List<String> sup = new ArrayList<>(SUPPORTED_FORMATS);
    if (extLibsBruker != null) {
      sup.add("d");
    }
    if (extLibsThermo != null) {
      sup.add("raw");
    }
    if (!checkCompatibleFormats(comp, lcmsToFraggerPepxml, sup)) {
      return false;
    }

    final List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(JAR_DEPS));
    if (classpathJars == null) {
      return false;
    }

    List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());

    if (Fragpipe.headless) {
      cmd.add("-Djava.awt.headless=true"); // In some rare case, the server does not have X11 but DISPLAY env var is set, which crashes the headless mode. Setting the headless env to true to prevent the crash.
    }

    cmd.add("-Xmx" + ramGb + "G");

    if (extLibsBruker != null) {
      cmd.add(createJavaDParamString("libs.bruker.dir", extLibsBruker.toString()));
    } else {
      if (lcmsToFraggerPepxml.keySet().stream().anyMatch(f -> f.getPath().getFileName().toString().toLowerCase().endsWith(".d"))) {
        SwingUtils.showErrorDialog(comp, "When processing .d files IonQuant requires native Bruker libraries, which come with MSFragger in its ext/bruker folder. " + ToolsFolder.reinstallAdvice(), NAME + " Error");
        return false;
      }
    }

    if (extLibsThermo != null) {
      cmd.add(createJavaDParamString("libs.thermo.dir", extLibsThermo.toString()));
    } else {
      if (lcmsToFraggerPepxml.keySet().stream().anyMatch(f -> f.getPath().getFileName().toString().toLowerCase().endsWith(".raw"))) {
        SwingUtils.showErrorDialog(comp, "When processing .RAW files IonQuant requires native Thermo libraries, which come with MSFragger in its ext/thermo folder. " + ToolsFolder.reinstallAdvice(), NAME + " Error");  
        return false;
      }
    }

    cmd.add("-cp");
    cmd.add(constructClasspathString(classpathJars, binIonQuant));
    cmd.add(JAR_IONQUANT_MAIN_CLASS);
    Path licensePath = FragpipeLocations.locateLicense();
    if (licensePath != null) {
      cmd.add("--license");
      cmd.add(licensePath.toAbsolutePath().normalize().toString());
    }
    cmd.add("--threads");
    cmd.add(String.valueOf(nThreads));
    cmd.add("--perform-ms1quant");
    cmd.add(performMS1Quant ? "1" : "0");
    cmd.add("--perform-isoquant");
    cmd.add(performIsobaricQuant ? "1" : "0");
    cmd.add("--isotol");
    cmd.add(String.valueOf(isoTol));
    cmd.add("--isolevel");
    if (isoLevel.equals("MS2")) {
      cmd.add("2");
    } else if (isoLevel.equals("MS3")) {
      cmd.add("3");
    } else if (isoLevel.equals("ZOOM-HR")) {
      cmd.add("4");
    }
    cmd.add("--isotype");
    cmd.add(isoType);
    cmd.add("--ionmobility");
    cmd.add(dataType == InputDataType.ImMsTimsTof ? "1" : "0");
    cmd.add("--site-reports");
    cmd.add(generateSiteReport ? "1" : "0");
    cmd.add("--msstats");
    cmd.add(generateMSstatsInput ? "1" : "0");

    if (annotationMap != null && !annotationMap.isEmpty()) {
      for (Map.Entry<LcmsFileGroup, Path> annotation : annotationMap.entrySet()) {
        String a = wd.resolve(annotation.getKey().name).resolve("psm.tsv").toString();
        String b = annotation.getValue().toAbsolutePath().normalize().toString();
        if (a.contains("=") || b.contains("=")) {
          SwingUtils.showErrorDialog(comp, "There are '=' sign in " + a + " or " + b + ". Please rename the file or directory.", "Error");
          return false;
        }
        cmd.add("--annotation");
        cmd.add(a + "=" + b);
      }
    }

    // always set min exp to 1
    cmd.add("--minexps");
    cmd.add("1");

    final long namedExpCount = mapGroupsToProtxml.keySet().stream().map(group -> group.name).filter(StringUtils::isNotBlank).distinct().count();
    final boolean isMultidir = namedExpCount > 0;
    boolean isLabeling = false;
    Map<String, String> labels = new LinkedHashMap<>(); // the --light, --medium, and --heavy values passed to IonQuant

    if (uiCompsRepresentation == null || uiCompsRepresentation.isEmpty()) { // Most sensitivity options without MBR or MaxLFQ for the Isobaric quantification
      cmd.add("--mbr");
      cmd.add("0");
      cmd.add("--maxlfq");
      cmd.add("0");
      cmd.add("--requantify");
      cmd.add("0");
      cmd.add("--mztol");
      cmd.add("10");
      cmd.add("--imtol");
      cmd.add("0.05");
      cmd.add("--rttol");
      cmd.add("1");
      cmd.add("--normalization");
      cmd.add("0");
      cmd.add("--minisotopes");
      cmd.add("1");
      cmd.add("--minscans");
      cmd.add("1");
      cmd.add("--writeindex");
      cmd.add("0");
      cmd.add("--tp");
      cmd.add("0");
      cmd.add("--minfreq");
      cmd.add("0");
      cmd.add("--minions");
      cmd.add("1");
      cmd.add("--locprob");
      cmd.add("0");
      cmd.add("--uniqueness");
      cmd.add("0");

      if (hyperLight != null && !hyperLight.isEmpty()) {
        cmd.add("--light");
        cmd.add(hyperLight);
        isLabeling = true;
        labels.put("light", hyperLight);
      }
      if (hyperMedium != null && !hyperMedium.isEmpty()) {
        cmd.add("--medium");
        cmd.add(hyperMedium);
        isLabeling = true;
        labels.put("medium", hyperMedium);
      }
      if (hyperHeavy != null && !hyperHeavy.isEmpty()) {
        cmd.add("--heavy");
        cmd.add(hyperHeavy);
        isLabeling = true;
        labels.put("heavy", hyperHeavy);
      }
    } else {
      List<String> dynamicParams = Arrays.asList(
          "mbr",
          "maxlfq",
          "requantify",
          "mztol",
          "imtol",
          "rttol",
          "mbrmincorr",
          "mbrrttol",
          "mbrimtol",
          "mbrtoprun",
          "ionfdr",
          "proteinfdr",
          "peptidefdr",
          "normalization",
          "minisotopes",
          "intensitymode",
          "minscans",
          "writeindex",
          "light",
          "medium",
          "heavy",
          "tp",
          "minfreq",
          "minions",
          "excludemods",
          "locprob",
          "uniqueness",
          "formula"
      );

      boolean mbrOffForOneFile = false;
      for (String dynamicParam : dynamicParams) {
        String v = getOrThrow(uiCompsRepresentation, StringUtils.prependOnce(dynamicParam, "ionquant."));
        if ("mbr".equalsIgnoreCase(dynamicParam) && "1".equals(v)) {
          // it's mbr
          if (lcmsToFraggerPepxml.size() == 1) {
            // MBR needs at least two runs. Turn it off for this run instead of stopping.
            v = "0";
            mbrOffForOneFile = true;
            final TabRun tabRun = Bus.getStickyEvent(TabRun.class);
            if (tabRun != null) {
              toConsole("IonQuant: only one LCMS file, so match-between-runs (MBR) is disabled for this run.", tabRun.console);
            }
          } else if (!isMultidir) {
            SwingUtils.showErrorDialog(comp, "IonQuant with MBR requires designating LCMS runs to experiments. Please assign the experiment groups in the 'Workflow' tab, and make sure that 'Empirical Library' is unchecked in the 'Library Builder' tab. Or uncheck 'Match between runs (MBR)' in the Quant tab.", NAME + " Error");
            return false;
          }
        }
        if (StringUtils.isNotBlank(v)) {
          if ((dynamicParam.contentEquals("light") || dynamicParam.contentEquals("medium") || dynamicParam.contentEquals("heavy"))) {
            if (getOrThrow(uiCompsRepresentation, "ionquant.use-labeling").contentEquals("false")) { // IonQuant does not have use-labeling parameter. If use-labeling = false, do not write light, medium, or heavy so that IonQuant won't run in label quant model.
              continue;
            }
            isLabeling = true;
            labels.put(dynamicParam, v);
          }

          cmd.add("--" + dynamicParam);
          cmd.add(v);
        }
      }

      // With MBR turned off for one file, "MBR only within the same Experiment" has no effect, as when MBR is unchecked.
      if (!mbrOffForOneFile && isMbrWithinGroup(uiCompsRepresentation)) {
        if (!supportsMbrWithinGroup(NoteConfigIonQuant.version)) {
          SwingUtils.showErrorDialog(comp, "'MBR only within the same Experiment' requires IonQuant " + MBR_WITHIN_GROUP_MIN_VERSION
              + " or newer, but the IonQuant in the Config tab is " + (NoteConfigIonQuant.version == null ? "N/A" : NoteConfigIonQuant.version)
              + ". Update IonQuant in the Config tab, or uncheck 'MBR only within the same Experiment' in the Quant tab.", NAME + " Error");
          return false;
        }
        cmd.addAll(mbrWithinGroupFlags(wd));
      }
    }

    if (modMassSet != null && !modMassListAppendedLater) {
      final List<UnmatchedLabelMass> unmatched;
      try {
        unmatched = findUnmatchedLabelMasses(labels, modListMasses(modMassSet, wd.resolve(MOD_MASS_LIST_FILE)));
      } catch (IOException ex) {
        throw new UncheckedIOException(ex);
      }
      if (!unmatched.isEmpty()) {
        SwingUtils.showErrorDialog(comp, formatUnmatchedLabelMasses(unmatched), NAME + " Error");
        return false;
      }
    }

    if (passExtendedAA(useExtendedAAs, NoteConfigIonQuant.version, isLabeling)) {
      cmd.add("--extended-aa");
      cmd.add("1");
    }

    if (philosopherPeptideFdr != null) {
      if (!supportsGlobalPeptideFdr(NoteConfigIonQuant.version)) {
        toRunConsole("IonQuant: IonQuant " + NoteConfigIonQuant.version + " does not filter the combined tables at the peptide-level FDR across experiments; "
            + GLOBAL_PEPTIDE_FDR_MIN_VERSION + " or newer does.");
      } else if (philosopherPeptideFdr >= 0 && philosopherPeptideFdr <= 1) {
        cmd.add("--globalpepfdr");
        cmd.add(CmdPhilosopherFilter.format(philosopherPeptideFdr)); // as philosopher filter gets it
      } else { // a workflow can load it outside the spin box's range; philosopher filter takes it, IonQuant does not
        toRunConsole("IonQuant: the combined tables are not filtered at the peptide-level FDR across experiments, because IonQuant takes "
            + "an FDR from 0 to 1, and the Peptide FDR of the Philosopher filter is " + CmdPhilosopherFilter.format(philosopherPeptideFdr) + ".");
      }
    }

    try {
      final Path filelist = wd.resolve("filelist_ionquant.txt");

      if (Files.exists(filelist.toAbsolutePath().getParent())) { // Dry run does not make directories, so does not write the file.
        BufferedWriter bufferedWriter = Files.newBufferedWriter(filelist);
        bufferedWriter.write("flag\tvalue\n");

        for (Entry<LcmsFileGroup, Path> e : mapGroupsToProtxml.entrySet()) {
          LcmsFileGroup group = e.getKey();
          Path psmTsv = group.outputDir(wd).resolve("psm.tsv");
          bufferedWriter.write("--psm");
          bufferedWriter.write("\t");
          bufferedWriter.write(wd.relativize(psmTsv).toString());
          bufferedWriter.write("\n");
        }

        if (isMultidir) {
          cmd.add("--multidir");
          cmd.add(".");
        }

        // compute unique lcms file directories
        Set<Path> lcmsDirsUnique = Seq.seq(lcmsToFraggerPepxml.keySet()).map(lcms -> lcms.getPath().toAbsolutePath().getParent())
            .toSet();
        for (Path path : lcmsDirsUnique) {
          bufferedWriter.write("--specdir");
          bufferedWriter.write("\t");
          bufferedWriter.write(StringUtils.appendPrependOnce(path.toString(), null));
          bufferedWriter.write("\n");
        }

        bufferedWriter.close();
      }

      cmd.add("--filelist");
      cmd.add(filelist.toAbsolutePath().normalize().toString());

      if (modMassSet != null) {
        Path modMassListPath = wd.resolve(MOD_MASS_LIST_FILE);
        if (Files.exists(modMassListPath.toAbsolutePath().getParent())) { // Dry run does not make directories, so does not write the file.
          Set<String> masses = modListMasses(modMassSet, modMassListPath);
          try (BufferedWriter bufferedWriter = Files.newBufferedWriter(modMassListPath)) {
            for (String mass : masses) {
              bufferedWriter.write(mass + "\n");
            }
          }
        }

        cmd.add("--modlist");
        cmd.add(modMassListPath.toAbsolutePath().normalize().toString());
      }
    } catch (IOException ex) {
      throw new UncheckedIOException(ex);
    }

    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(wd.toFile());
    pbis.add(PbiBuilder.from(pb));

    if (!isDryRun && writeExperimentAnnotation) {
      try {
        if (performIsobaricQuant && annotationMap != null) {
          writeIsobaricQuantExperimentAnnotation(wd, annotationMap);
        } else if (performMS1Quant) {
          generateLFQExperimentAnnotation(wd, 0);
        }
      } catch (Exception ex) {
        showErrorDialogWithStacktrace(ex, comp);
        return false;
      }
    }

    isConfigured = true;
    return true;
  }

  /**
   * The masses in the --modlist file: this run's masses, then the masses already in the file. Merge rather than overwrite:
   * GlycoShepherd and PTM-Shepherd (via AppendFile) and MBG append masses to this file at run time, and those are not re-added when a re-run
   * starts after those tools. IonQuant ignores unused masses.
   */
  static Set<String> modListMasses(Set<Float> modMassSet, Path modMassListPath) throws IOException {
    Set<String> masses = new LinkedHashSet<>();
    for (float modMass : modMassSet) {
      masses.add(String.valueOf(modMass));
    }
    if (Files.exists(modMassListPath)) {
      for (String line : Files.readAllLines(modMassListPath)) {
        if (!line.trim().isEmpty()) {
          masses.add(line.trim());
        }
      }
    }
    return masses;
  }

  static final class UnmatchedLabelMass {

    final String label; // light, medium, or heavy
    final String mass; // as written in the label
    final String closest; // as written in the mass list, or null if the mass list is empty

    UnmatchedLabelMass(String label, String mass, String closest) {
      this.label = label;
      this.mass = mass;
      this.closest = closest;
    }
  }

  /**
   * Finds the label masses that IonQuant would fail to correct against the modification mass list, which happens when no mass in the list is within {@link #LABEL_MASS_TOLERANCE}. Masses that cannot be parsed are skipped because IonQuant reports them itself. IonQuant also drops one of two list masses closer than {@link #LABEL_MASS_TOLERANCE}, which is not mirrored here, so such a list can still fail in IonQuant.
   *
   * @param labels        label name (light, medium, or heavy) to the label string passed to IonQuant, e.g. "K8.014199;R10.008269".
   * @param modListMasses the lines of the file passed with --modlist, see {@link #modListMasses(Set, Path)}.
   */
  static List<UnmatchedLabelMass> findUnmatchedLabelMasses(Map<String, String> labels, Collection<String> modListMasses) {
    List<UnmatchedLabelMass> unmatched = new ArrayList<>();
    for (Entry<String, String> e : labels.entrySet()) {
      // Same as IonQuant: one mass per residue, '*' means all amino acids and both termini, and a later mass overwrites an earlier one for the same residue.
      Map<Character, String> residueToMass = new LinkedHashMap<>();
      Matcher matcher = LABEL_PATTERN.matcher(e.getValue().trim());
      while (matcher.find()) {
        for (char residue : matcher.group(1).toCharArray()) {
          if (residue == '*') {
            for (char aa = 'A'; aa <= 'Z'; ++aa) {
              residueToMass.put(aa, matcher.group(2));
            }
            residueToMass.put('n', matcher.group(2));
            residueToMass.put('c', matcher.group(2));
          } else {
            residueToMass.put(residue, matcher.group(2));
          }
        }
      }

      for (String massStr : new LinkedHashSet<>(residueToMass.values())) {
        double mass;
        try {
          mass = Float.parseFloat(massStr); // IonQuant parses label masses as float.
        } catch (NumberFormatException ex) {
          continue;
        }
        if (Math.abs(mass) < LABEL_MASS_TOLERANCE) {
          continue;
        }

        String closest = null;
        double minDiff = Double.MAX_VALUE;
        for (String modMass : modListMasses) {
          double diff;
          try {
            diff = Math.abs(mass - Double.parseDouble(modMass)); // IonQuant parses the mass list file as double.
          } catch (NumberFormatException ex) {
            continue;
          }
          if (diff < minDiff) {
            minDiff = diff;
            closest = modMass;
          }
        }
        if (minDiff > LABEL_MASS_TOLERANCE) {
          unmatched.add(new UnmatchedLabelMass(e.getKey(), massStr, closest));
        }
      }
    }
    return unmatched;
  }

  static String formatUnmatchedLabelMasses(List<UnmatchedLabelMass> unmatched) {
    StringBuilder sb = new StringBuilder("IonQuant cannot match these labeling masses to any modification mass:\n");
    for (UnmatchedLabelMass u : unmatched) {
      sb.append("  ").append(u.label).append(": ").append(u.mass);
      if (u.closest != null) {
        sb.append(" (closest: ").append(u.closest).append(")");
      }
      sb.append("\n");
    }
    sb.append("\nIonQuant matches each light/medium/heavy mass to the variable modifications, fixed modifications and mass offsets in the MSFragger tab, within ").append(LABEL_MASS_TOLERANCE).append(" Da.\n");
    sb.append("Add the missing masses to the MSFragger tab, or correct the labels in the Quant tab.");
    return sb.toString();
  }

  private String getOrThrow(Map<String, String> m, String key) {
    String s = m.get(key);
    if (s == null)
      throw new IllegalStateException("Could not get key: " + key);
    return s;
  }

  private boolean checkCompatibleFormats(Component comp, Map<InputLcmsFile, List<Path>> lcmsToPepxml, List<String> supportedFormats) {
    List<String> notSupportedExts = getNotSupportedExts1(lcmsToPepxml, supportedFormats);
    if (!notSupportedExts.isEmpty()) {
      StringBuilder sb = new StringBuilder();
      sb.append(String.format("<html>%s can't work with '.%s' files.<br/>", NAME, String.join(", ", notSupportedExts)));
      if (notSupportedExts.contains(".d") || notSupportedExts.contains("d")) {
        sb.append("Support for Bruker files requires 'ext' folder with 'bruker' sub-folder<br/>\n")
            .append("to be next to your MSFragger.jar. It is shipped with MSFragger.zip distribution.<br/>\n");
      }
      sb.append(String.format("Compatible formats are: %s<br/>", String.join(", ", supportedFormats)));
      sb.append(String.format("Either remove files from input or disable %s<br/>", NAME));
      sb.append("You can also convert files using <i>msconvert</i> from ProteoWizard.");

      SwingUtils.showErrorDialog(comp, sb.toString(), NAME + " Error");

      return false;
    }
    return true;
  }
}
