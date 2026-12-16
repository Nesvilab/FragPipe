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

import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.tools.fragcast.FragCast;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterPanel;
import org.nesvilab.fragpipe.tools.msbooster.MSBoosterSettings;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.awt.*;
import java.io.BufferedWriter;
import java.net.URI;
import java.net.URISyntaxException;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.*;
import java.util.List;
import java.util.Map.Entry;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.nesvilab.fragpipe.cmd.ToolingUtils.*;

public class CmdMSBooster extends CmdBase {

  private static final Logger log = LoggerFactory.getLogger(CmdMSBooster.class);
  public static String NAME = "MSBooster";
  public static final String JAR_MSBOOSTER_NAME = "tools/supporting/msbooster/MSBooster-*.jar";
  public static final String JAR_MSBOOSTER_MAIN_CLASS = "mainsteps.MainClass";
  public static final String[] JAR_DEPS = {BATMASS_IO_JAR};
  /**
   * The folder MSBooster writes into, in the deepest directory its pin files share
   * ({@link #outputDir}).
   */
  public static final String OUTPUT_DIR = "MSBooster";
  /** MSBooster's retention-time calibration curve, written into {@link #outputDir}. */
  public static final String RT_CALIBRATION_FILE = "_RTcalibration.txt";
  /** MSBooster's calibration group for PSMs that match none of the mass offsets, i.e. the unmodified ones. */
  private static final String OTHERS_GROUP = "others";
  private static final Pattern pattern1 = Pattern.compile("\\.pepXML$");
  private static final Pattern pattern2 = Pattern.compile("_rank[0-9]+\\.pepXML$");

  /**
   * Why the run stops when a workflow or the UI cache asks for {@link MSBoosterPanel#REMOVED_MODEL_DIANN},
   * the DIA-NN model the MSBooster dropdown offered while FragPipe bundled DIA-NN.
   */
  public static final String REMOVED_DIANN_MODEL_PROBLEM = "MSBooster's DIA-NN model was removed. "
      + "This workflow sets msbooster.model=DIA-NN. Choose a model in MSBooster's Model box.";

  private final Path fragCastPath;

  public CmdMSBooster(boolean isRun, Path workDir) {
    super(isRun, workDir);
    fragCastPath = FragCast.getFragCastPath();
  }

  /**
   * The MSBooster model name behind a panel selection. FragCast already is one. A custom archive is
   * always served by FragCast, so it travels under FragCast's name. Koina comes back unchanged and
   * is never written as a model: {@link #predictionParams} names the chosen Koina models instead.
   */
  static String engineModel(String model) {
    return MSBoosterPanel.MODEL_CUSTOM.equals(model) ? FragCast.MODEL_NAME : model;
  }

  /**
   * Does this run start FragCast? It must then exist and run on this OS. Custom archives are always
   * served by FragCast. A Koina run starts it for a property whose dropdown names FragCast, or whose
   * search for the best model has FragCast among the candidates. The IM model is used only for data
   * with ion mobility, as {@link #predictionParams} writes it.
   *
   * @param hasIonMobility whether the run's data carries ion mobility ({@link #hasIonMobility(Collection)})
   */
  public static boolean usesFragCast(MSBoosterSettings s, boolean hasIonMobility) {
    if (MSBoosterPanel.MODEL_KOINA.equals(s.model())) {
      return s.koinaBoxUsesFragCast(hasIonMobility);
    }
    return FragCast.isFragCastModel(engineModel(s.model()));
  }

  /**
   * Whether the run's data carries ion mobility, for which MSBooster predicts it: Bruker {@code .d}
   * files, or the pseudo-MS2 mzML diaTracer writes from them.
   */
  public static boolean hasIonMobility(Collection<Path> lcmsFiles) {
    for (Path path : lcmsFiles) {
      final String name = path.getFileName().toString().toLowerCase(Locale.ROOT);
      if (name.endsWith(".d") || name.endsWith("_diatracer.mzml")) {
        return true;
      }
    }
    return false;
  }

  /** What to change when FragCast cannot run the model or the candidates {@code s} asks for. */
  static String fragCastAlternative(MSBoosterSettings s) {
    if (MSBoosterPanel.MODEL_KOINA.equals(s.model())) {
      return "Please choose a Koina model in place of FragCast in the RT, MS2, and IM dropdowns of MSBooster's Koina"
          + " box in the <b>Validation</b> tab, and untick FragCast among the <b>Find best</b> candidates,"
          + " or turn MSBooster off.";
    }
    return "Please choose <b>Koina</b> in MSBooster's Model box in the <b>Validation</b> tab, or turn MSBooster off.";
  }

  /**
   * Why these settings cannot run, or {@code null} when they can. Everything here is checked before
   * the run starts, because MSBooster only reaches for a model or a server after MSFragger and
   * Percolator prep have already finished. Nothing contacts the Koina server: only the URL's form
   * is checked, and only while a Koina model is used ({@link MSBoosterSettings#koinaBoxUsesKoina}),
   * not for FragCast alone, and that a search for the best model has a candidate to try. A request
   * for the removed DIA-NN model is refused rather than run with FragCast, the entry the dropdown
   * shows for it, so a workflow never predicts with a model it did not ask for.
   *
   * @param hasIonMobility whether the run's data carries ion mobility; the IM model and its search are
   *     used only then
   */
  static String settingsProblem(MSBoosterSettings s, boolean hasIonMobility) {
    switch (s.model()) {
      case MSBoosterPanel.REMOVED_MODEL_DIANN:
        return REMOVED_DIANN_MODEL_PROBLEM;
      case MSBoosterPanel.MODEL_CUSTOM:
        // The archive is the only thing naming a custom model.
        if (s.customModelPath().isEmpty()) {
          return "A model file is required for the <b>Custom</b> model.\nPlease go to the <b>Validation</b> tab and select the zipped model file, or choose a different model.";
        }
        if (!isRegularFile(s.customModelPath())) {
          return "The custom model file was not found:\n" + s.customModelPath() + "\nPlease go to the <b>Validation</b> tab and select an existing zipped model file.";
        }
        return null;
      case MSBoosterPanel.MODEL_KOINA: {
        final String urlProblem = s.koinaBoxUsesKoina(hasIonMobility) ? koinaUrlProblem(s.koinaUrl()) : null;
        return urlProblem != null ? urlProblem : searchProblem(s, hasIonMobility);
      }
      default:
        return null;
    }
  }

  /**
   * Why the searches for the best model cannot run, or null when they can: one is asked for with no
   * candidate ticked. The IM search counts only for data with ion mobility, the only data it runs for.
   */
  private static String searchProblem(MSBoosterSettings s, boolean hasIonMobility) {
    final List<String> problems = new ArrayList<>();
    addSearchProblem(problems, "RT", s.rtSearch());
    addSearchProblem(problems, "MS2", s.spectraSearch());
    if (hasIonMobility) {
      addSearchProblem(problems, "IM", s.imSearch());
    }
    return problems.isEmpty() ? null : String.join("\n", problems)
        + "\nPlease go to the <b>Validation</b> tab and tick at least one model to try, or uncheck <b>Find best</b>.";
  }

  private static void addSearchProblem(List<String> problems, String property, MSBoosterSettings.ModelSearch search) {
    if (search.on() && search.candidates().isEmpty()) {
      problems.add("<b>Find best " + property + " model</b> is checked in MSBooster's Koina box, but no "
          + property + " model is ticked to try.");
    }
  }

  private static String koinaUrlProblem(String url) {
    if (url.isEmpty()) {
      return "A Koina server URL is required for the Koina models.\n"
          + "Please go to the <b>Validation</b> tab and fill it in. The public one is " + MSBoosterPanel.PUBLIC_KOINA_URL;
    }
    if (!isHttpUrl(url)) {
      return "The Koina server URL must start with http:// or https://, in lowercase, followed by the server:\n" + url
          + "\nPlease go to the <b>Validation</b> tab and correct it. The public one is " + MSBoosterPanel.PUBLIC_KOINA_URL;
    }
    return null;
  }

  /**
   * Would MSBooster reach a server at this URL? It picks plain HTTP by a case-sensitive
   * {@code startsWith("http:")} and HTTPS for anything else, so {@code HTTP://} would be opened as
   * HTTPS and fail; the scheme therefore has to be lowercase. It opens the URL with
   * {@code java.net.URL}, which takes host names with underscores, as Docker Compose service names
   * often have. {@link URI} parses such an authority but leaves its host unset, so the host is then
   * read from the authority itself, past any user info and before any port.
   */
  static boolean isHttpUrl(String url) {
    if (!(url.startsWith("http://") || url.startsWith("https://"))
        || url.chars().anyMatch(Character::isWhitespace)) {
      return false;
    }
    try {
      final URI uri = new URI(url);
      String host = uri.getHost();
      if (host == null && uri.getRawAuthority() != null) {
        host = uri.getRawAuthority().replaceFirst("^.*@", "").replaceFirst(":\\d*$", "");
      }
      return host != null && !host.isEmpty();
    } catch (URISyntaxException e) {
      return false;
    }
  }

  private static boolean isRegularFile(String path) {
    try {
      return Files.isRegularFile(Paths.get(path));
    } catch (InvalidPathException e) {
      return false;
    }
  }

  /**
   * The lines of MSBooster's parameter file that say what predicts. FragCast and Custom name one
   * engine for all three properties: a fine-tuned archive holds the RT, IM and MS2 weights together,
   * and FragCast predicts all three in one pass. Koina names, for each property, the model chosen,
   * a Koina model or FragCast, or the candidates MSBooster is to find the best of; IM neither, for data
   * without ion mobility, so an unused Koina IM model is never asked for. The Koina server is named
   * only while a Koina model is used, not for FragCast alone.
   */
  static List<String> predictionParams(MSBoosterSettings s, boolean hasTimsTof) {
    final List<String> lines = new ArrayList<>();
    switch (s.model()) {
      case MSBoosterPanel.MODEL_KOINA:
        addKoinaModel(lines, "rtModel", s.koinaRtModel(), "findBestRtModel", "rtSearchModelsString", s.rtSearch());
        addKoinaModel(lines, "spectraModel", s.koinaSpectraModel(), "findBestSpectraModel", "ms2SearchModelsString",
            s.spectraSearch());
        if (hasTimsTof) {
          addKoinaModel(lines, "imModel", s.koinaImModel(), "findBestImModel", "imSearchModelsString", s.imSearch());
        }
        if (s.koinaBoxUsesKoina(hasTimsTof)) {
          lines.add("KoinaURL = " + s.koinaUrl());
        }
        break;
      default:
        final String engineModel = engineModel(s.model());
        lines.add("rtModel = " + engineModel);
        lines.add("spectraModel = " + engineModel);
        lines.add("imModel = " + engineModel);
        if (MSBoosterPanel.MODEL_CUSTOM.equals(s.model())) {
          // MSBooster opens the archive and points FragCast at the weights it holds. FragPipe never
          // reads it: the manifest naming which file is the RT model and which the IM one would
          // otherwise have to be understood in two places.
          lines.add("FragCastModelZip = " + Paths.get(s.customModelPath()).toAbsolutePath().normalize());
        }
    }
    lines.add("FragmentationType = " + s.fragmentationType());
    return lines;
  }

  /**
   * The model chosen for one property, or the search for its best model. MSBooster splits the
   * candidates on commas alone, so none is written with a space. It drops the model a search
   * replaces, so that one is not written, and writes the model the search chose back into the
   * parameter file when it is done.
   */
  private static void addKoinaModel(List<String> lines, String modelKey, String model, String findBestKey,
      String candidatesKey, MSBoosterSettings.ModelSearch search) {
    if (search.on()) {
      lines.add(findBestKey + " = true");
      lines.add(candidatesKey + " = " + String.join(",", search.candidates()));
    } else {
      lines.add(modelKey + " = " + model);
    }
  }

  /**
   * The line of an MSBooster parameter file that names the license file FragPipe found
   * ({@link FragpipeLocations#locateLicense}), absolute and normalized, which MSBooster hands every
   * FragCast it starts with {@code --license}: only when FragCast runs and there is a license file.
   * Shared with {@link CmdTransferLearning}, whose local steps start FragCast through MSBooster.
   */
  static List<String> fragCastLicenseParams(boolean startsFragCast, Path license) {
    if (!startsFragCast || license == null) {
      return Collections.emptyList();
    }
    return Collections.singletonList("FragCastLicense = " + license.toAbsolutePath().normalize());
  }

  /**
   * Where MSBooster writes. FragPipe never tells it; MSBooster derives the folder from the pin
   * files it is given ({@code Constants.updateOutputDirectory}): the deepest directory shared by all
   * of them, plus {@code MSBooster}. With one experiment named on the Workflow tab that is
   * {@code <wd>/<experiment>/MSBooster}; with none, or several, {@code <wd>/MSBooster}. Relative
   * pepXML paths resolve against {@code wd}, where MSBooster is launched.
   */
  public static Path outputDir(Path wd, Collection<Path> pepxmlFiles) {
    Path common = null;
    for (Path pepxml : pepxmlFiles) {
      Path parent = wd.resolve(pepxml).toAbsolutePath().normalize().getParent();
      common = common == null ? parent : commonAncestor(common, parent);
    }
    if (common == null) {
      throw new IllegalArgumentException("MSBooster needs at least one pepXML file");
    }
    return common.resolve(OUTPUT_DIR);
  }

  private static Path commonAncestor(Path a, Path b) {
    Path p = a;
    while (p != null && !b.startsWith(p)) {
      p = p.getParent();
    }
    return p == null ? a.getRoot() : p;
  }

  /**
   * The calibration curve FragNovo should read. MSBooster fits one over all PSMs and names it
   * {@link #RT_CALIBRATION_FILE}, except when it calibrates per mass-offset group: then the unmodified
   * PSMs, which match no offset, get the {@code others} curve and no bare file is written.
   */
  public static Path rtCalibrationFile(Path outputDir, boolean perMassOffset) {
    return outputDir.resolve((perMassOffset ? OTHERS_GROUP : "") + RT_CALIBRATION_FILE);
  }

  /** The calibration curve this run's MSBooster will write, for the tools that read it. */
  public static Path rtCalibrationFile(Path wd, Collection<Path> pepxmlFiles, MsfraggerParams p) {
    boolean perMassOffset = calibratesPerMassOffset(p.getMassDiffToVariableMod(), p.getMassOffsetsDetailed());
    return rtCalibrationFile(outputDir(wd, pepxmlFiles), perMassOffset);
  }

  /**
   * Whether MSBooster calibrates retention time per mass-offset group ({@code MainClass},
   * {@code ParameterUtils}): {@code mass_diff_to_variable_mod} is not 0 and at least one non-zero
   * offset is listed in {@code mass_offsets_detailed}, the only offset parameter FragPipe writes.
   * MSBooster drops zero offsets, so a list of only zeros counts as none.
   */
  static boolean calibratesPerMassOffset(int massDiffToVariableMod, String massOffsetsDetailed) {
    if (massDiffToVariableMod == 0 || massOffsetsDetailed == null || massOffsetsDetailed.trim().isEmpty()) {
      return false;
    }
    for (String entry : massOffsetsDetailed.split(";")) {
      String value = entry.split("\\(")[0];
      try {
        if (Float.parseFloat(value.trim()) != 0) {
          return true;
        }
      } catch (NumberFormatException e) {
        // not an offset MSBooster would parse either; MSBooster itself would stop on it
      }
    }
    return false;
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /**
   * @param license the license file FragPipe found ({@link FragpipeLocations#locateLicense}), for
   *     the FragCast MSBooster starts ({@link #fragCastLicenseParams}), or null for none;
   *     FragpipeRun names it for a commercial FragCast only
   */
  public boolean configure(Component comp,
                           int ramGb,
                           int threads,
                           Map<InputLcmsFile, List<Path>> lcmsToFraggerPepxml,
                           boolean hasDda,
                           boolean hasDia,
                           boolean hasGpfDia,
                           boolean hasDiaLib,
                           boolean hasDdaPlus,
                           boolean isRunDiaU,
                           boolean isRunDiaTracer,
                           boolean isOpenSearch,
                           MSBoosterSettings settings,
                           Path license) {

    initPreConfig();

    // MSBooster does not compatible with open search and mass-offset search.
    if (isOpenSearch) {
      SwingUtils.showErrorDialog(comp, "MSBooster is incompatible with open search. Please disable MSBooster.", NAME + " error");
      return false;
    }

    final List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(JAR_MSBOOSTER_NAME).concat(JAR_DEPS));
    if (classpathJars == null) {
      return false;
    }

    final Path fraggerParams = CmdMsfragger.searchParamsFile(wd, hasDda, hasDia, hasGpfDia, hasDiaLib, hasDdaPlus, isRunDiaU, isRunDiaTracer);
    if (fraggerParams == null) {
      System.err.println("There are no DDA, DIA, GPF-DIA, GPF-Lib, or DDA+ data.");
      return false;
    }

    final boolean hasTimsTof = hasIonMobility(Seq.seq(lcmsToFraggerPepxml.keySet()).map(InputLcmsFile::getPath).toList());

    // An unusable model or server has to stop the run here rather than mid-run.
    final String problem = settingsProblem(settings, hasTimsTof);
    if (problem != null) {
      SwingUtils.showErrorDialog(comp, problem, NAME + " error");
      return false;
    }

    // FragCast is a bundled local executable. Make sure it is present whenever it is actually used.
    if (usesFragCast(settings, hasTimsTof)) {
      if (!FragCast.isSupportedOs()) {
        SwingUtils.showErrorDialog(comp, "FragCast is only supported on Windows and Linux.\n" + fragCastAlternative(settings), NAME + " error");
        return false;
      }
      if (!FragCast.exists()) {
        SwingUtils.showErrorDialog(comp, "FragCast executable not found at:\n" + fragCastPath + "\nPlease make sure the FragCast executable is placed in the tools folder."
            + (MSBoosterPanel.MODEL_KOINA.equals(settings.model()) ? "\n" + fragCastAlternative(settings) : ""), NAME + " error");
        return false;
      }
    }

    final Path paramPath = wd.resolve("msbooster_params.txt");

    if (Files.exists(paramPath.toAbsolutePath().getParent())) { // Dry run does not make directories, so does not write the file.
      try {
        BufferedWriter bufferedWriter = Files.newBufferedWriter(paramPath);
        bufferedWriter.write("useDetect = false\n");
        bufferedWriter.write("numThreads = " + threads + "\n");
        bufferedWriter.write("FragCast = " + fragCastPath + "\n");
        for (String line : fragCastLicenseParams(usesFragCast(settings, hasTimsTof), license)) {
          bufferedWriter.write(line + "\n");
        }
        // No custom modifications: a Custom model fine-tuned with FragCast carries the ones it was trained with,
        // which FragCast reads from it, and the bundled model predicts a mass shift outside UniMod as if unmodified.
        bufferedWriter.write("renamePin = 1\n");
        // Retention time, ion mobility and MS2 are all predicted, so every feature set is available
        // and all of them are used. Ion mobility is the exception, and not a choice: those features
        // mean nothing for data that carries none.
        bufferedWriter.write("useRT = true\n");
        bufferedWriter.write("useSpectra = true\n");
        bufferedWriter.write("useIM = " + (hasTimsTof ? "true" : "false") + "\n");
        bufferedWriter.write("fragger = " + fraggerParams + "\n");
        bufferedWriter.write("deletePreds = false\n"); // FragViz shows the predicted spectra.
        for (String line : predictionParams(settings, hasTimsTof)) {
          bufferedWriter.write(line + "\n");
        }
        bufferedWriter.write("unimodObo = " + getUnimodOboPath(UNIMOD_OBO).toAbsolutePath() + "\n");

        // compute unique lcms file directories
        bufferedWriter.write("mzmlDirectory = ");
        Set<Path> lcmsDirsUnique = Seq.seq(lcmsToFraggerPepxml.keySet()).map(lcms -> lcms.getPath().toAbsolutePath().getParent()).toSet();
        for (Path path : lcmsDirsUnique) {
          bufferedWriter.write(path.toString() + " ");
        }
        bufferedWriter.write("\n");

        bufferedWriter.write("pinPepXMLDirectory = ");
        Set<String> pinFiles = new HashSet<>();
        for (Entry<InputLcmsFile, List<Path>> e : lcmsToFraggerPepxml.entrySet()) {
          for (Path pepxml : e.getValue()) {
            if (e.getKey().getDataType().contentEquals("DDA")) {
              Matcher matcher = pattern1.matcher(wd.relativize(pepxml).toString());
              pinFiles.add(matcher.replaceAll(".pin"));
            } else {
              Matcher matcher = pattern2.matcher(wd.relativize(pepxml).toString());
              pinFiles.add(matcher.replaceAll(".pin"));
            }
          }
        }
        bufferedWriter.write(String.join(" ", pinFiles) + "\n");
        bufferedWriter.close();
      } catch (Exception ex) {
        ex.printStackTrace();
        return false;
      }
    }

    List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());
    if (Fragpipe.headless) {
      cmd.add("-Djava.awt.headless=true"); // In some rare case, the server does not have X11 but DISPLAY env var is set, which crashes the headless mode. Setting the headless env to true to prevent the crash.
    }
    cmd.add("-Xmx" + ramGb + "G");
    cmd.add("-cp");
    cmd.add(constructClasspathString(classpathJars));
    cmd.add(JAR_MSBOOSTER_MAIN_CLASS);
    cmd.add("--paramsList");
    cmd.add(paramPath.toAbsolutePath().normalize().toString());

    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(wd.toFile());
    pbis.add(PbiBuilder.from(pb));

    isConfigured = true;
    return true;
  }
}
