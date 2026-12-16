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


import java.awt.Component;
import java.io.BufferedWriter;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.stream.Collectors;
import javax.swing.JOptionPane;
import org.jooq.lambda.Seq;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.Version;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.nesvilab.fragpipe.tools.ptmshepherd.PtmshepherdParams;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import static org.nesvilab.fragpipe.cmd.CmdPairScans.checkCompatibleFormats;


public class CmdPtmshepherd extends CmdBase {
  private static final Logger log = LoggerFactory.getLogger(CmdPtmshepherd.class);
  public static final String NAME = "PTMShepherd";
  public static final String CONFIG_FN = "shepherd.config";
  /**
   * The masses PTM-Shepherd writes into Assigned Modifications when it prepares psm.tsv for IonQuant
   * ({@code prep_for_ionquant}), one per line, relative to the work directory. IonQuant fails on an assigned mass its
   * --modlist lacks, so they are appended to that list ({@link CmdIonquant#MOD_MASS_LIST_FILE}) before it runs.
   */
  public static final String IONQUANT_MOD_MASS_LIST = "ptm-shepherd-output/ionquant_mod_masses.txt";
  /**
   * PTM-Shepherd's parameter of the sites that can carry a label ({@link #ionquantPrepLabelSites}), which take no mass
   * shift when it prepares psm.tsv for IonQuant: such a shift goes to the C-terminus instead.
   */
  public static final String PROP_IONQUANT_PREP_LABEL_SITES = "ionquant_prep_label_sites";
  /** The sites TMT and iTRAQ label: the peptide N-terminus and K. */
  static final String ISOBARIC_LABEL_SITES = "nK";

  /**
   * The sites that can carry a label, as PTM-Shepherd's {@link #PROP_IONQUANT_PREP_LABEL_SITES} takes them: residue
   * letters, n and c for the peptide N- and C-terminus. A shift written on one would hide the label: TMT-Integrator
   * finds a PSM's TMT or iTRAQ label by its mass, and IonQuant tells the light, medium and heavy forms of a peptide
   * apart, and pairs them, by the masses on the labeled sites.
   *
   * @param isobaric  TMT-Integrator runs: the N-terminus and K ({@link #ISOBARIC_LABEL_SITES})
   * @param ms1Labels the light, medium and heavy labels IonQuant is given, e.g. K8.014199;R10.008269: the sites each
   *                  names, whatever its mass (a light label of 0 too), and {@code *} every residue and both termini
   * @return n first, then the residues in order, then c; empty for none
   */
  public static String ionquantPrepLabelSites(boolean isobaric, List<String> ms1Labels) {
    final StringBuilder sites = new StringBuilder(isobaric ? ISOBARIC_LABEL_SITES : "");
    for (String label : ms1Labels) {
      final Matcher m = CmdIonquant.LABEL_PATTERN.matcher(label.trim());
      while (m.find()) {
        sites.append(m.group(1).replace("*", "nABCDEFGHIJKLMNOPQRSTUVWXYZc"));
      }
    }
    final String all = sites.toString();
    final StringBuilder ordered = new StringBuilder();
    if (all.indexOf('n') >= 0) {
      ordered.append('n');
    }
    for (char aa = 'A'; aa <= 'Z'; ++aa) {
      if (all.indexOf(aa) >= 0) {
        ordered.append(aa);
      }
    }
    if (all.indexOf('c') >= 0) {
      ordered.append('c');
    }
    return ordered.toString();
  }

  public static final String JAR_SHEPHERD_NAME = "tools/supporting/ptm-shepherd/ptmshepherd-*.jar";
  /** Fully qualified name, such as one you'd use for `java -cp my.jar com.example.MyClass`. */
  public static final String JAR_SHEPHERD_MAIN_CLASS = "edu.umich.andykong.ptmshepherd.PTMShepherd";
  public static final String[] JAR_DEPS = {ToolingUtils.JFREECHART_JAR, ToolingUtils.COMMONS_MATH3_JAR, ToolingUtils.HIPPARCHUS_CORE_JAR, ToolingUtils.HIPPARCHUS_STAT_JAR};
  public static final List<String> SUPPORTED_FORMATS = Arrays.asList("mzML", "mzXML");
  private static final String THERMO_RAW_EXT = "RAW";
  private static final String BRUKER_RAW_EXT = "d";

  public CmdPtmshepherd(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  public boolean configure(Component comp,
                           boolean isDryRun,
                           Path extLibsThermo,
                           Path extLibsBruker,
                           int ramGb,
                           Path db,
                           Map<LcmsFileGroup, Path> mapGroupsToProtxml,
                           Map<String, String> additionalProps,
                           List<InputLcmsFile> lcmsFiles
                           ) {

    initPreConfig();

    // check vendor format input files vs provided reader libraries
    ArrayList<String> sup = new ArrayList<>(SUPPORTED_FORMATS);
    if (extLibsThermo != null) {
      sup.add(THERMO_RAW_EXT);
    }
    if (extLibsBruker != null) {
      sup.add(BRUKER_RAW_EXT);
    }
    if (!checkCompatibleFormats(comp, lcmsFiles, sup)) {
      return false;
    }
    String thermoLib = "";
    if (extLibsThermo != null) {
      thermoLib = createJavaDParamString("libs.thermo.dir", extLibsThermo.toString());
    } else {
      if (lcmsFiles.stream().anyMatch(f -> f.getPath().getFileName().toString().toLowerCase().endsWith(".raw"))) {
        if (Fragpipe.headless) {
          log.error("When processing .RAW files, PTM-Shepherd requires native Thermo libraries, which come with MSFragger in its ext/thermo folder. " + ToolsFolder.reinstallAdvice());
        } else {
          SwingUtils.showErrorDialog(comp, "When processing .RAW files, PTM-Shepherd requires native Thermo libraries, which come with MSFragger in its ext/thermo folder. " + ToolsFolder.reinstallAdvice(), NAME + " error");
        }
        return false;
      }
    }
    String brukerLib = "";
    if (extLibsBruker != null) {
      brukerLib = createJavaDParamString("libs.bruker.dir", extLibsBruker.toString());
    } else {
      if (lcmsFiles.stream().anyMatch(f -> f.getPath().getFileName().toString().toLowerCase().endsWith(".d"))) {
        if (Fragpipe.headless) {
          log.error("When processing .d files, PTM-Shepherd requires native Bruker libraries, which come with MSFragger in its ext/bruker folder. " + ToolsFolder.reinstallAdvice());
        } else {
          SwingUtils.showErrorDialog(comp, "When processing .d files, PTM-Shepherd requires native Bruker libraries, which come with MSFragger in its ext/bruker folder. " + ToolsFolder.reinstallAdvice(), NAME + " error");
        }
        return false;
      }
    }

    // check that each group only has lcms files in one directory
    for (LcmsFileGroup g : mapGroupsToProtxml.keySet()) {
      List<Path> lcmsPathsForGroup = g.lcmsFiles.stream().map(inputLcmsFile -> inputLcmsFile.getPath().toAbsolutePath().getParent()).distinct().collect(Collectors.toList());
      if (lcmsPathsForGroup.size() != 1) {
        if (Fragpipe.headless) {
          log.error("PTM Shepherd requires all LCMS files in a group/experiment to be in one directory.");
        } else {
          String msg = "PTM Shepherd requires all LCMS files in a group/experiment to be in one directory.\n<br/><br/>"
              + "<b>Check 'Workflows' tab, 'Input LCMS files' section.</b>";
          SwingUtils.showDialog(comp, SwingUtils.createClickableHtml(msg), NAME + " configuration error", JOptionPane.WARNING_MESSAGE);
          log.error(msg);
        }
        return false;
      }
    }

    // Put batmass-io ahead of the PTM-Shepherd jar, so that PTM-Shepherd reads the LCMS files with this batmass-io even if its jar bundles an older one.
    final List<Path> classpathJars = FragpipeLocations.checkMissing(Seq.of(ToolingUtils.BATMASS_IO_JAR, JAR_SHEPHERD_NAME).concat(JAR_DEPS));
    if (classpathJars == null) {
      return false;
    }

    PtmshepherdParams params = new PtmshepherdParams(wd, db, mapGroupsToProtxml, additionalProps);

    String config;
    try {
      config = params.createConfig();
    } catch (Exception e) {
      if (Fragpipe.headless) {
        log.error("Could not configure PTM Shepherd. Error message:" + e.getMessage());
      } else {
        String msg = "Could not configure PTM Shepherd.\n<br/><br/>Error message:" + e.getMessage();
        SwingUtils.showDialog(comp, SwingUtils.createClickableHtml(msg), NAME + " configuration error", JOptionPane.WARNING_MESSAGE);
      }
      return false;
    }

    // write config file
    Path pathConfig = wd.resolve(CONFIG_FN);

    if (!isDryRun) {
      log.debug("Writing {} config to file: {}", NAME, pathConfig);
      try {
        Files.deleteIfExists(pathConfig);
      } catch (IOException e) {
        if (Fragpipe.headless) {
          log.error("Could not delete existing config file: " + pathConfig);
        } else {
          SwingUtils.showDialog(comp, SwingUtils.createClickableHtml("Could not delete existing config file:<br/>\n" + pathConfig), NAME + " configuration error", JOptionPane.WARNING_MESSAGE);
        }
        return false;
      }
      try (BufferedWriter bw = Files.newBufferedWriter(pathConfig, StandardCharsets.UTF_8, StandardOpenOption.CREATE_NEW)) {
        bw.write(config);
        bw.flush();
      } catch (IOException e) {
        if (Fragpipe.headless) {
          log.error("Error writing Shepherd config to file. Error message: " + e.getMessage());
        } else {
          String msg = "Error writing Shepherd config to file.\n<br/><br/>Error message: " + e.getMessage();
          SwingUtils.showDialog(comp, SwingUtils.createClickableHtml(msg), NAME + " configuration error", JOptionPane.WARNING_MESSAGE);
        }
        return false;
      }
    }

    // builders
    List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());
    cmd.add("-Xmx" + ramGb + "G");
    if (extLibsThermo != null) {
      cmd.add(thermoLib);
    }
    if (extLibsBruker != null) {
      cmd.add(brukerLib);
    }
    cmd.add("-cp");
    cmd.add(constructClasspathString(classpathJars));
    cmd.add(JAR_SHEPHERD_MAIN_CLASS);
    cmd.add("\"" + pathConfig.toAbsolutePath() + "\"");
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(wd.toFile());
    pbis.add(PbiBuilder.from(pb));

    isConfigured = true;
    return true;
  }
}
