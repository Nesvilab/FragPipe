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

import static org.nesvilab.utils.SwingUtils.showErrorDialogWithStacktrace;

import java.awt.Component;
import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.FileReader;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.JOptionPane;
import org.apache.commons.io.FilenameUtils;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.tools.tmtintegrator.QuantLabelAnnotation;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtiConfig;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtiConfProps;
import org.nesvilab.fragpipe.tools.tmtintegrator.TmtiPanel;
import org.nesvilab.utils.FileDelete;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class CmdTmtIntegrator extends CmdBase {
  private static final Logger log = LoggerFactory.getLogger(CmdTmtIntegrator.class);

  public static final String NAME = "TmtIntegrator";
  public static final String JAR_NAME = "tools/supporting/tmt-integrator/TMT-Integrator-*.jar";
  public static final List<String> SUPPORTED_FORMATS = Arrays.asList("mzML", "raw", "d");
  public static final String CONFIG_FN = "tmt-integrator-conf.yml";

  /** Whether configuring keeps the tmt-report folder of an earlier run, which a resumed run that skips this step keeps. */
  private boolean keepOutput;

  public CmdTmtIntegrator(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  /** Keeps the tmt-report folder an earlier run wrote, rather than empty it as {@link #configure} does: for a resumed run that skips this step. */
  public void setKeepOutput(boolean keepOutput) {
    this.keepOutput = keepOutput;
  }

  private boolean checkCompatibleFormats(Component comp, Map<LcmsFileGroup, Path> mapGroupsToProtxml) {
    List<String> notSupportedExts = getNotSupportedExts(mapGroupsToProtxml, SUPPORTED_FORMATS);
    if (!notSupportedExts.isEmpty()) {
      if (Fragpipe.headless) {
        log.error(String.format("TMT-Integrator doesn't support '.%s' files.", String.join(", ", notSupportedExts)));
      } else {
        JOptionPane.showMessageDialog(comp, String.format("<html>TMT-Integrator doesn't support '.%s' files.", String.join(", ", notSupportedExts)), NAME + " error", JOptionPane.WARNING_MESSAGE);
      }
      return false;
    }
    return true;
  }

  public boolean configure(TmtiPanel panel, boolean isDryRun, int ramGb, Map<LcmsFileGroup, Path> mapGroupsToProtxml, boolean doMsstats, Map<LcmsFileGroup, Path> groupAnnotationMap, int channelNum, boolean isHyperplexing) {
    isConfigured = false;

    List<Path> classpathJars = FragpipeLocations.checkMissing(Stream.of(JAR_NAME));
    if (classpathJars == null) {
      return false;
    }

//    // check Thermo compatibility
//    final List<String> sup = new ArrayList<>(SUPPORTED_FORMATS);
//    final Path extLibsThermo = CmdMsfragger.searchExtLibsThermo(Collections.singletonList(binFragger.getParent()));
//    if (extLibsThermo != null) {
//      sup.add("RAW");
//    }

    // see if input files match compatibility table
    if (!checkCompatibleFormats(panel, mapGroupsToProtxml)) {
      return false;
    }

    // write MSstatsTMT_annotation
    if (!isDryRun && doMsstats) {
      try {
        String line;
        BufferedWriter bw = Files.newBufferedWriter(wd.resolve("MSstatsTMT_annotation.csv"));
        bw.write("Run,Fraction,TechRepMixture,Mixture,Channel,BioReplicate,Condition\n");
        for (Map.Entry<LcmsFileGroup, Path> e : mapGroupsToProtxml.entrySet()) {
          Path annotationPath = groupAnnotationMap.get(e.getKey());
          BufferedReader br = new BufferedReader(new FileReader(annotationPath.toFile()));
          while ((line = br.readLine()) != null) {
            line = line.trim();
            if (line.isEmpty()) {
              continue;
            }
            String[] parts = line.split("\\s");
            if (parts.length < 2 || parts[1].trim().equalsIgnoreCase("na")) {
              continue;
            }
            final String sample = parts[1].trim();
            // the condition experiment_annotation.tsv gives the sample, so the two files agree
            final String condition = ToolingUtils.isobaricConditionReplicate(sample).condition();

            int fraction = 1;
            int replicate = 1;
            for (InputLcmsFile inputLcmsFile : e.getKey().lcmsFiles) {
              bw.write(FilenameUtils.getBaseName(inputLcmsFile.getPath().getFileName().toString()) + "," + fraction + "," + replicate + "," + e.getKey().name + "," + parts[0].trim() + "," + sample + "," + condition + "\n");
              ++fraction;
            }
          }
          br.close();
        }
        bw.close();
      } catch (Exception ex) {
        showErrorDialogWithStacktrace(ex, panel);
        return false;
      }
    }

    // write and check TMT-I config file
    final Path outDir = getWd().resolve("tmt-report");
    final Path pathConf = wd.resolve(CONFIG_FN);
    try {
      Files.deleteIfExists(pathConf);
      if (!isDryRun) {
        if (!keepOutput) {
          FileDelete.deleteFileOrFolder(outDir);
        }
        Files.createDirectories(outDir);
      }
      log.debug("Writing {} config file", NAME);
      if (!Files.exists(pathConf.toAbsolutePath().getParent())) {
        log.debug(NAME + " config required presence of output work dir, creating: {}", pathConf.toAbsolutePath().getParent());
        Files.createDirectories(pathConf.toAbsolutePath().getParent());
      }
      Map<String, String> conf = panel.formToConfig(outDir.toString(), panel.getSelectedLabel());

      boolean isTmt35 = Boolean.parseBoolean(conf.get("is_tmt_35"));
      String refTag = conf.getOrDefault(TmtiConfProps.PROP_ref_tag, "");
      String refDTag = refTag + TmtiConfig.REF_D_SUFFIX;
      boolean isRealReference = TmtiConfProps.COMBO_ADD_REF_CHANNEL.equalsIgnoreCase(panel.getDefineReference());

      if (isRealReference && StringUtils.isNullOrWhitespace(refTag)) {
        SwingUtils.showErrorDialog(panel, "'Ref sample tag' can't be empty in the 'Quant' tab.", "ERROR: empty ref tag");
        return false;
      }

      Set<String> ss = new HashSet<>();
      for (Path path : groupAnnotationMap.values()) {
        List<QuantLabelAnnotation> annotations = TmtiPanel.parseTmtAnnotationFile(path.toFile());

        int expectedChannels = isHyperplexing ? channelNum * panel.getHyperplexLabelCount() : channelNum;
        if (annotations.size() != expectedChannels) {
          String msg = isHyperplexing
              ? String.format("Number of samples in the annotation file (%d) does not match the expected count (%d channels x %d hyperplexing labels = %d).", annotations.size(), channelNum, panel.getHyperplexLabelCount(), expectedChannels)
              : "Number of the samples in the annotation file does not match the number of channels in the 'label type' of the Quant tab.";
          SwingUtils.showErrorDialog(panel, msg, "ERROR: channel count mismatch");
          return false;
        }

        for (QuantLabelAnnotation a : annotations) {
          if (!a.getSample().equalsIgnoreCase("na") && !ss.add(a.getSample())) {
            SwingUtils.showErrorDialog(panel, "Duplicate samples found in annotation files. The sample names must be unique among all experiments.", "ERROR: duplicate label");
            return false;
          }
        }
      }

      Set<Path> filesWithoutRefChannel = new HashSet<>();
      Map<Path, Map<String, List<QuantLabelAnnotation>>> filesWithRepeatedRefTags = new LinkedHashMap<>();
      // only check for presence of reference channels if "Define Reference is set to "Reference Sample"
      if (isRealReference) {
        // Build the list of ref tags to check from the user-supplied ref_tag
        List<String> refTagsToCheck = new ArrayList<>();
        if (isHyperplexing) {
          String[] labels = {"light", "medium", "heavy"};
          String[] activeKeys = {"hyper_light_active", "hyper_medium_active", "hyper_heavy_active"};
          for (int i = 0; i < labels.length; i++) {
            if ("true".equalsIgnoreCase(conf.get(activeKeys[i]))) {
              refTagsToCheck.add(labels[i] + refTag);
              if (isTmt35) {
                refTagsToCheck.add(labels[i] + refDTag);
              }
            }
          }
        } else {
          refTagsToCheck.add(refTag);
          if (isTmt35) {
            refTagsToCheck.add(refDTag);
          }
        }

        for (Path path : groupAnnotationMap.values()) {
          List<QuantLabelAnnotation> annotations = TmtiPanel.parseTmtAnnotationFile(path.toFile());
          for (String tag : refTagsToCheck) {
            if (annotations.stream().noneMatch(a -> a.getSample().contains(tag))) {
              filesWithoutRefChannel.add(path);
            }
          }
          Map<String, List<QuantLabelAnnotation>> repeated = TmtiPanel.findRepeatedRefTags(
              annotations, panel.getSelectedLabel().getReagentNames(), refTag, isTmt35);
          if (!repeated.isEmpty()) {
            filesWithRepeatedRefTags.put(path, repeated);
          }
        }
      }
      if (!filesWithoutRefChannel.isEmpty()) {
        String files = filesWithoutRefChannel.stream().map(Path::toString)
            .collect(Collectors.joining("\n"));
        String tagHint;
        if (isHyperplexing) {
          StringBuilder sb = new StringBuilder();
          sb.append("For hyperplexing, each annotation file must contain reference\n")
              .append("tags for each active subplex (e.g. '").append("light").append(refTag)
              .append("', '").append("medium").append(refTag)
              .append("',\n'").append("heavy").append(refTag).append("'");
          if (isTmt35) {
            sb.append(", '").append("light").append(refDTag)
                .append("', '").append("medium").append(refDTag)
                .append("', '").append("heavy").append(refDTag).append("'");
          }
          sb.append(").");
          tagHint = sb.toString();
        } else {
          tagHint = "Each annotation file must contain the reference\n"
              + "tag (e.g. '" + refTag + "'"
              + (isTmt35 ? " or '" + refDTag + "'" : "") + ").";
        }
        SwingUtils.showErrorDialog(panel, "Found annotation files without reference channel\n"
            + "specified:\n" + files
            + "\n\n" + tagHint,
            NAME + " Config");
        return false;
      }
      if (!filesWithRepeatedRefTags.isEmpty()) {
        StringBuilder sb = new StringBuilder("More than one sample name in the same plex contains\n"
            + "the reference tag, but TMT-Integrator needs exactly one:\n");
        filesWithRepeatedRefTags.forEach((path, repeated) -> {
          sb.append('\n').append(path).append('\n');
          repeated.forEach((tag, matching) -> sb.append("  '").append(tag).append("': ")
              .append(matching.stream().map(a -> a.getSample() + " (" + a.getLabel() + ")")
                  .collect(Collectors.joining(", ")))
              .append('\n'));
        });
        sb.append("\nRename all but one of these samples so that their names\n"
            + "do not contain the tag, or enter a more specific\n"
            + "'Ref sample tag' in the 'Quant' tab.");
        SwingUtils.showErrorDialog(panel, sb.toString(), NAME + " Config");
        return false;
      }

      for (Path path : groupAnnotationMap.values()) {
        List<QuantLabelAnnotation> annotations = TmtiPanel.parseTmtAnnotationFile(path.toFile());
        for (QuantLabelAnnotation a : annotations) {
          if (a.getSample().trim().isEmpty()) {
            SwingUtils.showErrorDialog(panel, "Empty sample name found in annotation file: " + path.toAbsolutePath() + ".<br>To exclude a channel, use <b>NA</b> as the sample name.", "ERROR: empty sample name");
            return false;
          }
        }
      }

      // TMT-Integrator can crash if a mod site probability is >= 0 when no mods are provided
      if (panel.getMinSiteProb() >= 0 && panel.getModTag().isEmpty()) {
        if (Fragpipe.headless) {
          log.error("TMT Integrator Min mod site probability is specified, but no mods are provided. Please set Min site prob to -1 or specify mods.");
        } else {
          JOptionPane.showMessageDialog(panel, "TMT Integrator Min mod site probability is specified, but no mods are provided. Please set Min site prob to -1 or specify mods.", NAME + " error", JOptionPane.WARNING_MESSAGE);
        }
        return false;
      }


      try (BufferedWriter bw = Files.newBufferedWriter(pathConf, StandardCharsets.UTF_8, StandardOpenOption.CREATE_NEW)) {
        panel.writeConfig(bw, conf);
      }
      List<String> cmdCheck = new ArrayList<>();
      cmdCheck.addAll(Fragpipe.getJavaCmd());
      cmdCheck.add("-jar");
      cmdCheck.add(constructClasspathString(classpathJars));
      cmdCheck.add(pathConf.toString());
      cmdCheck.add("--ValParam");
      ProcessBuilder pb = new ProcessBuilder(cmdCheck);
      pb.directory(wd.toFile());
      log.debug("Running TMT-I config file check: {}", String.join(", ", pb.command()));
      Process p = pb.start();
      int checkExitCode = p.waitFor();
      if (checkExitCode != 0) {
        if (Fragpipe.headless) {
          log.error("Invalid TMT Integrator config file, exit code " + checkExitCode);
        } else {
          JOptionPane.showMessageDialog(panel, "Invalid TMT Integrator config file, exit code " + checkExitCode, "TMT Integrator configuration", JOptionPane.ERROR_MESSAGE);
        }
        return false;
      }
    } catch (IOException e) {
      log.error("Error while configuring TMT-Integrator", e);
      return false;
    } catch (InterruptedException e) {
      log.error("Error checking TMT Integrator written config file validity", e);
      return false;
    }

    List<String> cmd = new ArrayList<>();
    cmd.addAll(Fragpipe.getJavaCmd());
    cmd.add("-Xmx" + ramGb + "G");
    cmd.add("-jar");
    cmd.add(constructClasspathString(classpathJars));
    cmd.add(pathConf.toString());
    final String psmFileName = isHyperplexing ? "psm_pair.tsv" : "psm.tsv";
    mapGroupsToProtxml.keySet().forEach(g -> {
      cmd.add(g.outputDir(wd).resolve(psmFileName).toString());
    });

    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(wd.toFile());
    pbis.add(PbiBuilder.from(pb));

    isConfigured = true;
    return true;
  }
}
