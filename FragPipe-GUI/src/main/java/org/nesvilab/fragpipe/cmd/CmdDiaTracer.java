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

import static org.nesvilab.fragpipe.cmd.ToolingUtils.BATMASS_IO_JAR;

import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.nesvilab.fragpipe.tools.diatracer.DiaTracerOutput;
import java.awt.Component;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import javax.swing.JOptionPane;
import org.jooq.lambda.Seq;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class CmdDiaTracer extends CmdBase {

  private static final Logger log = LoggerFactory.getLogger(CmdDiaTracer.class);
  public static String NAME = "diaTracer";

  // the .d folders whose output from an earlier run is reused
  private final Set<Path> reused = new LinkedHashSet<>();


  public CmdDiaTracer(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  /**
   * Reuses the output of each .d diaTracer converted in an earlier run, and returns the inputs it
   * still has to convert.
   */
  public List<InputLcmsFile> reuseExistingOutput(List<InputLcmsFile> inputs) {
    reused.clear();
    List<InputLcmsFile> toConvert = new ArrayList<>();
    for (InputLcmsFile f : inputs) {
      if (DiaTracerOutput.exists(f)) {
        reused.add(f.getPath());
      } else if (DiaTracerOutput.isConverted(f)) {
        toConvert.add(f);
      }
    }
    return toConvert;
  }

  public boolean isReused(InputLcmsFile f) {
    return reused.contains(f.getPath());
  }

  /**
   * Whether diaTracer output, new or from an earlier run, takes the place of any input. MSFragger
   * then searches it as DDA, even when every .d is reused and diaTracer itself does not run.
   */
  public boolean replacesInputs() {
    return isRun || !reused.isEmpty();
  }

  /** Why a run with .d left to convert cannot go on when diaTracer is not available. */
  public static String unavailableMessage(boolean unsupportedPlatform) {
    return "There are timsTOF (.d) files typed DIA, GPF-DIA or DIA-Lib, which need <b>diaTracer</b>, but "
        + (unsupportedPlatform
            ? "it is available for Windows and Linux only. Change their data type or remove them to continue."
            : "it is not valid. Fix it in the <b>Config</b> tab, or change their data type or remove them to continue.");
  }

  /**
   * Checks the inputs once {@link #reuseExistingOutput} has run and whether diaTracer runs is set.
   * Returns why the run cannot go on, or null if it can.
   */
  public String inputProblem(List<InputLcmsFile> inputs) {
    for (InputLcmsFile f : inputs) {
      if (DiaTracerOutput.isUpperCaseDotD(f)) {
        return "<b>" + f.getPath().getFileName() + "</b> is typed " + f.getDataType() + ", but diaTracer reads only timsTOF folders "
            + "ending in a lower-case .d. Rename the folder to end in .d, or change its data type.";
      }
    }
    // Once diaTracer output takes the place of any input, MSFragger searches as DDA, so no other input
    // typed DIA, GPF-DIA or DIA-Lib may be left as it is.
    if (replacesInputs()) {
      for (InputLcmsFile f : inputs) {
        if (DiaTracerOutput.isConvertedDataType(f.getDataType()) && !DiaTracerOutput.isConverted(f)) {
          return "diaTracer output of the timsTOF (.d) files typed DIA, GPF-DIA or DIA-Lib is searched as DDA, so it cannot be "
              + "searched together with files of those types not in .d format, such as <b>" + f.getPath().getFileName() + "</b>. "
              + "Remove them or change their data type.";
        }
      }
    }
    return null;
  }

  /** What the run log says about the reused output, or an empty string if none is reused. */
  public String reuseNote() {
    if (reused.isEmpty()) {
      return "";
    }
    StringBuilder sb = new StringBuilder("diaTracer output from an earlier run is reused (delete a file to run diaTracer on its .d again):\n");
    for (Path dotD : reused) {
      sb.append("  - ").append(DiaTracerOutput.of(dotD.toAbsolutePath().normalize())).append("\n");
    }
    return sb.toString();
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  public boolean configure(Component component,
      int ramGb,
      int threads,
      Path extLibsBruker,
      Path binDiaTracer,
      boolean writeIntermediateFiles,
      float imTolerance,
      int apexScanDeltaRange,
      boolean massDefectFilter,
      float massDefectOffset,
      float ms1MS2Corr,
      int rfMax,
      List<InputLcmsFile> inputs) {
    initPreConfig();

    if (extLibsBruker == null) {
      if (Fragpipe.headless) {
        log.error(NAME + " requires native Bruker libraries, which come with MSFragger in its ext/bruker folder. "
            + ToolsFolder.reinstallAdvice());
      } else {
        JOptionPane.showMessageDialog(component,
            "<html>" + NAME + " requires native Bruker libraries, which come with MSFragger<br/>\n"
                + "in its <i>ext/bruker</i> folder. " + ToolsFolder.reinstallAdvice(),
            NAME + " error", JOptionPane.ERROR_MESSAGE);
      }
      return false;
    }

    // Engine is inferred from the configured binary: a .jar is the Java engine, anything else is
    // the native Rust engine. Detection/precedence (Rust preferred) happens in TabConfig.
    final boolean isRust = !binDiaTracer.getFileName().toString().toLowerCase().endsWith(".jar");

    // The Rust engine loads the Bruker timsdata library at runtime and needs the file path itself
    // (the Java engine instead receives the directory via -Dlibs.bruker.dir).
    Path brukerTimsdataLib = null;
    if (isRust) {
      brukerTimsdataLib = CmdMsfragger.findBrukerTimsdataLib(extLibsBruker);
      if (brukerTimsdataLib == null) {
        if (Fragpipe.headless) {
          log.error(ToolsFolder.withReinstallAdvice(NAME + " requires the Bruker timsdata library, but it was not found in " + extLibsBruker + "."));
        } else {
          JOptionPane.showMessageDialog(component,
              "<html>" + NAME + " requires the Bruker timsdata library<br/>\n"
                  + "(timsdata.dll / libtimsdata.so), but it was not found in<br/>\n"
                  + "<i>" + extLibsBruker + "</i>. " + ToolsFolder.reinstallAdvice(),
              NAME + " error", JOptionPane.ERROR_MESSAGE);
        }
        return false;
      }
    }

    for (InputLcmsFile f: inputs) {
      if (!DiaTracerOutput.isConverted(f) || isReused(f)) {
        continue;
      }

      List<String> cmd = new ArrayList<>();
      if (isRust) {
        cmd.add(binDiaTracer.toAbsolutePath().normalize().toString());
      } else {
        cmd.addAll(Fragpipe.getJavaCmd());
        if (Fragpipe.headless) {
          cmd.add("-Djava.awt.headless=true");
        }
        cmd.add("-Xmx" + ramGb + "G");
        cmd.add(createJavaDParamString("libs.bruker.dir", extLibsBruker.toString()));
        cmd.add("-jar");
        cmd.add(binDiaTracer.toAbsolutePath().toString());
      }
      Path licensePath = FragpipeLocations.locateLicense();
      if (licensePath != null) {
        cmd.add("--license");
        cmd.add(licensePath.toAbsolutePath().normalize().toString());
      }
      cmd.add("--dFilePath");
      cmd.add(f.getPath().toAbsolutePath().normalize().toString());
      cmd.add("--workDir");
      cmd.add(wd.toAbsolutePath().normalize().toString());
      cmd.add("--threadNum");
      cmd.add(String.valueOf(threads));
      if (isRust) {
        cmd.add("--lib");
        cmd.add(brukerTimsdataLib.toAbsolutePath().normalize().toString());
      }
      cmd.add("--writeInter");
      cmd.add(writeIntermediateFiles ? "1" : "0");
      cmd.add("--deltaApexIM");
      cmd.add(String.valueOf(imTolerance));
      cmd.add("--deltaApexRT");
      cmd.add(String.valueOf(apexScanDeltaRange));
      cmd.add("--massDefectFilter");
      cmd.add(massDefectFilter ? "1" : "0");
      cmd.add("--massDefectOffset");
      cmd.add(String.valueOf(massDefectOffset));
      cmd.add("--ms1MS2Corr");
      cmd.add(String.valueOf(ms1MS2Corr));
      cmd.add("--RFMax");
      cmd.add(String.valueOf(rfMax));

      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.directory(wd.toFile());
      pbis.add(PbiBuilder.from(pb));
    }

    isConfigured = true;
    return true;
  }

  /**
   * Whether the input's diaTracer output takes its place: every .d diaTracer converts when it runs,
   * and only the .d with reused output when it does not.
   */
  public boolean isReplacedByOutput(InputLcmsFile f) {
    return DiaTracerOutput.isConverted(f) && (isRun || isReused(f));
  }

  public List<InputLcmsFile> outputs(List<InputLcmsFile> inputs) {
    List<InputLcmsFile> out = new ArrayList<>();
    for (InputLcmsFile f: inputs) {
      if (isReplacedByOutput(f)) {
        out.add(new InputLcmsFile(DiaTracerOutput.of(f.getPath().toAbsolutePath().normalize()), f.getExperiment(), f.getReplicate(), "DDA"));
      } else {
        out.add(f);
      }
    }
    return out;
  }
}
