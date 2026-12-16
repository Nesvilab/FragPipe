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

import static org.nesvilab.utils.OsUtils.getOsName;
import static org.nesvilab.utils.OsUtils.isUnix;
import static org.nesvilab.utils.OsUtils.isWindows;

import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.PlatformBinary;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;

import java.awt.*;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.stream.Stream;

/**
 * Runs FragMeta's DbOptimizer, the metaproteomics database preparation of the Database tab. FragMeta is a Rust
 * program with a binary for Windows and one for Linux ({@link #BIN}), and runs with the workflow's number of threads
 * ({@code --threads}).
 */
public class CmdFragMeta extends CmdBase {

  public static String NAME = "FragMeta";
  public static final PlatformBinary BIN = new PlatformBinary(
      "tools/supporting/fragmeta/windows/fragmeta.exe", "tools/supporting/fragmeta/linux/fragmeta");
  /**
   * The name components.json gives FragMeta, under which it names the version the log shows:
   * its files carry none.
   */
  public static final String COMPONENT = "fragmeta";
  /** NCBI taxonomy dumps that FragMeta reads, beside its windows/ and linux/ folders. */
  public static final String NAMES_DMP = "tools/supporting/fragmeta/names.dmp";
  public static final String NODES_DMP = "tools/supporting/fragmeta/nodes.dmp";
  /**
   * The database types FragMeta's {@code --dbType} accepts, each at the index of its code: UniProt
   * reads the taxonomy from the OS= and OX= headers against the NCBI dumps, while MGnify and Custom
   * read it from a taxonomy table given as {@code --customTaxonomyFile}.
   */
  public static final List<String> DB_TYPES = Collections.unmodifiableList(Arrays.asList("UniProt", "MGnify", "Custom"));

  /** Whether the {@code --dbType} code needs {@code --customTaxonomyFile}: MGnify and Custom do, UniProt does not. */
  public static boolean needsTaxonomyFile(int dbType) {
    return dbType != 0;
  }

  public CmdFragMeta(boolean isRun, Path workDir) {
    super(isRun, workDir);
  }

  @Override
  public String getCmdName() {
    return NAME;
  }

  public boolean configure(Component component,
      int threads,
      String fastaPath,
      String decoyTag,
      int dbType,
      String taxonomyFile,
      int minUniqPeptCnt,
      double minDominanceRatio,
      String hostName,
      int iterations,
      String cmdLineOpts) {
    initPreConfig();

    if (!isWindows() && !isUnix()) {
      SwingUtils.showErrorDialog(component, "FragMeta does not support " + getOsName() + ". It only supports Windows and Linux.", NAME + " error");
      return false;
    }
    if (dbType < 0 || dbType >= DB_TYPES.size()) {
      SwingUtils.showErrorDialog(component, "Unknown FragMeta database type: " + dbType + ".", NAME + " error");
      return false;
    }
    taxonomyFile = taxonomyFile == null ? "" : taxonomyFile.trim();
    if (needsTaxonomyFile(dbType) && !isExistingFile(taxonomyFile)) {
      String dbTypeName = DB_TYPES.get(dbType);
      SwingUtils.showErrorDialog(component, (taxonomyFile.isEmpty()
              ? "FragMeta's " + dbTypeName + " database type needs a taxonomy file, but none is selected."
              : "FragMeta's taxonomy file does not exist or is not a file:\n" + taxonomyFile)
              + "\nPlease select the " + dbTypeName + " database's taxonomy table as the <b>Taxonomy file</b> in the FragMeta panel of the <b>Database</b> tab.",
          NAME + " error");
      return false;
    }

    // The taxonomy dumps are large files that an installation can lack: name them, and a missing FragMeta binary,
    // before the run.
    List<Path> assets = FragpipeLocations.checkMissing(Stream.of(BIN.forThisPlatform(), NAMES_DMP, NODES_DMP));
    if (assets == null) {
      return false;
    }
    String bin = assets.get(0).toAbsolutePath().normalize().toString();
    String taxonNameFile = assets.get(1).toString();
    String taxonNodeFile = assets.get(2).toString();

    List<String> cmd = new ArrayList<>();
    cmd.add(bin);
    cmd.add("DbOptimizer");
    cmd.add("--projectDir");
    cmd.add(wd.toAbsolutePath().normalize().toString());
    cmd.add("--fastaFile");
    cmd.add(fastaPath);
    cmd.add("--outdir");
    cmd.add(wd.toAbsolutePath().normalize().toString());
    cmd.add("--decoyTag");
    cmd.add(decoyTag);
    cmd.add("--dbType");
    cmd.add(String.valueOf(dbType));
    if (needsTaxonomyFile(dbType)) {
      cmd.add("--customTaxonomyFile");
      cmd.add(taxonomyFile);
    }
    cmd.add("--minUniqPeptCnt");
    cmd.add(String.valueOf(minUniqPeptCnt));
    cmd.add("--minDominanceRatio");
    cmd.add(String.valueOf(minDominanceRatio));
    cmd.add("--taxonNameFile");
    cmd.add(taxonNameFile.toString());
    cmd.add("--taxonNodeFile");
    cmd.add(taxonNodeFile.toString());
    cmd.add("--hostName");
    cmd.add(StringUtils.appendPrependOnce(hostName, "\""));
    cmd.add("--iterations");
    cmd.add(String.valueOf(iterations));
    // Before the panel's options: FragMeta takes the last --threads it is given, so one typed there wins.
    if (threads > 0) {
      cmd.add("--threads");
      cmd.add(String.valueOf(threads));
    }
    if (cmdLineOpts != null && !cmdLineOpts.trim().isEmpty()) {
      cmd.add(cmdLineOpts.trim());
    }

    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(wd.toFile());
    pbis.add(PbiBuilder.from(pb));
  
    isConfigured = true;
    return true;
  }

  private static boolean isExistingFile(String path) {
    if (path.isEmpty()) {
      return false;
    }
    try {
      return Files.isRegularFile(Paths.get(path));
    } catch (InvalidPathException e) {
      return false;
    }
  }

}
