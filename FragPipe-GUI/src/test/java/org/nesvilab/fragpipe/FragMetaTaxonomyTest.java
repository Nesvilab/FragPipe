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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.cmd.CmdFragMeta.DB_TYPES;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.cmd.CmdFragMeta;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.LoggerFactory;

/**
 * FragMeta reads the NCBI taxonomy dumps, names.dmp and nodes.dmp, that ship beside its windows/ and linux/
 * folders in tools/supporting/fragmeta. They are large files, so an installation can lack them. The run then
 * stops before it starts and names the missing file, instead of FragMeta failing on a path that does not exist.
 * So does a missing FragMeta binary.
 * <p>
 * FragMeta is a Rust program: its command is the binary for this platform, DbOptimizer and its flags, with
 * the workflow's number of threads, and no Java.
 * <p>
 * The database type is FragMeta's {@code --dbType} code. MGnify and Custom read the taxonomy from a table
 * the user selects, passed as {@code --customTaxonomyFile}, so a run with that file missing stops the
 * same way. UniProt reads it from the dumps and never passes the file.
 */
public class FragMetaTaxonomyTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final ListAppender<ILoggingEvent> logged = new ListAppender<>();
  private FragpipeLocations running;
  private boolean wasHeadless;
  private Path install;
  private Path fragmeta;
  private Path binary;
  private Path wd;

  @Before
  public void installFragPipe() throws IOException {
    install = tmp.newFolder("fragpipe-25.0").toPath().toAbsolutePath().normalize();
    fragmeta = install.resolve("tools/supporting/fragmeta");
    binary = install.resolve(CmdFragMeta.BIN.forThisPlatform());
    Files.createDirectories(binary.getParent());
    Files.createDirectories(install.resolve("lib"));
    for (Path f : Arrays.asList(install.resolve("lib/fragpipe-25.0.jar"), binary,
        fragmeta.resolve("names.dmp"), fragmeta.resolve("nodes.dmp"))) {
      Files.createFile(f);
    }
    wd = tmp.newFolder("wd").toPath().toAbsolutePath().normalize();

    running = FragpipeLocations.Holder.locations;
    FragpipeLocations.Holder.locations = FragpipeLocations.forJar(install.resolve("lib/fragpipe-25.0.jar"), false,
        Collections.emptyList());
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    logged.start();
    locationsLog().addAppender(logged);
    dialogLog().addAppender(logged);
  }

  @After
  public void restore() {
    locationsLog().detachAppender(logged);
    dialogLog().detachAppender(logged);
    FragpipeLocations.Holder.locations = running;
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void taxonomyDumpsBesideTheBinaryArePassedToFragMeta() {
    CmdFragMeta cmd = new CmdFragMeta(true, wd);

    assertTrue(configure(cmd));

    List<String> command = cmd.getBuilderDescriptor().pbis.get(0).pb.command();
    assertEquals(binary.toString(), command.get(0));
    assertEquals(fragmeta.resolve("names.dmp").toString(), command.get(command.indexOf("--taxonNameFile") + 1));
    assertEquals(fragmeta.resolve("nodes.dmp").toString(), command.get(command.indexOf("--taxonNodeFile") + 1));
  }

  /**
   * The binary for this platform, then DbOptimizer and the flags in the order FragPipe has always passed them,
   * then the workflow's number of threads. Nothing of Java: no java, no -jar, no -Xmx.
   */
  @Test
  public void theCommandIsTheBinaryForThisPlatformDbOptimizerItsFlagsAndTheThreads() {
    CmdFragMeta cmd = new CmdFragMeta(true, wd);

    assertTrue(cmd.configure(null, 6, wd.resolve("db.fas").toString(), "rev_", DB_TYPES.indexOf("UniProt"), "", 3,
        0.1, "Homo sapiens", 2, ""));

    List<String> command = command(cmd);
    assertEquals(install.resolve(OsUtils.isWindows() ? "tools/supporting/fragmeta/windows/fragmeta.exe"
        : "tools/supporting/fragmeta/linux/fragmeta").toString(), command.get(0));
    assertEquals(Arrays.asList(binary.toString(), "DbOptimizer",
        "--projectDir", wd.toString(),
        "--fastaFile", wd.resolve("db.fas").toString(),
        "--outdir", wd.toString(),
        "--decoyTag", "rev_",
        "--dbType", "0",
        "--minUniqPeptCnt", "3",
        "--minDominanceRatio", "0.1",
        "--taxonNameFile", fragmeta.resolve("names.dmp").toString(),
        "--taxonNodeFile", fragmeta.resolve("nodes.dmp").toString(),
        "--hostName", "\"Homo sapiens\"",
        "--iterations", "2",
        "--threads", "6"), command);
    assertFalse(command.toString(), command.contains("-jar"));
    assertTrue(command.toString(), command.stream().noneMatch(arg -> arg.startsWith("-Xmx")
        || arg.startsWith("-Djava") || arg.matches("(?i).*\\bjavaw?(\\.exe)?")));
  }

  /** The panel's own options come last, after the threads, as they came after every other flag. */
  @Test
  public void thePanelsOptionsComeAfterTheThreads() {
    CmdFragMeta cmd = new CmdFragMeta(true, wd);

    assertTrue(cmd.configure(null, 4, wd.resolve("db.fas").toString(), "rev_", 0, "", 3, 0.1, "Homo sapiens", 2,
        " --deduplicate 1 "));

    List<String> command = command(cmd);
    assertEquals(Arrays.asList("--iterations", "2", "--threads", "4", "--deduplicate 1"),
        command.subList(command.size() - 5, command.size()));
  }

  /** FragPipe always has a number of threads; without one, FragMeta takes its own default, all CPUs. */
  @Test
  public void noThreadCountLeavesFragMetaItsDefault() {
    CmdFragMeta cmd = new CmdFragMeta(true, wd);

    assertTrue(cmd.configure(null, 0, wd.resolve("db.fas").toString(), "rev_", 0, "", 3, 0.1, "Homo sapiens", 2, ""));

    assertFalse(command(cmd).toString(), command(cmd).contains("--threads"));
  }

  @Test
  public void aMissingBinaryStopsTheRunAndIsNamed() throws IOException {
    Files.delete(binary);

    assertFalse(configure(new CmdFragMeta(true, wd)));

    assertTrue(errors(), errors().contains(binary.toString()));
    assertFalse(errors(), errors().contains("names.dmp"));
    assertFalse(errors(), errors().contains("nodes.dmp"));
  }

  /** FragMeta has binaries for Windows and Linux only; on macOS the run stops, as PTMProphet-rs's does. */
  @Test
  public void macOsIsRefused() {
    String was = System.getProperty("os.name");
    System.setProperty("os.name", "Mac OS X");
    try {
      assertFalse(configure(new CmdFragMeta(true, wd)));
    } finally {
      System.setProperty("os.name", was);
    }

    assertTrue(errors(), errors().contains("FragMeta does not support Mac OS X. It only supports Windows and Linux."));
  }

  @Test
  public void aMissingTaxonomyDumpStopsTheRunAndIsNamed() throws IOException {
    Files.delete(fragmeta.resolve("nodes.dmp"));

    assertFalse(configure(new CmdFragMeta(true, wd)));

    String errors = logged.list.stream().filter(e -> e.getLevel() == Level.ERROR)
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.joining("\n"));
    assertTrue(errors, errors.contains(fragmeta.resolve("nodes.dmp").toString()));
    assertFalse(errors, errors.contains("names.dmp"));
  }

  @Test
  public void uniProtPassesItsCodeAndTheSettingsLeftInThePanel() {
    CmdFragMeta cmd = new CmdFragMeta(true, wd);

    assertTrue(configure(cmd, DB_TYPES.indexOf("UniProt"), "", 3, 0.1));

    List<String> command = command(cmd);
    assertEquals("0", valueOf(command, "--dbType"));
    assertEquals("3", valueOf(command, "--minUniqPeptCnt"));
    assertEquals("0.1", valueOf(command, "--minDominanceRatio"));
    assertFalse(command.toString(), command.contains("--customTaxonomyFile"));
  }

  @Test
  public void theRemovedSettingsAreLeftToFragMetasDefaults() {
    CmdFragMeta cmd = new CmdFragMeta(true, wd);

    assertTrue(configure(cmd));

    List<String> command = command(cmd);
    for (String flag : Arrays.asList("--qvalue", "--deltaHyperscore", "--minPeptCntPerProt", "--minUniqPeptCntPerProt")) {
      assertFalse(flag, command.contains(flag));
    }
  }

  @Test
  public void uniProtIgnoresATaxonomyFileLeftInTheField() throws IOException {
    Path taxonomy = Files.createFile(wd.resolve("taxonomy.tsv"));
    CmdFragMeta cmd = new CmdFragMeta(true, wd);

    assertTrue(configure(cmd, 0, taxonomy.toString(), 3, 0.1));

    assertFalse(command(cmd).contains("--customTaxonomyFile"));
  }

  @Test
  public void mgnifyAndCustomPassTheirCodeAndTheTaxonomyFile() throws IOException {
    Path taxonomy = Files.createFile(wd.resolve("genomes-all_metadata.tsv"));
    for (String dbType : Arrays.asList("MGnify", "Custom")) {
      CmdFragMeta cmd = new CmdFragMeta(true, wd);

      assertTrue(dbType, configure(cmd, DB_TYPES.indexOf(dbType), " " + taxonomy + " ", 3, 0.1));

      List<String> command = command(cmd);
      assertEquals(dbType, String.valueOf(DB_TYPES.indexOf(dbType)), valueOf(command, "--dbType"));
      assertEquals(dbType, taxonomy.toString(), valueOf(command, "--customTaxonomyFile"));
      // the NCBI dumps still go along, so entries with OS= and OX= in a mixed database resolve
      assertEquals(dbType, fragmeta.resolve("names.dmp").toString(), valueOf(command, "--taxonNameFile"));
      assertEquals(dbType, fragmeta.resolve("nodes.dmp").toString(), valueOf(command, "--taxonNodeFile"));
    }
  }

  @Test
  public void customWithoutATaxonomyFileStopsTheRun() {
    assertFalse(configure(new CmdFragMeta(true, wd), DB_TYPES.indexOf("Custom"), "  ", 3, 0.1));

    assertTrue(errors(), errors().contains("Custom database type needs a taxonomy file"));
    assertTrue(errors(), errors().contains("Please select the Custom database's taxonomy table as the"));
  }

  @Test
  public void mgnifyWithAMissingTaxonomyFileStopsTheRunAndNamesIt() {
    String missing = wd.resolve("no-such-genomes-all_metadata.tsv").toString();

    assertFalse(configure(new CmdFragMeta(true, wd), DB_TYPES.indexOf("MGnify"), missing, 3, 0.1));

    assertTrue(errors(), errors().contains(missing));
  }

  @Test
  public void aFolderIsNotATaxonomyFile() {
    assertFalse(configure(new CmdFragMeta(true, wd), DB_TYPES.indexOf("Custom"), wd.toString(), 3, 0.1));

    assertTrue(errors(), errors().contains(wd.toString()));
  }

  private boolean configure(CmdFragMeta cmd) {
    return configure(cmd, 0, "", 1, 0.1);
  }

  private boolean configure(CmdFragMeta cmd, int dbType, String taxonomyFile, int minUniqPeptCnt,
      double minDominanceRatio) {
    return cmd.configure(null, 8, wd.resolve("db.fas").toString(), "rev_", dbType, taxonomyFile, minUniqPeptCnt,
        minDominanceRatio, "Homo sapiens", 2, "");
  }

  private static List<String> command(CmdFragMeta cmd) {
    return cmd.getBuilderDescriptor().pbis.get(0).pb.command();
  }

  private static String valueOf(List<String> command, String flag) {
    int i = command.indexOf(flag);
    assertTrue(flag + " in " + command, i >= 0 && i + 1 < command.size());
    return command.get(i + 1);
  }

  private String errors() {
    return logged.list.stream().filter(e -> e.getLevel() == Level.ERROR)
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.joining("\n"));
  }

  private static Logger locationsLog() {
    return (Logger) LoggerFactory.getLogger(FragpipeLocations.class);
  }

  /** In headless mode the error dialogs are logged here instead of shown. */
  private static Logger dialogLog() {
    return (Logger) LoggerFactory.getLogger(SwingUtils.class);
  }
}
