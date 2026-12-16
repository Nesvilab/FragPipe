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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.fragpipe.messages.NoteConfigDiann;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.LoggerFactory;

public class CmdDiannTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /**
   * DIA-NN is given the library the Predicted Library step saves where its "Save library as" says,
   * with the extension of the format the run writes, whatever was typed; with the box blank, the
   * one in the work directory, as before. A library named on the DIA-NN panel still takes
   * precedence, and plexDIA builds library_2.tsv from the saved library, still refusing a Parquet
   * one.
   */
  @Test
  public void diannIsGivenThePredictedLibraryWhereItIsSaved() throws Exception {
    final Path wd = tmp.newFolder("run").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String saveAs = libs.resolve("hela.parquet").toString();
    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      assertEquals(libs.resolve("hela.tsv").toString(), libraryOf(diann(wd, saveAs, "tsv", "", false)));
      assertEquals(libs.resolve("hela.parquet").toString(), libraryOf(diann(wd, saveAs, "parquet", "", false)));
      assertEquals(libs.resolve("hela.tsv").toString(),
          libraryOf(diann(wd, "  " + libs.resolve("hela") + "  ", "tsv", "", false)));
      assertEquals(wd.toAbsolutePath().normalize().resolve("fragpipe-predicted-speclib.tsv").toString(),
          libraryOf(diann(wd, "", "tsv", "", false)));

      final Path panel = Files.writeString(libs.resolve("panel.tsv"), "");
      assertEquals(panel.toString(), libraryOf(diann(wd, saveAs, "tsv", panel.toString(), false)));

      final CmdDiann plex = diann(wd, saveAs, "tsv", "", true);
      final List<List<String>> commands = commandsOf(plex);
      assertTrue(commands.toString(), commands.get(0).contains(libs.resolve("hela.tsv").toString()));
      assertEquals("library_2.tsv", libraryOf(plex));

      shown.list.clear();
      assertNull(diann(wd, saveAs, "parquet", "", true));
      assertEquals(List.of("plexDIA requires the predicted spectral library in TSV format."),
          shown.list.stream().filter(e -> e.getLevel() == Level.ERROR).map(ILoggingEvent::getFormattedMessage)
              .collect(Collectors.toList()));
    } finally {
      swingUtilsLog.detachAppender(shown);
    }
  }

  /**
   * Before it runs, DIA-NN deletes the reports an earlier FragDIA run left in its output folder,
   * but never the predicted library it is given, should "Save library as" have put it in that
   * folder, under a name a library may have there, as a predicted library is named. Only files
   * directly in the folder are deleted: a folder in it, such as plex-library, is left with what it
   * holds.
   */
  @Test
  public void diannKeepsThePredictedLibraryAmongFragDiasReports() throws Exception {
    final Path wd = tmp.newFolder("run").toPath();
    final Path out = Files.createDirectories(wd.resolve("exp").resolve("dia-quant-output"));
    final Path library = Files.writeString(out.resolve("fragpipe-predicted-speclib-hela.tsv"), "");
    final Path precursor = Files.writeString(out.resolve("precursor.parquet"), "");
    final Path plexLibrary = Files.createDirectories(out.resolve("plex-library"));
    Files.writeString(plexLibrary.resolve("library.parquet"), "");
    assertNull(CmdTransferLearning.outputPathRefusal(wd, library.toString(), "tsv", true, false,
        List.of(wd.resolve("exp"))));
    final CmdDiann cmd = diann(wd, library.toString(), "tsv", "", false);
    assertEquals(library.toString(), libraryOf(cmd));
    final List<String> deleted = cmd.getBuilderDescriptor().pbis.stream()
        .filter(pbi -> pbi.name.endsWith(" delete FragDIA reports"))
        .map(pbi -> Paths.get(pbi.pb.command().get(pbi.pb.command().size() - 1)).toAbsolutePath().normalize().toString())
        .collect(Collectors.toList());
    assertEquals(List.of(precursor.toAbsolutePath().normalize().toString()), deleted);
  }

  /**
   * DIA-NN's panel naming the library the Predicted Library step writes in this run, which the step
   * writes before DIA-NN runs, is searched though it is not there yet, as in a first run; with the
   * box of "Save library as" blank, the library in the work directory likewise. Any other library
   * named there that does not exist is refused as before: the extension typed into "Save library
   * as", which the format replaces, the library in the work directory when the box names another,
   * and the same library with the step off.
   */
  @Test
  public void diannNamingTheLibraryThisRunPredictsNeedNotFindItYet() throws Exception {
    final Path wd = tmp.newFolder("run").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String saveAs = libs.resolve("hela.parquet").toString();
    final String library = libs.resolve("hela.tsv").toString();
    final String inWd = wd.toAbsolutePath().normalize().resolve("fragpipe-predicted-speclib.tsv").toString();
    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      assertEquals(library, libraryOf(diann(wd, saveAs, "tsv", library, false)));
      assertEquals(inWd, libraryOf(diann(wd, "", "tsv", inWd, false)));
      assertEquals(List.of(), errors(shown));
      assertFalse(Files.exists(Path.of(library)));
      assertFalse(Files.exists(Path.of(inWd)));

      for (String other : List.of(saveAs, inWd)) {
        shown.list.clear();
        assertNull(other, diann(wd, saveAs, "tsv", other, false));
        assertEquals(other, List.of(notReadable(other)), errors(shown));
      }
      shown.list.clear();
      assertNull("the step off", diann(wd, false, saveAs, "tsv", library, false));
      assertEquals(List.of(notReadable(library)), errors(shown));
    } finally {
      swingUtilsLog.detachAppender(shown);
    }
  }

  /**
   * On Windows, DIA-NN's panel naming a library on a drive that is not there, with no folder to
   * start from, as {@code Q:} or {@code Q:lib.tsv} is, which Java cannot make absolute, is refused as
   * a library that is not there, as before, while the Predicted Library step runs, with "Save
   * library as" blank or not. Skipped elsewhere, and where every drive letter is taken.
   */
  @Test
  public void diannNamingALibraryOnADriveThatIsNotThereIsRefusedAsNotReadable() throws Exception {
    final String missing = PredictedLibraryTest.onAMissingDrive("lib.tsv");
    final Path wd = tmp.newFolder("run").toPath();
    final String saveAs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize().resolve("hela.tsv").toString();
    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      for (String library : List.of(missing.substring(0, 2), missing)) {
        for (String predictedLibraryPath : List.of("", saveAs)) {
          final String label = library + ", \"" + predictedLibraryPath + "\"";
          shown.list.clear();
          assertNull(label, diann(wd, predictedLibraryPath, "tsv", library, false));
          assertEquals(label, List.of(notReadable(library)), errors(shown));
        }
      }
    } finally {
      swingUtilsLog.detachAppender(shown);
    }
  }

  /**
   * With a path in "Save library as", a library named on DIA-NN's panel that the Predicted Library
   * step deletes before predicting, the library of one file of the name in the other format, is
   * refused when the run starts, so that DIA-NN does not find it gone only after the prediction;
   * the refusal names the library written. Configuring deletes nothing. The library written is not
   * refused, nor a library the step does not delete, nor anything with the box blank or with the
   * step off. Under plexDIA too
   * ({@link #diannPlexDiaNamingALibraryThePredictionDeletesIsRefused}).
   */
  @Test
  public void diannNamingALibraryThePredictionDeletesIsRefused() throws Exception {
    final Path wd = tmp.newFolder("run").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String saveAs = libs.resolve("hela.tsv").toString();
    final Path parquet = Files.writeString(libs.resolve("hela.parquet"), "an earlier library");
    final Path tsv = Files.writeString(libs.resolve("hela.tsv"), "an earlier library");
    final Path other = Files.writeString(libs.resolve("other.tsv"), "");
    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      for (String format : List.of("tsv", "parquet")) {
        final Path written = format.equals("tsv") ? tsv : parquet;
        final Path deleted = format.equals("tsv") ? parquet : tsv;
        shown.list.clear();
        assertNull(format, diann(wd, saveAs, format, deleted.toString(), false));
        assertEquals(format, List.of(deletedBeforePredicting(deleted.toString(), written)), errors(shown));
        assertEquals(format, written.toString(), libraryOf(diann(wd, saveAs, format, written.toString(), false)));
      }
      shown.list.clear();
      assertEquals(other.toString(), libraryOf(diann(wd, saveAs, "tsv", other.toString(), false)));
      assertEquals("the step off", parquet.toString(), libraryOf(diann(wd, false, saveAs, "tsv",
          parquet.toString(), false)));
      final Path inWd = Files.writeString(wd.resolve("fragpipe-predicted-speclib.parquet"), "");
      assertEquals("the box blank", inWd.toString(), libraryOf(diann(wd, "", "tsv", inWd.toString(), false)));
      assertEquals(List.of(), errors(shown));
      for (Path p : List.of(parquet, tsv, other, inWd)) {
        assertTrue(p.toString(), Files.exists(p));
      }
    } finally {
      swingUtilsLog.detachAppender(shown);
    }
  }

  /**
   * Under plexDIA, which builds library_2.tsv from the library this run builds and does not read
   * the library named on DIA-NN's panel, one the Predicted Library step deletes before predicting
   * is refused all the same when the run starts, as it would be deleted without a word; the
   * refusal names the library written. Configuring deletes nothing. The library written is not
   * refused, nor a library the step does not delete, nor anything with the step off.
   */
  @Test
  public void diannPlexDiaNamingALibraryThePredictionDeletesIsRefused() throws Exception {
    final Path wd = tmp.newFolder("run").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String saveAs = libs.resolve("hela.tsv").toString();
    final Path parquet = Files.writeString(libs.resolve("hela.parquet"), "an earlier library");
    final Path tsv = Files.writeString(libs.resolve("hela.tsv"), "an earlier library");
    final Path other = Files.writeString(libs.resolve("other.tsv"), "");
    final ListAppender<ILoggingEvent> shown = new ListAppender<>();
    final Logger swingUtilsLog = (Logger) LoggerFactory.getLogger(SwingUtils.class);
    shown.start();
    swingUtilsLog.addAppender(shown);
    try {
      assertNull(diann(wd, saveAs, "tsv", " " + parquet + " ", true));
      assertEquals(List.of(deletedBeforePredicting(parquet.toString(), tsv)), errors(shown));

      shown.list.clear();
      for (Path kept : List.of(tsv, other)) {
        final CmdDiann plex = diann(wd, saveAs, "tsv", kept.toString(), true);
        assertEquals(kept.toString(), "library_2.tsv", libraryOf(plex));
        assertTrue(kept.toString(), commandsOf(plex).get(0).contains(tsv.toString()));
      }
      // with the step off, library_2.tsv is built from the empirical spectral library
      Files.writeString(Files.createDirectories(wd.resolve("exp")).resolve("library.tsv"), "");
      assertEquals("the step off", "library_2.tsv", libraryOf(diann(wd, false, saveAs, "tsv", parquet.toString(),
          true)));
      assertEquals(List.of(), errors(shown));
      for (Path p : List.of(parquet, tsv, other)) {
        assertTrue(p.toString(), Files.exists(p));
      }
    } finally {
      swingUtilsLog.detachAppender(shown);
    }
  }

  /**
   * How a run refuses a library named on DIA-NN's panel that the Predicted Library step deletes
   * before predicting, naming the library {@code written}, as the log shows it.
   */
  private static String deletedBeforePredicting(String library, Path written) {
    return SwingUtils.stripHtml("<b>Spectral library (optional)</b> in the <b>DIA-NN</b> panel of the <b>Quant</b> "
        + "tab names " + library + ", which <b>Spectral library prediction</b> deletes before it predicts the "
        + "library <b>Save library as (optional)</b> in the <b>Library Builder</b> tab names.\nThe library the "
        + "prediction writes is " + written + ".\nPlease name that library in the box, or clear the box.");
  }

  /** How a run refuses a library named on DIA-NN's panel that does not exist, as the log shows it. */
  private static String notReadable(String library) {
    return SwingUtils.stripHtml("The custom library file does not exist or is not readable: " + library
        + "<br>Please double check the <b>spectral library (optinal)</b> box in the <b>DIA-NN</b> panel of the "
        + "<b>Quant</b> tab.");
  }

  private static List<String> errors(ListAppender<ILoggingEvent> shown) {
    return shown.list.stream().filter(e -> e.getLevel() == Level.ERROR).map(ILoggingEvent::getFormattedMessage)
        .collect(Collectors.toList());
  }

  /**
   * A dry run of DIA-NN on one DIA file, DIA-NN 1.8.1 set in the Config tab, with the Predicted
   * Library step on and saving its library as {@code predictedLibraryPath} in {@code format}, or
   * null when the run is refused.
   *
   * @param libraryPath the DIA-NN panel's "Spectral library (optional)"
   */
  private CmdDiann diann(Path wd, String predictedLibraryPath, String format, String libraryPath,
      boolean isRunPlex) {
    return diann(wd, true, predictedLibraryPath, format, libraryPath, isRunPlex);
  }

  /** As above, with the Predicted Library step on or off. */
  private CmdDiann diann(Path wd, boolean isPrediction, String predictedLibraryPath, String format,
      String libraryPath, boolean isRunPlex) {
    final NoteConfigDiann earlier = Bus.getStickyEvent(NoteConfigDiann.class);
    final NoteConfigDiann note = new NoteConfigDiann("C:/diann/DiaNN.exe", "1.8.1", null, true);
    final boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    Bus.postSticky(note);
    try {
      final CmdDiann cmd = new CmdDiann(true, wd);
      final LcmsFileGroup group = new LcmsFileGroup("exp", List.of(
          new InputLcmsFile(tmp.getRoot().toPath().resolve("data").resolve("run.mzML"), "exp", null, "DIA")));
      final boolean configured = cmd.configure(null, List.of(group), 4, Set.of(), "", false, true, false, false,
          "db.fasta", libraryPath, false, false, "", true, isRunPlex, false, "C618.36036", "C620.9776",
          "C624.36722", tmp.getRoot().toPath().resolve("fragpipe.jar"), note, false, 0.01f, 0.01f, 0.01f, 0.01f,
          isPrediction, format, predictedLibraryPath, "rev_");
      return configured ? cmd : null;
    } finally {
      Fragpipe.headless = wasHeadless;
      if (earlier == null) {
        Bus.removeStickyEvent(NoteConfigDiann.class);
      } else {
        Bus.postSticky(earlier);
      }
    }
  }

  private static List<List<String>> commandsOf(CmdDiann cmd) {
    return cmd.getBuilderDescriptor().pbis.stream().map(pbi -> pbi.pb.command()).collect(Collectors.toList());
  }

  /** The library the DIA-NN command is given. */
  private static String libraryOf(CmdDiann cmd) {
    final List<String> run = commandsOf(cmd).stream().filter(c -> c.contains("--lib")).findFirst().orElseThrow();
    return run.get(run.indexOf("--lib") + 1);
  }

  /**
   * DIA-NN searches the predicted library's entries whenever the Predicted Library step
   * runs, unless a library named on the panel replaces it - which plexDIA ignores, building
   * library_2.tsv from the predicted library instead.
   */
  @Test
  public void searchesThePredictedLibraryUnlessAPanelLibraryReplacesIt() {
    assertTrue(CmdDiann.searchesPredictedLibrary(true, "", false));
    assertTrue(CmdDiann.searchesPredictedLibrary(true, null, false));
    assertFalse("Predicted Library off", CmdDiann.searchesPredictedLibrary(false, "", false));
    assertFalse("Predicted Library off under plexDIA", CmdDiann.searchesPredictedLibrary(false, "", true));
    assertFalse("a library named on the panel", CmdDiann.searchesPredictedLibrary(true, "C:/lib.tsv", false));
    assertTrue("plexDIA's library_2.tsv", CmdDiann.searchesPredictedLibrary(true, "", true));
    assertTrue("plexDIA ignores the panel library", CmdDiann.searchesPredictedLibrary(true, "C:/lib.tsv", true));
  }

  /**
   * DIA-NN searches the empirical spectral library, library.tsv, when the Predicted Library
   * step does not run and no library named on the panel replaces it - which plexDIA
   * ignores, building library_2.tsv from the EmpLib instead. FragSpecLib then writes it in TSV.
   */
  @Test
  public void searchesTheEmpLibUnlessAnotherLibraryReplacesIt() {
    assertTrue(CmdDiann.searchesEmpLib(false, "", false));
    assertTrue(CmdDiann.searchesEmpLib(false, null, false));
    assertFalse("the predicted library", CmdDiann.searchesEmpLib(true, "", false));
    assertFalse("plexDIA from the predicted library", CmdDiann.searchesEmpLib(true, "", true));
    assertFalse("a library named on the panel", CmdDiann.searchesEmpLib(false, "C:/lib.tsv", false));
    assertTrue("plexDIA's library_2.tsv", CmdDiann.searchesEmpLib(false, "", true));
    assertTrue("plexDIA ignores the panel library", CmdDiann.searchesEmpLib(false, "C:/lib.tsv", true));
  }

  @Test
  @SuppressWarnings("unchecked")
  public void testCollectAllMods() throws Exception {
    CmdDiann cmdDiann = new CmdDiann(true, Paths.get("."));
    Method getPlexDiannFlagsMethod = CmdDiann.class.getDeclaredMethod("getPlexDiannFlags", String.class, String.class, String.class);
    getPlexDiannFlagsMethod.setAccessible(true);

    List<String> expectedFlags = Arrays.asList(
        "--fixed-mod",
        "label,618.36036,C,label",
        "--channels",
        "label,L,C,0.0;label,M,C,2.6172485;label,H,C,6.006897",
        "--peak-translation",
        "--original-mods");
    List<String> actualFlags = (List<String>) getPlexDiannFlagsMethod.invoke(cmdDiann, "C618.36036", "C620.9776", "C624.36722");
    assertEquals(expectedFlags, actualFlags);

    expectedFlags = Arrays.asList(
        "--fixed-mod",
        "label,0,K,label",
        "--fixed-mod",
        "label,0,R,label",
        "--channels",
        "label,L,KR,0.0:0.0;label,M,KR,4.025107:6.020129;label,H,KR,8.014199:10.008269",
        "--peak-translation",
        "--original-mods");
    actualFlags = (List<String>) getPlexDiannFlagsMethod.invoke(cmdDiann, "K0;R0", "K4.025107;R6.020129", "K8.014199;R10.008269");
    assertEquals(expectedFlags, actualFlags);

    expectedFlags = Arrays.asList(
        "--fixed-mod",
        "label,0,R,label",
        "--fixed-mod",
        "label,0,K,label",
        "--channels",
        "label,L,KR,0.0:0.0;label,M,KR,4.025107:6.020129;label,H,KR,8.014199:10.008269",
        "--peak-translation",
        "--original-mods");
    actualFlags = (List<String>) getPlexDiannFlagsMethod.invoke(cmdDiann, "R0;K0", "K4.025107;R6.020129;", "R10.008269;K8.014199");
    assertEquals(expectedFlags, actualFlags);

    expectedFlags = Arrays.asList(
        "--fixed-mod",
        "label,618.36036,C,label",
        "--fixed-mod",
        "label,0,nKR,label",
        "--channels",
        "label,L,CKRn,0.0:0.0:0.0:0.0;label,M,CKRn,2.6172485:4.322:4.322:4.322;label,H,CKRn,6.006897:5.4:5.4:5.4",
        "--peak-translation",
        "--original-mods");
    actualFlags = (List<String>) getPlexDiannFlagsMethod.invoke(cmdDiann, "C618.36036;nKR0", "C620.9776;nKR4.322", "C624.36722;nKR5.4");
    assertEquals(expectedFlags, actualFlags);
  }

  @Test(expected = Exception.class)
  @SuppressWarnings("unchecked")
  public void testCollectAllMods2() throws Exception {
    CmdDiann cmdDiann = new CmdDiann(true, Paths.get("."));
    Method getPlexDiannFlagsMethod = CmdDiann.class.getDeclaredMethod("getPlexDiannFlags", String.class, String.class, String.class);
    getPlexDiannFlagsMethod.setAccessible(true);

    List<String> expectedFlags = Arrays.asList(
        "--fixed-mod",
        "label,618.36036,C,label",
        "--fixed-mod",
        "label,0,nKR,label",
        "--channels",
        "label,L,CKRn,0.0:0.0:0.0:0.0;label,M,CKRn,2.6172485:4.322:4.322:4.322;label,H,CKRn,6.006897:5.4:5.4:5.4",
        "--peak-translation",
        "--original-mods");
    List<String> actualFlags = (List<String>) getPlexDiannFlagsMethod.invoke(cmdDiann, "C618.36036;nKR0", "C620.9776;", "C624.36722;nKR5.4");
    assertEquals(expectedFlags, actualFlags);
  }

  @Test(expected = Exception.class)
  @SuppressWarnings("unchecked")
  public void testCollectAllMods3() throws Exception {
    CmdDiann cmdDiann = new CmdDiann(true, Paths.get("."));
    Method getPlexDiannFlagsMethod = CmdDiann.class.getDeclaredMethod("getPlexDiannFlags", String.class, String.class, String.class);
    getPlexDiannFlagsMethod.setAccessible(true);

    List<String> expectedFlags = Arrays.asList(
        "--fixed-mod",
        "label,618.36036,C,label",
        "--fixed-mod",
        "label,0,nKR,label",
        "--channels",
        "label,L,CKRn,0.0:0.0:0.0:0.0;label,M,CKRn,2.6172485:4.322:4.322:4.322;label,H,CKRn,6.006897:5.4:5.4:5.4",
        "--peak-translation",
        "--original-mods");
    List<String> actualFlags = (List<String>) getPlexDiannFlagsMethod.invoke(cmdDiann, "", "C620.9776;", "C624.36722;nKR5.4");
    assertEquals(expectedFlags, actualFlags);
  }
}
