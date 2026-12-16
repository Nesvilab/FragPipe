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

import java.io.IOError;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import java.util.stream.Collectors;
import org.junit.Assume;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.utils.OsUtils;

/**
 * Where the Predicted Library step writes its library, as the predictor, FragDIA and DIA-NN are
 * all told it: the work directory with "Save library as" blank, as before; otherwise the folder and
 * the name the box gives, with the extension of the format the library is written in, and for a
 * prediction server's chunks a folder of that name. The files deleted before predicting: with a
 * name in the box, the library of one file of that name in its folder, {@code <name>.parquet} and
 * {@code <name>.tsv}, as the file system finds them, and in a folder of chunks this prediction's own
 * Parquet files only, a folder of such a name listed for the run to refuse; with the box blank, as
 * before; and which of them a library named in an engine's own box is. And how a library
 * named in FragDIA's panel is known as predicted: by the mark in its footer, which only the
 * prediction step's metadata carries, or by its name.
 */
public class PredictedLibraryTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** A blank box, however blank, writes into the work directory, as the library always went. */
  @Test
  public void aBlankBoxWritesIntoTheWorkDirectory() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path abs = wd.toAbsolutePath().normalize();
    for (String blank : Arrays.asList(null, "", "   ")) {
      final String label = "\"" + blank + "\"";
      for (String format : List.of("tsv", "parquet")) {
        final PredictedLibrary diann = PredictedLibrary.forDiann(wd, blank, format);
        assertFalse(label, diann.isNamed());
        assertEquals(label, abs.resolve("fragpipe-predicted-speclib." + format), diann.library());
        assertEquals(label, abs, diann.outputDir());
        assertEquals(label, "fragpipe-predicted-speclib", diann.stem());
      }

      final PredictedLibrary local = PredictedLibrary.forFragDia(wd, blank, true);
      assertEquals(label, abs.resolve("fragpipe-predicted-speclib.parquet"), local.library());
      assertEquals(label, abs, local.outputDir());
      assertFalse(label, local.intoChunkFolder());

      final PredictedLibrary server = PredictedLibrary.forFragDia(wd, blank, false);
      assertTrue(label, server.intoChunkFolder());
      assertEquals(label, abs.resolve("fragpipe-predicted-speclib"), server.library());
      assertEquals(label, abs.resolve("fragpipe-predicted-speclib"), server.outputDir());
      assertEquals(label, "fragpipe-predicted-speclib", server.stem());
    }
  }

  /**
   * A path in the box names the folder, its parent, and the library's name, its file name less one
   * trailing .parquet or .tsv in any case; the extension is always the format's, replacing the one
   * typed or added to a name with none. The text is trimmed and the path normalized.
   */
  @Test
  public void aPathNamesTheFolderAndTheNameAndTheFormatTheExtension() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String[][] cases = {
        // typed name, format, library file
        {"hela.tsv", "parquet", "hela.parquet"},
        {"hela.parquet", "tsv", "hela.tsv"},
        {"hela.tsv", "tsv", "hela.tsv"},
        {"hela.parquet", "parquet", "hela.parquet"},
        {"hela", "tsv", "hela.tsv"},
        {"hela", "parquet", "hela.parquet"},
        {"hela.TSV", "parquet", "hela.parquet"},
        {"HeLa.Parquet", "tsv", "HeLa.tsv"},
        {"hela.v2", "tsv", "hela.v2.tsv"},
        {"hela.tsv.parquet", "tsv", "hela.tsv.tsv"},
        {"hela.parquet.footer", "parquet", "hela.parquet.footer.parquet"},
    };
    for (String[] c : cases) {
      final String typed = libs.resolve(c[0]).toString();
      final PredictedLibrary library = PredictedLibrary.forDiann(wd, "  " + typed + " ", c[1]);
      assertTrue(typed, library.isNamed());
      assertEquals(typed + " in " + c[1], libs.resolve(c[2]), library.library());
      assertEquals(typed, libs, library.folder());
      assertEquals(typed, libs, library.outputDir());
      assertFalse(typed, library.intoChunkFolder());
    }

    final String unnormalized = libs.resolve("sub").resolve("..").resolve("hela.tsv").toString();
    assertEquals(libs.resolve("hela.parquet"),
        PredictedLibrary.forDiann(wd, unnormalized, "parquet").library());
    assertNull("no extension, no library",
        PredictedLibrary.forDiann(wd, libs.resolve("hela.tsv").toString(), "speclib").library());
  }

  /**
   * FragCast for FragDIA writes the Parquet file; a prediction server for FragDIA writes its chunks
   * into the folder named after the library beside it, which FragDIA is given; a server for DIA-NN
   * writes one file. Neither the folder nor the name is ever the work directory's.
   */
  @Test
  public void aServersChunksForFragDiaGoIntoAFolderNamedAfterTheLibrary() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    for (String typed : List.of("hela.tsv", "hela.parquet", "hela", "HELA.PARQUET")) {
      final String path = libs.resolve(typed).toString();
      final String stem = typed.replaceAll("(?i)\\.(tsv|parquet)$", "");

      final PredictedLibrary local = PredictedLibrary.forFragDia(wd, path, true);
      assertEquals(typed, libs.resolve(stem + ".parquet"), local.library());
      assertEquals(typed, libs, local.outputDir());
      assertEquals(typed, stem, local.stem());

      final PredictedLibrary server = PredictedLibrary.forFragDia(wd, path, false);
      assertTrue(typed, server.intoChunkFolder());
      assertEquals(typed, libs.resolve(stem), server.library());
      assertEquals(typed, libs.resolve(stem), server.outputDir());
      assertEquals(typed, stem, server.stem());
      assertEquals(typed, libs, server.folder());

      final PredictedLibrary serverForDiann = PredictedLibrary.of(wd, path, "tsv", false, false);
      assertFalse(typed, serverForDiann.intoChunkFolder());
      assertEquals(typed, libs.resolve(stem + ".tsv"), serverForDiann.library());
      assertEquals(typed, libs, serverForDiann.outputDir());
    }
  }

  /**
   * This prediction's own files in its folder of chunks: the library, each numbered chunk and the
   * footer MSBooster stages beside either, in any case, and the name taken as it is, not as a
   * pattern. Nothing else that only starts with the name.
   */
  @Test
  public void ownFilesAreTheLibraryItsChunksAndTheirFooters() {
    final PredictedLibrary library = PredictedLibrary.forFragDia(Path.of("wd"),
        Path.of("libs").toAbsolutePath().resolve("hela.parquet").toString(), false);
    for (String own : List.of("hela.parquet", "hela0.parquet", "hela12.parquet", "HELA3.PARQUET",
        "hela.parquet.footer.parquet", "hela1.parquet.footer.parquet", "Hela2.Parquet.Footer.Parquet")) {
      assertTrue(own, library.isOwnFile(own));
    }
    for (String other : List.of("hela_old.parquet", "hela-1.parquet", "hela1a.parquet", "xhela.parquet",
        "other.parquet", "hela.tsv", "hela1.parquet.bak", "hela.parquet.footer.parquet.parquet",
        "hela.footer.parquet")) {
      assertFalse(other, library.isOwnFile(other));
    }

    final PredictedLibrary pattern = PredictedLibrary.forFragDia(Path.of("wd"),
        Path.of("libs").toAbsolutePath().resolve("a+b.parquet").toString(), false);
    assertTrue(pattern.isOwnFile("a+b1.parquet"));
    assertFalse(pattern.isOwnFile("aab1.parquet"));
  }

  /**
   * Before a server writes chunks into a folder the box names, only this prediction's own Parquet
   * files there are deleted, and the rest are another library's; into the folder FragPipe names
   * itself, with the box blank, every Parquet file, as before. Nothing is deleted from a folder that
   * does not exist yet, nor from a folder of the name when the library is one file.
   */
  @Test
  public void aNamedFolderOfChunksLosesOnlyItsOwnFiles() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String path = libs.resolve("hela.parquet").toString();
    final PredictedLibrary named = PredictedLibrary.forFragDia(wd, path, false);
    assertEquals(List.of(), named.filesToDelete());
    assertEquals(List.of(), named.foreignParquetFiles());

    final Path chunks = Files.createDirectories(libs.resolve("hela"));
    final List<String> own = List.of("hela.parquet", "hela0.parquet", "HELA1.parquet.footer.parquet");
    final List<String> foreign = List.of("other.parquet", "hela_old.PARQUET");
    for (String name : own) {
      Files.writeString(chunks.resolve(name), "");
    }
    for (String name : foreign) {
      Files.writeString(chunks.resolve(name), "");
    }
    Files.writeString(chunks.resolve("notes.txt"), "");
    Files.writeString(chunks.resolve("hela.tsv"), "");

    assertEquals(sorted(chunks, own), named.filesToDelete());
    assertEquals(sorted(chunks, foreign), named.foreignParquetFiles());
    assertEquals(List.of(), PredictedLibrary.forFragDia(wd, path, true).filesToDelete());
    assertEquals(List.of(), PredictedLibrary.forFragDia(wd, path, true).foreignParquetFiles());
    assertEquals(List.of(), PredictedLibrary.of(wd, path, "tsv", false, false).filesToDelete());

    final Path dir = Files.createDirectories(wd.resolve("fragpipe-predicted-speclib"));
    final List<String> stale = List.of("fragpipe-predicted-speclib3.parquet", "old.PARQUET");
    for (String name : stale) {
      Files.writeString(dir.resolve(name), "");
    }
    Files.writeString(dir.resolve("notes.txt"), "");
    assertEquals(sorted(dir, stale), PredictedLibrary.forFragDia(wd, "", false).filesToDelete());
  }

  /**
   * A folder in a named folder of chunks whose name is this prediction's own, as a partitioned
   * Parquet dataset's is, is never deleted with this prediction's files, nor taken for another
   * library's: it is listed for the run to refuse. FragCast and a server for DIA-NN, which write one
   * file beside the folder, list nothing in it. With the box blank, every Parquet entry in the
   * folder FragPipe names itself is deleted, a folder included, as before.
   */
  @Test
  public void aFolderOfAnOwnNameIsListedNotDeleted() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String path = libs.resolve("hela.parquet").toString();
    final Path chunks = Files.createDirectories(libs.resolve("hela"));
    final Path dataset = Files.createDirectories(chunks.resolve("hela0.parquet"));
    Files.writeString(dataset.resolve("part-0.parquet"), "");
    final Path footer = Files.createDirectories(chunks.resolve("hela2.parquet.footer.parquet"));
    Files.writeString(chunks.resolve("hela1.parquet"), "");

    final PredictedLibrary named = PredictedLibrary.forFragDia(wd, path, false);
    assertEquals(List.of(chunks.resolve("hela1.parquet")), named.filesToDelete());
    assertEquals(List.of(dataset, footer), named.ownFolders());
    assertEquals(List.of(), named.foreignParquetFiles());
    assertEquals(List.of(), PredictedLibrary.forFragDia(wd, path, true).ownFolders());
    assertEquals(List.of(), PredictedLibrary.forFragDia(wd, path, true).filesToDelete());
    assertEquals(List.of(), PredictedLibrary.of(wd, path, "tsv", false, false).ownFolders());

    final Path dir = Files.createDirectories(wd.resolve("fragpipe-predicted-speclib"));
    final Path blankDataset = Files.createDirectories(dir.resolve("fragpipe-predicted-speclib0.parquet"));
    Files.writeString(blankDataset.resolve("part-0.parquet"), "");
    final PredictedLibrary blank = PredictedLibrary.forFragDia(wd, "", false);
    assertEquals(List.of(blankDataset), blank.filesToDelete());
    assertEquals(List.of(), blank.ownFolders());
  }

  /**
   * The file deleted before predicting that a library named in an engine's own box names, as the
   * paths of {@link PredictedLibrary#isSameLibrary} compare: the library of one file of the name
   * beside this one, in either format, and on a prediction server for FragDIA one of this
   * prediction's own chunks. Not the library the prediction writes, which the predictor writes
   * again, a file it does not delete, nor anything with the box blank, which deletes as it always
   * did.
   */
  @Test
  public void anEnginesLibraryThePredictionDeletesIsFound() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String path = libs.resolve("hela.parquet").toString();
    final Path parquet = Files.writeString(libs.resolve("hela.parquet"), "an earlier library");
    final Path tsv = Files.writeString(libs.resolve("hela.tsv"), "an earlier library");
    final Path other = Files.writeString(libs.resolve("other.parquet"), "");
    final Path chunks = Files.createDirectories(libs.resolve("hela"));
    final Path chunk = Files.writeString(chunks.resolve("hela0.parquet"), "");
    final Path foreign = Files.writeString(chunks.resolve("other.parquet"), "");

    final PredictedLibrary server = PredictedLibrary.forFragDia(wd, path, false);
    assertEquals(parquet, server.deletedBeforePredicting(parquet.toString()));
    assertEquals(tsv, server.deletedBeforePredicting(
        "  " + libs.resolve("sub").resolve("..").resolve("hela.tsv") + " "));
    assertEquals(chunk, server.deletedBeforePredicting(chunk.toString()));
    assertNull("the library itself", server.deletedBeforePredicting(chunks.toString()));
    for (Path kept : List.of(other, foreign)) {
      assertNull(kept.toString(), server.deletedBeforePredicting(kept.toString()));
    }
    for (String none : Arrays.asList(null, "", "   ", "lib\u0000.parquet")) {
      assertNull(String.valueOf(none), server.deletedBeforePredicting(none));
    }
    assertEquals(Path.of("A").equals(Path.of("a")) ? tsv : null,
        server.deletedBeforePredicting(libs.resolve("HELA.tsv").toString()));

    final PredictedLibrary local = PredictedLibrary.forFragDia(wd, path, true);
    assertNull("the library itself", local.deletedBeforePredicting(parquet.toString()));
    assertEquals(tsv, local.deletedBeforePredicting(tsv.toString()));
    assertNull("FragCast leaves a server's chunks", local.deletedBeforePredicting(chunk.toString()));

    final PredictedLibrary diann = PredictedLibrary.forDiann(wd, path, "tsv");
    assertEquals(parquet, diann.deletedBeforePredicting(parquet.toString()));
    assertNull("the library itself", diann.deletedBeforePredicting(tsv.toString()));

    final Path dir = Files.createDirectories(wd.resolve("fragpipe-predicted-speclib"));
    final Path blankChunk = Files.writeString(dir.resolve("fragpipe-predicted-speclib0.parquet"), "");
    final PredictedLibrary blank = PredictedLibrary.forFragDia(wd, "", false);
    assertEquals(List.of(blankChunk), blank.filesToDelete());
    assertNull(blank.deletedBeforePredicting(blankChunk.toString()));
  }

  /**
   * A library named in an engine's own box that reaches a file deleted before predicting by
   * another path, as a link or a Windows junction to its folder does, is that file too, in any case
   * where the file system ignores case; the library this prediction writes, reached so once it is
   * written, is not, nor a file the prediction does not delete, nor one not there. Skipped where no
   * link can be made.
   */
  @Test
  public void anEnginesLibraryThePredictionDeletesIsFoundByAnotherPathThatReachesIt() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String path = libs.resolve("hela.parquet").toString();
    final Path parquet = Files.writeString(libs.resolve("hela.parquet"), "an earlier library");
    final Path tsv = Files.writeString(libs.resolve("hela.tsv"), "an earlier library");
    Files.writeString(libs.resolve("other.parquet"), "");
    final Path chunk = Files.writeString(Files.createDirectories(libs.resolve("hela")).resolve("hela0.parquet"), "");
    Files.writeString(libs.resolve("hela").resolve("other.parquet"), "");
    final List<Path> made = new ArrayList<>();
    try {
      final Path toLibs = CmdTransferLearningTest.link(tmp.newFolder("links").toPath().toAbsolutePath()
          .normalize().resolve("to-libs"), libs, made);
      final PredictedLibrary local = PredictedLibrary.forFragDia(wd, path, true);
      assertEquals(tsv, local.deletedBeforePredicting(toLibs.resolve("hela.tsv").toString()));
      assertNull("the library itself", local.deletedBeforePredicting(toLibs.resolve("hela.parquet").toString()));
      assertEquals(ignoresCase(libs) ? tsv : null,
          local.deletedBeforePredicting(toLibs.resolve("HELA.tsv").toString()));

      final PredictedLibrary server = PredictedLibrary.forFragDia(wd, path, false);
      assertEquals(parquet, server.deletedBeforePredicting(toLibs.resolve("hela.parquet").toString()));
      assertEquals(tsv, server.deletedBeforePredicting(toLibs.resolve("hela.tsv").toString()));
      assertEquals(chunk, server.deletedBeforePredicting(toLibs.resolve("hela").resolve("hela0.parquet").toString()));
      assertNull("the library itself", server.deletedBeforePredicting(toLibs.resolve("hela").toString()));

      final PredictedLibrary diann = PredictedLibrary.forDiann(wd, path, "tsv");
      assertEquals(parquet, diann.deletedBeforePredicting(toLibs.resolve("hela.parquet").toString()));
      assertNull("the library itself", diann.deletedBeforePredicting(toLibs.resolve("hela.tsv").toString()));

      for (PredictedLibrary library : everyMode(wd, path)) {
        for (Path kept : List.of(toLibs.resolve("other.parquet"), toLibs.resolve("hela").resolve("other.parquet"),
            toLibs.resolve("missing.tsv"))) {
          assertNull(label(library) + ", " + kept, library.deletedBeforePredicting(kept.toString()));
        }
      }
    } finally {
      for (Path link : made) {
        Files.deleteIfExists(link);
      }
    }
  }

  /**
   * A library named in an engine's own box that reaches a file deleted before predicting by a UNC
   * path, whose real path Java keeps as it is, as it keeps a mapped or a subst drive's, is that file
   * too, by what the file system says it is, in any case: here through the drive's administrative
   * share on this computer. The library this prediction writes, reached so once it is written, is
   * not, nor a file the prediction does not delete, nor one not there. Skipped elsewhere than on
   * Windows, and where the share cannot be reached.
   */
  @Test
  public void anEnginesLibraryThePredictionDeletesIsFoundByAUncPathThatReachesIt() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String path = libs.resolve("hela.parquet").toString();
    final Path parquet = Files.writeString(libs.resolve("hela.parquet"), "an earlier library");
    final Path tsv = Files.writeString(libs.resolve("hela.tsv"), "an earlier library");
    Files.writeString(libs.resolve("other.parquet"), "");
    final Path chunk = Files.writeString(Files.createDirectories(libs.resolve("hela")).resolve("hela0.parquet"), "");
    Files.writeString(libs.resolve("hela").resolve("other.parquet"), "");
    final Path toLibs = CmdTransferLearningTest.unc(libs);

    final PredictedLibrary local = PredictedLibrary.forFragDia(wd, path, true);
    assertEquals(tsv, local.deletedBeforePredicting(toLibs.resolve("hela.tsv").toString()));
    assertEquals(tsv, local.deletedBeforePredicting(toLibs.resolve("HELA.tsv").toString()));
    assertNull("the library itself", local.deletedBeforePredicting(toLibs.resolve("hela.parquet").toString()));

    final PredictedLibrary server = PredictedLibrary.forFragDia(wd, path, false);
    assertEquals(parquet, server.deletedBeforePredicting(toLibs.resolve("hela.parquet").toString()));
    assertEquals(tsv, server.deletedBeforePredicting(toLibs.resolve("hela.tsv").toString()));
    assertEquals(chunk, server.deletedBeforePredicting(toLibs.resolve("hela").resolve("hela0.parquet").toString()));
    assertNull("the library itself", server.deletedBeforePredicting(toLibs.resolve("hela").toString()));

    final PredictedLibrary diann = PredictedLibrary.forDiann(wd, path, "tsv");
    assertEquals(parquet, diann.deletedBeforePredicting(toLibs.resolve("hela.parquet").toString()));
    assertNull("the library itself", diann.deletedBeforePredicting(toLibs.resolve("hela.tsv").toString()));

    for (PredictedLibrary library : everyMode(wd, path)) {
      for (Path kept : List.of(toLibs.resolve("other.parquet"), toLibs.resolve("hela").resolve("other.parquet"),
          toLibs.resolve("missing.tsv"))) {
        assertNull(label(library) + ", " + kept, library.deletedBeforePredicting(kept.toString()));
      }
    }
  }

  /**
   * Two paths are the same file or folder, made yet or not, by what the file system says they are,
   * when the deepest folder of the first that exists and the folder of the second as many names up
   * are the same folder, and the names below them are the same, in any case on Windows: a UNC path
   * and the path it reaches, here through the drive's administrative share on this computer, and
   * the same path twice, there or not. Other names below, the same names below another folder, or a
   * folder above, are not. Skipped elsewhere than on Windows, and where the share cannot be reached.
   */
  @Test
  public void aUncPathIsTheFolderItReachesByWhatTheFileSystemSays() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath().toAbsolutePath().normalize();
    final Path other = tmp.newFolder("other").toPath().toAbsolutePath().normalize();
    final Path exp = Files.createDirectories(wd.resolve("exp1"));
    final Path unc = CmdTransferLearningTest.unc(wd);
    final PredictedLibrary.SameFiles sameFiles = new PredictedLibrary.SameFiles();
    assertTrue(sameFiles.areSame(unc, wd));
    assertTrue(sameFiles.areSame(unc.resolve("exp1"), exp));
    assertTrue(sameFiles.areSame(unc.resolve("EXP1"), exp));
    assertTrue("made yet or not", sameFiles.areSame(unc.resolve("exp1").resolve("dia-quant-output"),
        exp.resolve("dia-quant-output")));
    assertTrue(sameFiles.areSame(unc.resolve("exp2").resolve("MSBooster"), wd.resolve("exp2").resolve("MSBooster")));
    final Path nowhere = Path.of("\\\\localhost\\" + wd.toString().charAt(0) + "$").resolve("no-such-folder-here")
        .resolve("a");
    assertTrue("the same path", sameFiles.areSame(nowhere, nowhere));

    assertFalse(sameFiles.areSame(unc.resolve("exp2"), wd.resolve("exp1")));
    assertFalse(sameFiles.areSame(unc.resolve("exp2"), other.resolve("exp2")));
    assertFalse(sameFiles.areSame(unc.resolve("exp1"), wd));
    assertFalse(sameFiles.areSame(unc, exp));
    assertFalse(sameFiles.areSame(unc.resolve("exp2"), wd.resolve("exp1").resolve("exp2")));
    assertFalse(sameFiles.areSame(unc, other));
    assertFalse(sameFiles.areSame(nowhere, wd.resolve("a")));
  }

  /**
   * The library as each backend writes it, in each format, for each engine, from the same path in
   * the box: FragCast for FragDIA, a server's chunks for FragDIA, FragCast and a server in TSV and
   * in Parquet, as for DIA-NN or for no DIA engine.
   */
  private static List<PredictedLibrary> everyMode(Path wd, String outputPath) {
    return List.of(PredictedLibrary.forFragDia(wd, outputPath, true),
        PredictedLibrary.forFragDia(wd, outputPath, false),
        PredictedLibrary.of(wd, outputPath, "tsv", true, false),
        PredictedLibrary.of(wd, outputPath, "parquet", true, false),
        PredictedLibrary.of(wd, outputPath, "tsv", false, false),
        PredictedLibrary.of(wd, outputPath, "parquet", false, false));
  }

  /** How a test names a library of {@link #everyMode}. */
  private static String label(PredictedLibrary library) {
    return library.library() + (library.intoChunkFolder() ? " (chunks)" : "");
  }

  /**
   * With a name in the box, the library of one file the name would be in its folder,
   * {@code <name>.parquet} and {@code <name>.tsv}, which a reader looking for the library by its
   * name there would take for this one, is deleted before predicting, whichever backend predicts,
   * in whichever format, for whichever engine, and with a folder of chunks also this prediction's
   * own chunks: the files only, as a folder of either name is listed for the run to refuse. Nothing
   * else in the folder is, and with the box blank nothing beside the library, as before.
   */
  @Test
  public void aNamedLibraryLosesTheLibraryOfItsNameInEveryMode() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String path = libs.resolve("hela.tsv").toString();
    final List<String> beside = List.of("hela.parquet", "hela.tsv");
    for (String name : beside) {
      Files.writeString(libs.resolve(name), "an earlier library");
    }
    for (String name : List.of("hela_old.tsv", "hela.tsv.bak", "hela.txt", "hela0.parquet", "xhela.parquet",
        "other.parquet")) {
      Files.writeString(libs.resolve(name), "");
    }
    for (PredictedLibrary library : everyMode(wd, path)) {
      assertEquals(label(library), sorted(libs, beside), library.siblingLibraries());
      assertEquals(label(library), sorted(libs, beside), sorted(library.filesToDelete()));
    }

    final Path chunks = Files.createDirectories(libs.resolve("hela"));
    Files.writeString(chunks.resolve("hela0.parquet"), "");
    final List<Path> expected = new ArrayList<>(sorted(libs, beside));
    expected.add(chunks.resolve("hela0.parquet"));
    assertEquals(sorted(expected), sorted(PredictedLibrary.forFragDia(wd, path, false).filesToDelete()));
    assertEquals("FragCast writes one file", sorted(libs, beside),
        sorted(PredictedLibrary.forFragDia(wd, path, true).filesToDelete()));

    // a folder of either name is listed, not deleted
    final Path other = tmp.newFolder("other").toPath().toAbsolutePath().normalize();
    final Path folder = Files.createDirectories(other.resolve("hela.tsv"));
    Files.writeString(other.resolve("hela.parquet"), "");
    for (PredictedLibrary library : everyMode(wd, other.resolve("hela").toString())) {
      assertEquals(label(library), List.of(other.resolve("hela.parquet"), folder), library.siblingLibraries());
      assertEquals(label(library), List.of(other.resolve("hela.parquet")), library.filesToDelete());
    }

    // with the box blank, the Parquet files in the folder of chunks alone, as before
    final Path dir = Files.createDirectories(wd.resolve("fragpipe-predicted-speclib"));
    Files.writeString(dir.resolve("fragpipe-predicted-speclib0.parquet"), "");
    Files.writeString(wd.resolve("fragpipe-predicted-speclib.parquet"), "");
    Files.writeString(wd.resolve("fragpipe-predicted-speclib.tsv"), "");
    for (PredictedLibrary blank : everyMode(wd, "  ")) {
      assertEquals(label(blank), blank.intoChunkFolder()
          ? List.of(dir.resolve("fragpipe-predicted-speclib0.parquet")) : List.of(), blank.filesToDelete());
      assertEquals(label(blank), List.of(), blank.siblingLibraries());
    }
  }

  /**
   * The library of one file of the name is looked up, and listed, by its exact name, and the file
   * system decides whether a name in another case is the same, as it does for the predictor and
   * FragViz:
   * where it ignores case, as Windows and macOS do, {@code HELA.tsv} is the library
   * {@code hela.tsv}, deleted, and a folder {@code HeLa.parquet} is the name {@code hela.parquet},
   * listed for the run to refuse; where it does not, as Linux does, both are other entries, left
   * alone. The name as it is on disk is found on either.
   */
  @Test
  public void theLibraryOfItsNameIsWhatTheFileSystemFindsByThatName() throws Exception {
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final boolean ignoresCase = ignoresCase(libs);
    Files.writeString(libs.resolve("HELA.tsv"), "another library, or this one's");
    Files.createDirectories(libs.resolve("HeLa.parquet"));
    for (String typed : List.of("hela.tsv", "hela", "Hela.PARQUET")) {
      final String stem = PredictedLibrary.stemOf(typed);
      for (PredictedLibrary library : everyMode(wd, libs.resolve(typed).toString())) {
        final String label = typed + ", " + label(library);
        assertEquals(label, ignoresCase ? names(libs, stem + ".parquet", stem + ".tsv") : List.of(),
            names(library.siblingLibraries()));
        assertEquals(label, ignoresCase ? names(libs, stem + ".tsv") : List.of(), names(library.filesToDelete()));
      }
    }
    for (PredictedLibrary library : everyMode(wd, libs.resolve("HELA").toString())) {
      final String label = "HELA, " + label(library);
      assertEquals(label, ignoresCase ? names(libs, "HELA.parquet", "HELA.tsv") : names(libs, "HELA.tsv"),
          names(library.siblingLibraries()));
      assertEquals(label, names(libs, "HELA.tsv"), names(library.filesToDelete()));
    }
  }

  /** {@code paths} as text, which tells cases apart on every file system, as Path does not on Windows. */
  private static List<String> names(List<Path> paths) {
    return paths.stream().map(Path::toString).collect(Collectors.toList());
  }

  /** The paths of {@code names} in {@code dir}, as text. */
  private static List<String> names(Path dir, String... names) {
    return Arrays.stream(names).map(n -> dir.resolve(n).toString()).collect(Collectors.toList());
  }

  /**
   * Whether the file system ignores case in {@code dir}: whether a file made there is found by its
   * name in capitals.
   */
  static boolean ignoresCase(Path dir) throws IOException {
    final Path probe = Files.createTempFile(dir, "case", ".probe");
    try {
      return Files.exists(probe.resolveSibling(probe.getFileName().toString().toUpperCase(Locale.ROOT)));
    } finally {
      Files.delete(probe);
    }
  }

  private static List<Path> sorted(Path dir, List<String> names) {
    return names.stream().map(dir::resolve).sorted().collect(Collectors.toList());
  }

  private static List<Path> sorted(List<Path> paths) {
    return paths.stream().sorted().collect(Collectors.toList());
  }

  /**
   * The prediction step hands the predictor the digestion rule and the FASTA, as FragSpecLib is
   * handed them, and then the mark, which FragSpecLib's metadata does not carry.
   */
  @Test
  public void onlyThePredictionsMetadataCarriesTheMark() {
    final LibraryMeta meta = LibraryMeta.of(new MsfraggerParams(), "db.fasta");
    assertFalse(meta.pairs().containsKey(PredictedLibrary.FOOTER_KEY));
    final LibraryMeta predicted = meta.and(PredictedLibrary.FOOTER);
    assertEquals("predicted", predicted.pairs().get("fragpipe.library"));
    assertEquals(PredictedLibrary.FOOTER_KEY,
        predicted.pairs().keySet().stream().reduce((a, b) -> b).orElse(null));
    assertTrue(predicted.text().endsWith("\nfragpipe.library = predicted\n"));
  }

  /**
   * A library named in an engine's box is the library this run predicts when it names the same
   * path, written or not: trimmed, normalized, and in any case where the file system ignores case.
   * No library, or no name, or text that is no path here, is not.
   */
  @Test
  public void aNamedLibraryIsThisRunsLibraryByItsPath() {
    final Path libs = Path.of("libs").toAbsolutePath().normalize();
    final Path library = libs.resolve("hela.parquet");
    assertTrue(PredictedLibrary.isSameLibrary(library, "  " + library + "  "));
    assertTrue(PredictedLibrary.isSameLibrary(library, libs.resolve("sub").resolve("..").resolve("hela.parquet").toString()));
    assertEquals(Path.of("A").equals(Path.of("a")),
        PredictedLibrary.isSameLibrary(library, libs.resolve("HELA.parquet").toString()));
    assertFalse(PredictedLibrary.isSameLibrary(library, libs.resolve("hela.tsv").toString()));
    assertFalse(PredictedLibrary.isSameLibrary(null, library.toString()));
    for (String none : Arrays.asList(null, "", "   ", "lib\u0000.parquet")) {
      assertFalse(String.valueOf(none), PredictedLibrary.isSameLibrary(library, none));
    }
  }

  /**
   * On Windows, a library named in an engine's box on a drive that is not there, with no folder to
   * start from, as {@code Q:} or {@code Q:lib.parquet} is, which Java cannot make absolute, is
   * neither this run's library nor a file deleted before predicting, whichever
   * backend predicts, in whichever format, for whichever engine, so that the engine refuses it as a
   * library that is not there, as before. Skipped elsewhere, and where every drive letter is taken.
   */
  @Test
  public void aLibraryOnADriveThatIsNotThereIsNoneOfThem() throws Exception {
    final String missing = onAMissingDrive("lib.parquet");
    final Path wd = tmp.newFolder("wd").toPath();
    final Path libs = tmp.newFolder("libs").toPath().toAbsolutePath().normalize();
    final String path = libs.resolve("hela.parquet").toString();
    Files.writeString(libs.resolve("hela.parquet"), "an earlier library");
    Files.writeString(libs.resolve("hela.tsv"), "an earlier library");
    Files.writeString(Files.createDirectories(libs.resolve("hela")).resolve("hela0.parquet"), "");
    for (String text : List.of(missing.substring(0, 2), missing, " " + missing + " ")) {
      for (PredictedLibrary library : everyMode(wd, path)) {
        assertFalse(label(library) + ", " + text, PredictedLibrary.isSameLibrary(library.library(), text));
        assertNull(label(library) + ", " + text, library.deletedBeforePredicting(text));
      }
    }
  }

  /**
   * {@code rest} after a drive this computer does not have, as {@code Q:lib.parquet}: a path
   * relative to that drive's folder, which Java cannot make absolute, throwing an {@link IOError}.
   * The test is skipped elsewhere than on Windows, and where every drive letter is taken.
   */
  public static String onAMissingDrive(String rest) {
    Assume.assumeTrue("drive letters are Windows'", OsUtils.isWindows());
    for (char drive = 'Z'; drive >= 'D'; drive--) {
      final String text = drive + ":" + rest;
      try {
        Path.of(text).toAbsolutePath();
      } catch (IOError e) {
        return text;
      }
    }
    Assume.assumeTrue("every drive letter is taken", false);
    return null;
  }
}
