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

import java.io.IOError;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * Where the Predicted Library step writes the library it predicts, which is the library FragDIA or
 * DIA-NN is then given. It is worked out here alone, from the Predicted Library panel's "Save
 * library as (optional)", which {@link CmdTransferLearning}, {@link CmdFragDia} and
 * {@link CmdDiann} are each handed, so that the predictor writes the library where the engine
 * looks for it.
 *
 * <p>With the box blank, the library goes where it always went: it is named
 * {@value CmdTransferLearning#SPECLIB_BASENAME} and written into the work directory, the run's root
 * directory, never a group's, as one prediction serves every group. With a path in the box, the
 * folder is the path's parent, and the stem is its file name less one trailing {@code .parquet} or
 * {@code .tsv}, in any case. The extension is never the box's: it is the extension of the format
 * the library is written in ({@link CmdTransferLearning#speclibExtension}), which
 * {@link CmdTransferLearning#predictedLibraryFormat} decides as before, as FragDIA reads the
 * digestion rule from a Parquet library's footer and DIA-NN cannot read a server's chunks. So
 * {@code D:\libs\hela.tsv} is written as {@code D:\libs\hela.parquet} when FragDIA quantifies.
 *
 * <p>On a prediction server, when FragDIA quantifies, the library is a folder,
 * {@code <folder>/<stem>}, which the server predictor fills with one Parquet file per chunk of the
 * peptides, and FragDIA reads every Parquet file directly in a folder as one library
 * ({@link #intoChunkFolder}). Before predicting, the Parquet files an earlier prediction left there
 * are deleted ({@link #filesToDelete}).
 *
 * <p>With a path in the box, {@code <folder>/<stem>.parquet} and {@code <folder>/<stem>.tsv}, an
 * earlier library of the name, are deleted before predicting, whichever backend predicts, in
 * whichever format, for whichever engine, and the run is refused when either is a folder
 * ({@link #siblingLibraries}), or when DIA-NN's own library box names a file deleted before
 * predicting that is not this library, by its path or by another that reaches it
 * ({@link #deletedBeforePredicting}). With the box blank, the work directory is left as it always
 * was.
 *
 * <p>Only the library moves. The library metadata ({@value CmdTransferLearning#META}), the peptide
 * list, MSBooster's parameter file and the model all stay in the work directory, where the
 * predictor is started.
 *
 * <p>The prediction step also marks the library as predicted, with {@link #FOOTER} in the footer of
 * every Parquet file the predictor writes, so that whoever reads the library later can tell it from
 * an empirical one whatever it is called. FragPipe itself does not read the mark.
 */
public final class PredictedLibrary {

  /** The footer key that marks a Parquet library as predicted by FragPipe ({@link #FOOTER}). */
  public static final String FOOTER_KEY = "fragpipe.library";
  /** The value of {@link #FOOTER_KEY} in a predicted library. */
  public static final String FOOTER_VALUE = "predicted";
  /**
   * The pair the prediction step adds to the library metadata it hands the predictor
   * ({@link LibraryMeta#and}), and only there: not in {@link LibraryMeta#of}, which FragSpecLib's
   * empirical library records too. MSBooster and FragCast copy each pair into the footer of every
   * Parquet file they write, a prediction server's chunks and a merged file included, without
   * knowing any key, and FragDIA reads none but the digestion rule's. A TSV library has no footer,
   * so it carries none.
   */
  public static final Map<String, String> FOOTER = Map.of(FOOTER_KEY, FOOTER_VALUE);

  /** One trailing library extension, which the stem leaves out; the format decides the extension. */
  private static final Pattern LIBRARY_EXTENSION = Pattern.compile("\\.(parquet|tsv)$",
      Pattern.CASE_INSENSITIVE);

  private final Path folder;
  private final String stem;
  private final String extension;
  private final boolean intoChunkFolder;
  private final boolean named;

  private PredictedLibrary(Path folder, String stem, String extension, boolean intoChunkFolder,
      boolean named) {
    this.folder = folder;
    this.stem = stem;
    this.extension = extension;
    this.intoChunkFolder = intoChunkFolder;
    this.named = named;
  }

  /**
   * The library the prediction step writes.
   *
   * @param wd the work directory
   * @param outputPath the Predicted Library panel's "Save library as (optional)": null or blank for
   *     the work directory; otherwise a path, trimmed here, which the run refuses unless it is
   *     absolute ({@link CmdTransferLearning#outputPathRefusal}) before any command takes it
   * @param outputFormat the format the library is written in
   *     ({@link CmdTransferLearning#predictedLibraryFormat}); one with no library extension leaves
   *     {@link #library} null
   * @param isLocal FragCast predicts on this computer, not a prediction server
   * @param isFragDiaQuant FragDIA quantifies, so a prediction server writes a folder of chunks
   * @throws java.nio.file.InvalidPathException if the box holds text that is no path here, which
   *     the run refuses first
   */
  public static PredictedLibrary of(Path wd, String outputPath, String outputFormat,
      boolean isLocal, boolean isFragDiaQuant) {
    final String extension = CmdTransferLearning.speclibExtension(outputFormat);
    final boolean intoChunkFolder = CmdTransferLearning.predictsIntoFolder(isLocal, isFragDiaQuant);
    if (outputPath == null || outputPath.trim().isEmpty()) {
      return new PredictedLibrary(wd.toAbsolutePath().normalize(),
          CmdTransferLearning.SPECLIB_BASENAME, extension, intoChunkFolder, false);
    }
    final Path path = Paths.get(outputPath.trim()).toAbsolutePath().normalize();
    final Path fileName = path.getFileName();
    return new PredictedLibrary(path.getParent() == null ? path : path.getParent(),
        stemOf(fileName == null ? "" : fileName.toString()), extension, intoChunkFolder, true);
  }

  /**
   * The library FragDIA is given: Parquet, the format the library is written in whenever FragDIA
   * quantifies, and from a prediction server the folder of its chunks.
   *
   * @param outputPath as for {@link #of}
   * @param isLocal FragCast predicts on this computer, not a prediction server
   */
  public static PredictedLibrary forFragDia(Path wd, String outputPath, boolean isLocal) {
    return of(wd, outputPath, CmdTransferLearning.FORMAT_PARQUET, isLocal, true);
  }

  /**
   * The library DIA-NN is given: one file in {@code outputFormat}, whichever backend predicts it,
   * as DIA-NN cannot read a folder of chunks.
   *
   * @param outputPath as for {@link #of}
   */
  public static PredictedLibrary forDiann(Path wd, String outputPath, String outputFormat) {
    return of(wd, outputPath, outputFormat, true, false);
  }

  /** {@code fileName} less one trailing {@code .parquet} or {@code .tsv}, in any case. */
  static String stemOf(String fileName) {
    return LIBRARY_EXTENSION.matcher(fileName).replaceFirst("");
  }

  /** Whether the panel's box names the library; when it does not, it is in the work directory. */
  boolean isNamed() {
    return named;
  }

  /** The folder the library goes into: the work directory, or the parent of the path in the box. */
  public Path folder() {
    return folder;
  }

  /**
   * The name of the library less its extension, which is the predictor's {@code --basename}: the
   * predictor adds the extension, and numbers a server's chunks after it.
   */
  public String stem() {
    return stem;
  }

  /**
   * Whether the library is a folder of a prediction server's Parquet chunks: on a prediction server
   * when FragDIA quantifies ({@link CmdTransferLearning#predictsIntoFolder}).
   */
  public boolean intoChunkFolder() {
    return intoChunkFolder;
  }

  /**
   * The predictor's {@code --output-dir}: the {@link #folder}, or for a folder of chunks the folder
   * {@code <stem>} in it, which the predictor makes.
   */
  public Path outputDir() {
    return intoChunkFolder ? folder.resolve(stem) : folder;
  }

  /**
   * The library as FragDIA or DIA-NN is given it: the folder of chunks ({@link #intoChunkFolder}),
   * or the file {@code <folder>/<stem><extension>}; null when the format writes no library an engine
   * reads.
   */
  public Path library() {
    if (intoChunkFolder) {
      return outputDir();
    }
    return extension == null ? null : folder.resolve(stem + extension);
  }

  /**
   * Whether {@code fileName} is one of the files this prediction writes into its folder of chunks:
   * {@code <stem>.parquet}, a chunk {@code <stem><i>.parquet}, or either's footer, which MSBooster
   * stages beside it as {@code <...>.parquet.footer.parquet} and leaves when it cannot put it in
   * the file's place. Matched in any case, as Windows matches names.
   */
  public boolean isOwnFile(String fileName) {
    return Pattern.compile(Pattern.quote(stem) + "\\d*\\.parquet(\\.footer\\.parquet)?",
        Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE).matcher(fileName).matches();
  }

  /**
   * The files to delete before the predictor runs. With the box blank, as before: none for a
   * library of one file, which the predictor writes over itself, and for a folder of chunks every
   * Parquet entry directly in {@code <wd>/}{@value CmdTransferLearning#SPECLIB_BASENAME}, a folder
   * FragPipe names itself, which FragDIA would otherwise search as part of the library, as there
   * may be more of an earlier prediction's chunks than this one writes, and in which the run
   * refuses to save a library the box names, as a later run with the box blank would delete it
   * ({@link CmdTransferLearning#outputPathRefusal}). With a path in the box, the regular files
   * among {@link #siblingLibraries}, whichever backend predicts, in whichever format, and for a
   * folder of chunks only this prediction's own Parquet files in it ({@link #isOwnFile}), as the
   * run is refused when the folder holds any other ({@link #foreignParquetFiles}), and the regular
   * files among them alone, as the run is refused for a folder of such a name
   * ({@link #ownFolders}). Empty when none of these exists yet.
   *
   * @throws IOException if the folder of chunks cannot be listed
   */
  public List<Path> filesToDelete() throws IOException {
    if (!named) {
      return intoChunkFolder ? parquetFilesIn(outputDir()) : Collections.emptyList();
    }
    final List<Path> files = new ArrayList<>();
    if (intoChunkFolder) {
      parquetFilesIn(outputDir()).stream()
          .filter(f -> isOwnFile(f.getFileName().toString()) && Files.isRegularFile(f))
          .forEach(files::add);
    }
    for (Path sibling : siblingLibraries()) {
      if (Files.isRegularFile(sibling)) {
        files.add(sibling);
      }
    }
    return files;
  }

  /**
   * The entries in the {@link #folder} the box names that are the library the name would be as one
   * file, {@code <stem>.parquet} and {@code <stem>.tsv}, those of the two that exist. Each is looked
   * up by that exact name, and the file system decides whether a name in another case is the same,
   * as it does for the predictor, which writes the library under that name, and for FragViz, which
   * looks in that folder for {@code <stem>.tsv}, then {@code <stem>.parquet}, then the folder
   * {@code <stem>}: Windows and macOS find {@code HeLa.tsv} by {@code hela.tsv}, and Linux does not.
   * Whichever backend predicts, in whichever format, either is an earlier library of the name,
   * which a reader looking for the library by its name would take for this one, and which the
   * predictor does not always delete: a prediction server writing Parquet deletes
   * {@code <stem>.parquet} alone, and neither from beside a folder of chunks. So the regular files
   * among them are deleted before predicting ({@link #filesToDelete}), and the run is refused for a
   * folder among them, which FragPipe does not delete and the predictor cannot write over
   * ({@link CmdTransferLearning#outputPathRefusal}). Empty with the box blank, which leaves the
   * work directory as it always did.
   */
  public List<Path> siblingLibraries() {
    if (!named) {
      return Collections.emptyList();
    }
    final List<Path> found = new ArrayList<>();
    for (String extension : List.of(".parquet", ".tsv")) {
      final Path entry = folder.resolve(stem + extension);
      if (Files.exists(entry)) {
        found.add(entry);
      }
    }
    return found;
  }

  /**
   * The Parquet entries in the folder of chunks that are not this prediction's own
   * ({@link #isOwnFile}), which FragDIA would search as part of the library; empty when the library
   * is not a folder of chunks, or the folder does not exist yet.
   *
   * @throws IOException if the folder cannot be listed
   */
  public List<Path> foreignParquetFiles() throws IOException {
    if (!intoChunkFolder) {
      return Collections.emptyList();
    }
    return parquetFilesIn(outputDir()).stream().filter(f -> !isOwnFile(f.getFileName().toString()))
        .collect(Collectors.toList());
  }

  /**
   * The folders in the folder of chunks the box names whose names are this prediction's own
   * ({@link #isOwnFile}), as a partitioned Parquet dataset's is, which FragDIA would search as part
   * of the library. FragPipe deletes the files of an earlier prediction there, but never a folder,
   * so the run is refused for one ({@link CmdTransferLearning#outputPathRefusal}). Empty with the
   * box blank, whose folder FragPipe names itself and empties of every Parquet entry, as before;
   * when the library is not a folder of chunks; or when the folder does not exist yet.
   *
   * @throws IOException if the folder cannot be listed
   */
  public List<Path> ownFolders() throws IOException {
    if (!named || !intoChunkFolder) {
      return Collections.emptyList();
    }
    return parquetFilesIn(outputDir()).stream()
        .filter(f -> isOwnFile(f.getFileName().toString()) && Files.isDirectory(f))
        .collect(Collectors.toList());
  }

  /**
   * The file among {@link #filesToDelete} that {@code libraryPath}, a library named in an engine's
   * own panel, names: an earlier library of the name beside this one, or one of this prediction's
   * own files in its folder of chunks, which is gone by the time the engine runs, whether it reads
   * the panel's library or not. Named by the same path, as {@link #isSameLibrary} compares, or, when
   * the panel's library exists, by another path that reaches the same file, as every file deleted
   * exists: through a link or a Windows junction, compared by real path ({@link #realPath}), or as a
   * UNC path, a mapped drive or a subst drive, which keep their real paths, by what the file system
   * says the file is ({@link SameFiles}). Null when it names none of them; when it names this
   * library, by its path, written yet or not, or by another path once it is written, as the
   * predictor writes it again before the engine reads it; and with the box blank, which deletes as
   * it always did.
   *
   * @param libraryPath a library path as typed; null or blank names none
   * @throws IOException if the folder of chunks cannot be listed
   */
  public Path deletedBeforePredicting(String libraryPath) throws IOException {
    if (!named || isSameLibrary(library(), libraryPath)) {
      return null;
    }
    final Path existing = existing(libraryPath);
    final Path real = existing == null ? null : realPath(existing);
    if (real != null && library() != null && real.equals(realPath(library()))) {
      return null;
    }
    final List<Path> files = filesToDelete();
    for (Path file : files) {
      if (isSameLibrary(file, libraryPath) || (real != null && real.equals(realPath(file)))) {
        return file;
      }
    }
    // By what the file system says the file is, as a UNC path, a mapped drive or a subst drive
    // reaches it, asked only when neither the path nor the real path tells. This library is passed
    // over rather than let through, so that a file system that answers wrongly can only refuse the
    // run.
    if (existing != null) {
      final SameFiles sameFiles = new SameFiles();
      for (Path file : files) {
        if (!file.equals(library()) && sameFiles.areSame(existing, file)) {
          return file;
        }
      }
    }
    return null;
  }

  /**
   * The file or folder {@code libraryPath} names, absolute and normalized, when it exists; null when
   * it does not, for no name, and for text that is no path here ({@link #absolute}).
   */
  private static Path existing(String libraryPath) {
    final Path path = absolute(libraryPath);
    try {
      return path != null && Files.exists(path) ? path : null;
    } catch (SecurityException e) {
      return null;
    }
  }

  /**
   * {@code libraryPath}, a library path as typed, trimmed, absolute and normalized; null for no
   * name, for text that is no path here, and on Windows for a path relative to a drive that is not
   * there, as {@code Q:lib.parquet} is, which Java cannot make absolute, throwing an
   * {@link IOError}: the engine refuses it as a library that is not there.
   */
  private static Path absolute(String libraryPath) {
    if (libraryPath == null || libraryPath.trim().isEmpty()) {
      return null;
    }
    try {
      return Paths.get(libraryPath.trim()).toAbsolutePath().normalize();
    } catch (InvalidPathException | IOError e) {
      return null;
    }
  }

  /**
   * {@code path} as the file system reaches it, which tells two paths to the same file or folder
   * apart from two paths to different ones, whether it exists yet or not: the real path
   * ({@link Path#toRealPath}) of the deepest folder of it that exists, or of the path itself when it
   * exists, which follows a link or a Windows junction on the way and gives each name as it is on
   * disk, the long name for a Windows short name, and then the names below it that do not exist
   * yet, as they are. Compared with {@link Path#equals} or {@link Path#startsWith}, which ignore
   * case on Windows. A UNC path, a mapped drive and a subst drive are kept as they are, as Java's
   * real path keeps them: {@link SameFiles} tells them by what the file system says they are. The
   * path itself, absolute and normalized, when no part of it exists, or the real path cannot be
   * read.
   */
  static Path realPath(Path path) {
    final Path absolute = path.toAbsolutePath().normalize();
    try {
      Path existing = absolute;
      while (existing != null && !Files.exists(existing)) {
        existing = existing.getParent();
      }
      return existing == null ? absolute : existing.toRealPath().resolve(existing.relativize(absolute));
    } catch (IOException | SecurityException e) {
      // not readable: the path alone decides
      return absolute;
    }
  }

  /**
   * Whether two paths reach the same file or folder, made yet or not, by what the file system says
   * they are, which tells a UNC path, a mapped drive or a subst drive from the path it reaches, as
   * neither their text nor their real path does: Java's real path keeps them as they are
   * ({@link #realPath}). Two paths are the same when the first, or the deepest folder above it that
   * exists, and the second, or its folder as many names up, are the same file
   * ({@link Files#isSameFile}), following a link or a Windows junction on the way, and the names
   * below them are the same, in any case on Windows ({@link Path#equals}). Not the same when either
   * cannot be read.
   *
   * <p>One check makes one, which reads each path once. {@link Files#isSameFile}, which opens both
   * and over a network takes milliseconds, is asked only of two with the same creation time, which
   * a file has by whichever path it is read; where the file system gives a file key, as on Linux
   * and macOS, the key decides instead ({@link BasicFileAttributes#fileKey}). A file system that
   * numbers its files unreliably, as ReFS and some SMB servers can, may make two files the same
   * that are not, so two being the same only ever refuses a run, never lets one go ahead: a wrong
   * answer may stop a run, but never has it delete a file.
   */
  static final class SameFiles {

    /**
     * The attributes of each path read, a link's or a junction's own rather than those of what it
     * reaches; empty for one not there or not readable.
     */
    private final Map<Path, Optional<BasicFileAttributes>> own = new HashMap<>();
    /** The attributes of what each link or junction read reaches; empty for one reaching nothing. */
    private final Map<Path, Optional<BasicFileAttributes>> reached = new HashMap<>();
    /** What {@link Files#isSameFile} answered for each two paths asked. */
    private final Map<List<Path>, Boolean> answers = new HashMap<>();

    /** Whether {@code a} and {@code b}, absolute and normalized, reach the same file or folder. */
    boolean areSame(Path a, Path b) {
      if (a.equals(b)) {
        return true;
      }
      Path existing = a;
      while (existing != null && attributes(existing) == null) {
        existing = existing.getParent();
      }
      if (existing == null) {
        return false;
      }
      final int below = a.getNameCount() - existing.getNameCount();
      Path above = b;
      for (int i = 0; i < below && above != null; i++) {
        above = above.getParent();
      }
      return above != null && (below == 0 || existing.relativize(a).equals(above.relativize(b)))
          && isSameFile(existing, above);
    }

    /**
     * Whether {@code path} is a link, or on Windows a junction or another reparse point; false
     * when it is not there or cannot be read.
     */
    boolean isLink(Path path) {
      final BasicFileAttributes attributes = read(own, path, LinkOption.NOFOLLOW_LINKS);
      return attributes != null && (attributes.isSymbolicLink() || attributes.isOther());
    }

    /** Whether {@code a} and {@code b}, which exist, are the same file or folder. */
    private boolean isSameFile(Path a, Path b) {
      if (a.equals(b)) {
        return true;
      }
      final BasicFileAttributes first = attributes(a);
      final BasicFileAttributes second = attributes(b);
      if (first == null || second == null) {
        return false;
      }
      if (first.fileKey() != null && second.fileKey() != null) {
        return first.fileKey().equals(second.fileKey());
      }
      if (!first.creationTime().equals(second.creationTime())) {
        return false;
      }
      return answers.computeIfAbsent(List.of(a, b), pair -> {
        try {
          return Files.isSameFile(a, b);
        } catch (IOException | SecurityException e) {
          // not readable: not the same
          return false;
        }
      });
    }

    /**
     * The attributes of the file or folder {@code path} reaches, through a link or a junction;
     * null when it is not there or cannot be read.
     */
    private BasicFileAttributes attributes(Path path) {
      return isLink(path) ? read(reached, path) : read(own, path, LinkOption.NOFOLLOW_LINKS);
    }

    private static BasicFileAttributes read(Map<Path, Optional<BasicFileAttributes>> cache, Path path,
        LinkOption... options) {
      return cache.computeIfAbsent(path, p -> {
        try {
          return Optional.of(Files.readAttributes(p, BasicFileAttributes.class, options));
        } catch (IOException | SecurityException e) {
          // not there, or not readable
          return Optional.empty();
        }
      }).orElse(null);
    }
  }

  /**
   * The entries directly in {@code dir} whose names end in {@code .parquet}, in any case, as FragDIA
   * matches the files of a library folder; folders of such a name included. Empty when {@code dir}
   * is not a folder.
   */
  static List<Path> parquetFilesIn(Path dir) throws IOException {
    if (!Files.isDirectory(dir)) {
      return Collections.emptyList();
    }
    try (Stream<Path> files = Files.list(dir)) {
      return files.filter(PredictedLibrary::isParquetName).sorted().collect(Collectors.toList());
    }
  }

  private static boolean isParquetName(Path path) {
    final Path name = path.getFileName();
    return name != null && name.toString().toLowerCase(Locale.ROOT).endsWith(".parquet");
  }

  /**
   * Whether {@code libraryPath}, a library named in an engine's panel, is {@code library}, the
   * library the Predicted Library step writes in this run, whether or not it is written yet: the
   * same absolute, normalized path, in any case on Windows, as Windows matches names. Text that is
   * no path here, or that has no folder to start from, on a drive that is not there, is not
   * ({@link #absolute}).
   *
   * @param library the library the prediction step writes, or null for none
   * @param libraryPath a library path as typed; null or blank names none
   */
  public static boolean isSameLibrary(Path library, String libraryPath) {
    if (library == null) {
      return false;
    }
    final Path path = absolute(libraryPath);
    return path != null && path.equals(library.toAbsolutePath().normalize());
  }
}
