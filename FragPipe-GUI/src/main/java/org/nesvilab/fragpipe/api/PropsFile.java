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

package org.nesvilab.fragpipe.api;

import java.io.BufferedReader;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.DirectoryStream;
import java.nio.file.FileSystemException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.nio.file.attribute.PosixFileAttributeView;
import java.util.Objects;
import java.util.Properties;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import org.nesvilab.fragpipe.tabs.TabMsfragger;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerParams;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.PathUtils;
import org.nesvilab.utils.PropertiesUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public class PropsFile extends Properties {
  private static final Logger log = LoggerFactory.getLogger(PropsFile.class);
  private Path path;
  private final String[] comments;

  public PropsFile(Path path, String comment) {
    super();
    Objects.requireNonNull(path);
    this.path = path;
    this.comments = new String[]{comment};
  }

  public String[] getComments() {
    return comments;
  }

  public boolean isBackingFileExists() {
    return Files.exists(path);
  }

  public void load() throws IOException {
    log.debug("Loading properties from: {}", path);
    if (!isBackingFileExists()) {
      log.debug("Backing file does not exist, not loading anything: {}", path.toString());
    } else {
      try (BufferedReader br = Files.newBufferedReader(path)) {
        this.load(br);
      }
    }

    final String p1 = getProperty(TabMsfragger.TAB_PREFIX + "search_enzyme_cutafter");
    if (p1 != null) {
      setProperty(TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_search_enzyme_cut_1, p1);
      remove(TabMsfragger.TAB_PREFIX + "search_enzyme_cutafter");
      setProperty(TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_search_enzyme_sense_1, "C");
      setProperty(TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_allowed_missed_cleavage_1, getProperty(TabMsfragger.TAB_PREFIX + "allowed_missed_cleavage"));
      remove(TabMsfragger.TAB_PREFIX + "allowed_missed_cleavage");
      setProperty(TabMsfragger.TAB_PREFIX + TabMsfragger.PROP_misc_fragger_enzyme_dropdown_1, getProperty(TabMsfragger.TAB_PREFIX + "misc.fragger.enzyme-dropdown"));
      remove(TabMsfragger.TAB_PREFIX + "misc.fragger.enzyme-dropdown");
      setProperty(TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_search_enzyme_name_1, getProperty(TabMsfragger.TAB_PREFIX + "search_enzyme_name"));

      setProperty(TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_search_enzyme_cut_2, "");
      setProperty(TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_search_enzyme_nocut_2, "");
      setProperty(TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_search_enzyme_name_2, "null");
      setProperty(TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_allowed_missed_cleavage_2, "2");
      setProperty(TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_search_enzyme_sense_2, "C");
      setProperty(TabMsfragger.TAB_PREFIX + TabMsfragger.PROP_misc_fragger_enzyme_dropdown_2, "null");
    }

    final String p2 = getProperty(TabMsfragger.TAB_PREFIX + "search_enzyme_butnotafter");
    if (p2 != null) {
      setProperty(TabMsfragger.TAB_PREFIX + MsfraggerParams.PROP_search_enzyme_nocut_1, p2);
      remove(TabMsfragger.TAB_PREFIX + "search_enzyme_butnotafter");
    }

    final String p3 = getProperty("database.db-path");
    if (p3 != null) {
      String s = "";
      try {
        s = Paths.get(p3).toAbsolutePath().normalize().toString();
      } catch (Exception e) {}
      setProperty("database.db-path", s);
    }
  }

  public void save() throws IOException {
    PathUtils.createDirs(path.toAbsolutePath().getParent());
    save(Files.newOutputStream(path));
  }

  /**
   * Writes the properties to the backing file in one step, for a file only FragPipe writes, in a folder of its own: the
   * UI and runtime caches. A queued run, a headless FragPipe, reads the UI cache when it starts, while the GUI may be
   * saving it, and written in place the cache could be found partly written. Here the properties go to a temporary
   * file beside it, which then replaces it ({@link #replace}), so a reader finds the old file or the new one, and of two
   * FragPipes saving at once, the last one to finish wins. Where that cannot be done, the file is written in place, as
   * {@link #save()} writes it: when the backing file is a link, not a regular file, or read-only (which then fails, as
   * before, rather than being replaced), or when the temporary file cannot be created. Temporary files left by a save
   * that was cut short are removed.
   */
  public void saveReplacing() throws IOException {
    final Path target = path.toAbsolutePath();
    PathUtils.createDirs(target.getParent());
    final ByteArrayOutputStream bytes = new ByteArrayOutputStream();
    save(bytes);
    final byte[] content = bytes.toByteArray();
    if (Files.exists(target, LinkOption.NOFOLLOW_LINKS)
        && (!Files.isRegularFile(target, LinkOption.NOFOLLOW_LINKS) || !Files.isWritable(target))) {
      Files.write(target, content);
      return;
    }
    removeStaleTemporaryFiles(target);
    final Path tmp = target.resolveSibling(temporaryFilePrefix(target) + UUID.randomUUID() + TMP_SUFFIX);
    try {
      final OutputStream os;
      try {
        os = Files.newOutputStream(tmp, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE);
      } catch (IOException ex) {
        log.debug("Could not create {}, writing {} in place", tmp, target, ex);
        Files.write(target, content);
        return;
      }
      try (OutputStream o = os) {
        o.write(content);
      }
      copyPosixPermissions(target, tmp);
      replace(tmp, target, content);
    } finally {
      try {
        Files.deleteIfExists(tmp);
      } catch (IOException ex) {
        log.debug("Could not delete {}", tmp, ex);
      }
    }
  }

  private static final String TMP_SUFFIX = ".tmp";

  /**
   * A temporary file older than this was left by a save that was cut short. A save takes milliseconds; a day leaves
   * room for a file system whose clock disagrees with this computer's, as on a network drive, so that the temporary
   * file of another FragPipe saving at the same moment is never taken for a leftover.
   */
  private static final long STALE_TMP_MS = TimeUnit.DAYS.toMillis(1);

  /**
   * How long {@link #replace} keeps trying to move the temporary file into place on Windows, and how long it waits
   * between tries. A FragPipe reading the file holds it open for milliseconds.
   */
  private static final long REPLACE_TIMEOUT_MS = 2000;
  private static final long REPLACE_WAIT_MS = 10;

  /** What the names of {@link #saveReplacing}'s temporary files for {@code target} start with. */
  public static String temporaryFilePrefix(Path target) {
    return "." + target.getFileName() + ".";
  }

  /** Removes the temporary files of {@code target} that a save cut short left behind. */
  private static void removeStaleTemporaryFiles(Path target) {
    final long now = System.currentTimeMillis();
    try (DirectoryStream<Path> tmps = Files.newDirectoryStream(target.getParent(),
        temporaryFilePrefix(target) + "*" + TMP_SUFFIX)) {
      for (Path tmp : tmps) {
        try {
          if (now - Files.getLastModifiedTime(tmp).toMillis() > STALE_TMP_MS) {
            Files.deleteIfExists(tmp);
          }
        } catch (IOException ex) {
          log.debug("Could not remove {}", tmp, ex);
        }
      }
    } catch (IOException | RuntimeException ex) {
      log.debug("Could not look for temporary files of {}", target, ex);
    }
  }

  /**
   * Moves {@code tmp} onto {@code target} in one step, or with a plain move where the file system cannot do it in one
   * step. On Windows the move fails while any program has the target open, even one reading it, so while the target is
   * writable the move is retried until the target is free, for up to {@value #REPLACE_TIMEOUT_MS} ms: a reader thus
   * finishes with the old file before the new one takes its place. Otherwise, as when the file is read-only, another
   * program keeps it open, or it is a bind-mounted file that cannot be replaced, {@code target} is written in place.
   */
  static void replace(Path tmp, Path target, byte[] content) throws IOException {
    final long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(REPLACE_TIMEOUT_MS);
    FileSystemException last;
    while (true) {
      try {
        try {
          Files.move(tmp, target, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
        } catch (AtomicMoveNotSupportedException ex) {
          Files.move(tmp, target, StandardCopyOption.REPLACE_EXISTING);
        }
        return;
      } catch (FileSystemException ex) {
        last = ex;
      }
      if (!OsUtils.isWindows() || !Files.isWritable(target) || System.nanoTime() - deadline >= 0) {
        break;
      }
      try {
        Thread.sleep(REPLACE_WAIT_MS);
      } catch (InterruptedException ex) {
        Thread.currentThread().interrupt();
        break;
      }
    }
    log.debug("Could not replace {} in one step, writing it in place: {}", target, last.toString());
    Files.write(target, content);
  }

  /** Gives {@code to} the POSIX permissions of {@code from}, when {@code from} exists and the file system has them. */
  private static void copyPosixPermissions(Path from, Path to) {
    try {
      if (Files.exists(from) && Files.getFileStore(to).supportsFileAttributeView(PosixFileAttributeView.class)) {
        Files.setPosixFilePermissions(to, Files.getPosixFilePermissions(from));
      }
    } catch (IOException | UnsupportedOperationException ex) {
      log.debug("Could not copy the permissions of {} to {}", from, to, ex);
    }
  }

  public void save(OutputStream os) throws IOException {
    PropertiesUtils.storeSorted(this, os, comments, true);
    os.flush();
  }

  public Path getPath() {
    return path;
  }

  public void setPath(Path path) {
    this.path = path;
  }
}
