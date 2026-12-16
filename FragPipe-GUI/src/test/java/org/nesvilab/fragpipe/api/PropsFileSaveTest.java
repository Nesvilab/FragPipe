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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;

import java.io.BufferedReader;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.nio.file.attribute.PosixFileAttributeView;
import java.nio.file.attribute.PosixFilePermission;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Assume;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * {@link PropsFile#saveReplacing()}, which saves the UI and runtime caches, replaces the backing file in one step, so a
 * reader, such as a queued run reading the UI cache while the GUI saves it, never finds a partly written file.
 * {@link PropsFile#save()}, which saves everything else, such as the workflows users save, still writes in place.
 */
public class PropsFileSaveTest {

  /** How many settings each saved file holds: enough that writing it takes more than one buffer. */
  private static final int KEYS = 3000;

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private static PropsFile props(Path path, int generation) {
    PropsFile pf = new PropsFile(path, "test");
    for (int i = 0; i < KEYS; i++) {
      pf.setProperty(String.format("key.%05d", i), "generation " + generation + " value " + i);
    }
    return pf;
  }

  private static PropsFile load(Path path) throws IOException {
    PropsFile pf = new PropsFile(path, "test");
    pf.load();
    return pf;
  }

  /** The other files in the folder: the temporary files a save leaves behind, if any. */
  private static List<String> othersThan(Path path) throws IOException {
    try (Stream<Path> files = Files.list(path.getParent())) {
      return files.filter(p -> !p.equals(path)).map(p -> p.getFileName().toString()).collect(Collectors.toList());
    }
  }

  @Test
  public void aSavedFileLoadsBackAndNoTemporaryFileIsLeft() throws IOException {
    Path path = tmp.getRoot().toPath().resolve("new-folder").resolve("fragpipe-ui.cache");

    props(path, 1).saveReplacing();

    PropsFile loaded = load(path);
    assertEquals(KEYS, loaded.size());
    assertEquals("generation 1 value 7", loaded.getProperty("key.00007"));
    assertEquals(new ArrayList<>(), othersThan(path));
  }

  @Test
  public void aSaveReplacesTheFileAndNoTemporaryFileIsLeft() throws IOException {
    Path path = tmp.getRoot().toPath().resolve("fragpipe-ui.cache");
    props(path, 1).saveReplacing();

    PropsFile second = new PropsFile(path, "test");
    second.setProperty("only", "this");
    second.saveReplacing();

    PropsFile loaded = load(path);
    assertEquals(1, loaded.size());
    assertEquals("this", loaded.getProperty("only"));
    assertEquals(new ArrayList<>(), othersThan(path));
  }

  /**
   * A program that keeps the file open through the whole save does not stop it: on Windows, where an open file cannot
   * be replaced, the save waits for it and then writes the file in place.
   */
  @Test(timeout = 60_000)
  public void aFileHeldOpenForLongIsStillSaved() throws IOException {
    Path path = tmp.getRoot().toPath().resolve("fragpipe-ui.cache");
    props(path, 1).saveReplacing();

    try (BufferedReader open = Files.newBufferedReader(path)) {
      assertTrue(open.readLine().startsWith("#"));
      props(path, 2).saveReplacing();
    }

    PropsFile loaded = load(path);
    assertEquals(KEYS, loaded.size());
    assertEquals("generation 2 value 7", loaded.getProperty("key.00007"));
    assertEquals(new ArrayList<>(), othersThan(path));
  }

  /**
   * While one thread saves the file over and over, another loads it over and over, pausing a millisecond between loads
   * as separate FragPipe processes starting one after another would: every load finds all the settings of one save,
   * never a part of one, and no load fails to open the file. (Without a pause the reader would hold the file open
   * nearly all the time, and on Windows, where an open file cannot be replaced, the save would fall back to writing in
   * place, which is what {@link #aFileHeldOpenForLongIsStillSaved} covers.)
   */
  @Test(timeout = 120_000)
  public void aReaderNeverFindsAPartlyWrittenFile() throws Exception {
    Path path = tmp.getRoot().toPath().resolve("fragpipe-ui.cache");
    props(path, 0).saveReplacing();

    AtomicBoolean writing = new AtomicBoolean(true);
    AtomicReference<Throwable> writerFailure = new AtomicReference<>();
    Thread writer = new Thread(() -> {
      try {
        for (int generation = 1; generation <= 200; generation++) {
          props(path, generation).saveReplacing();
        }
      } catch (Throwable t) {
        writerFailure.set(t);
      } finally {
        writing.set(false);
      }
    }, "PropsFileSaveTest-writer");
    writer.start();

    List<String> problems = new ArrayList<>();
    int loads = 0;
    while (writing.get() || loads == 0) {
      loads++;
      try {
        PropsFile loaded = load(path);
        String first = loaded.getProperty("key.00000");
        String generation = first == null ? null : first.substring(0, first.indexOf(" value "));
        long ofThatGeneration = loaded.values().stream()
            .filter(v -> generation != null && ((String) v).startsWith(generation + " value ")).count();
        if (loaded.size() != KEYS || ofThatGeneration != KEYS) {
          problems.add("load " + loads + ": " + loaded.size() + " settings, " + ofThatGeneration + " of " + generation);
        }
      } catch (IOException ex) {
        problems.add("load " + loads + ": " + ex);
      }
      Thread.sleep(1);
    }
    writer.join();

    assertEquals(null, writerFailure.get());
    assertEquals(new ArrayList<>(), problems);
    assertEquals("generation 200 value 7", load(path).getProperty("key.00007"));
    assertEquals(new ArrayList<>(), othersThan(path));
  }

  /** A read-only file fails to save at once, as it did when it was written in place, and keeps what it held. */
  @Test(timeout = 60_000)
  public void aReadOnlyFileIsNotReplacedAndFailsAtOnce() throws IOException {
    Path path = tmp.getRoot().toPath().resolve("fragpipe-ui.cache");
    props(path, 1).saveReplacing();
    Assume.assumeTrue(path.toFile().setWritable(false));
    Assume.assumeFalse("Running as a user who can write read-only files", Files.isWritable(path));
    try {
      long start = System.nanoTime();
      try {
        props(path, 2).saveReplacing();
        fail("A read-only file was saved");
      } catch (IOException expected) {
        // as before
      }
      assertTrue("The save waited", System.nanoTime() - start < TimeUnit.SECONDS.toNanos(1));
      assertEquals("generation 1 value 7", load(path).getProperty("key.00007"));
      assertEquals(new ArrayList<>(), othersThan(path));
    } finally {
      path.toFile().setWritable(true);
    }
  }

  /** A temporary file older than a day, left by a save that was cut short, is removed; a newer one is not. */
  @Test
  public void temporaryFilesLeftBehindAreRemoved() throws IOException {
    Path path = tmp.getRoot().toPath().resolve("fragpipe-ui.cache");
    String prefix = PropsFile.temporaryFilePrefix(path);
    Path stale = Files.createFile(path.resolveSibling(prefix + "stale.tmp"));
    Files.setLastModifiedTime(stale, FileTime.fromMillis(System.currentTimeMillis() - TimeUnit.DAYS.toMillis(2)));
    Path fresh = Files.createFile(path.resolveSibling(prefix + "fresh.tmp"));
    Files.setLastModifiedTime(fresh, FileTime.fromMillis(System.currentTimeMillis() - TimeUnit.HOURS.toMillis(2)));
    Path other = Files.createFile(path.resolveSibling(".fragpipe-runtime.cache.old.tmp"));
    Files.setLastModifiedTime(other, FileTime.fromMillis(System.currentTimeMillis() - TimeUnit.DAYS.toMillis(2)));

    props(path, 1).saveReplacing();

    assertFalse(Files.exists(stale));
    assertTrue(Files.exists(fresh));
    assertTrue(Files.exists(other));
  }

  @Test
  public void aReplacedFileKeepsItsPosixPermissions() throws IOException {
    Path path = tmp.getRoot().toPath().resolve("fragpipe-ui.cache");
    Assume.assumeTrue(Files.getFileStore(tmp.getRoot().toPath()).supportsFileAttributeView(PosixFileAttributeView.class));
    props(path, 1).saveReplacing();
    // A mode no umask makes of a new file's 0666, so the test fails if the permissions are not copied.
    Set<PosixFilePermission> perms = PosixFilePermissions.fromString("rw----r--");
    Files.setPosixFilePermissions(path, perms);

    props(path, 2).saveReplacing();

    assertEquals(perms, Files.getPosixFilePermissions(path));
  }

  /** A cache that is a symbolic link, as when it is kept elsewhere, is written through the link, which stays. */
  @Test
  public void aSymbolicLinkIsWrittenThrough() throws IOException {
    Path real = tmp.getRoot().toPath().resolve("real.cache");
    Path link = tmp.getRoot().toPath().resolve("link.cache");
    props(real, 1).saveReplacing();
    try {
      Files.createSymbolicLink(link, real);
    } catch (IOException | UnsupportedOperationException ex) {
      Assume.assumeNoException("Symbolic links cannot be made here", ex);
    }

    props(link, 2).saveReplacing();

    assertTrue(Files.isSymbolicLink(link));
    assertEquals("generation 2 value 7", load(real).getProperty("key.00007"));
  }

  /**
   * {@link PropsFile#save()}, for workflows and the other files users keep, still writes the file in place: a hard link
   * to it sees the new content, as the file was not replaced by another one.
   */
  @Test
  public void saveStillWritesInPlace() throws IOException {
    Path path = tmp.getRoot().toPath().resolve("my.workflow");
    Path hardLink = tmp.getRoot().toPath().resolve("my-link.workflow");
    props(path, 1).save();
    try {
      Files.createLink(hardLink, path);
    } catch (IOException | UnsupportedOperationException ex) {
      Assume.assumeNoException("Hard links cannot be made here", ex);
    }

    props(path, 2).save();

    assertEquals("generation 2 value 7", load(hardLink).getProperty("key.00007"));
  }
}
