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

package org.nesvilab.fragpipe.process;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import org.apache.commons.io.FileUtils;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessageDeletePaths;

/**
 * The temp files of a stopped run are deleted in the background, and Run is re-enabled meanwhile.
 * A run started at once in the same work dir creates temp dirs with the same names (PeptideProphet's
 * are fixed), so once a run is live the deletion must leave them alone.
 */
public class ProcessManagerTempFileCleanupTest {

  private Path workDir;

  @Before
  public void setUp() throws IOException {
    workDir = Files.createTempDirectory("fragpipe-cleanup-test");
    Bus.removeStickyEvent(MessageDeletePaths.class);
  }

  @After
  public void tearDown() {
    Bus.removeStickyEvent(MessageDeletePaths.class);
    FileUtils.deleteQuietly(workDir.toFile());
  }

  /** Same clean-up as {@link ProcessManagerCancelTest}: a later test's kill-all must not reach it. */
  @AfterClass
  public static void unregisterProcessManager() {
    Bus.unregister(ProcessManager.get());
    Bus.removeStickyEvent(ProcessManager.class);
  }

  private Path tempDir(String name) throws IOException {
    final Path dir = Files.createDirectories(workDir.resolve(name));
    Files.write(dir.resolve("workspace.meta"), Collections.singletonList(name));
    return dir;
  }

  @Test
  public void deletionStopsOnceARunIsLiveAndLeavesTheRestForTheNextStop() throws Exception {
    final Path first = tempDir("fragpipe-first-temp");
    final List<Path> rest = Arrays.asList(tempDir("fragpipe-second-temp"), tempDir("fragpipe-third-temp"));

    // A run begins as soon as the first path is gone.
    ProcessManager.deleteTempFiles(Arrays.asList(first, rest.get(0), rest.get(1)), () -> Files.exists(first));

    assertFalse("the first path was not deleted", Files.exists(first));
    for (Path path : rest) {
      assertTrue("a path was deleted after a run began: " + path, Files.isDirectory(path));
    }
    final MessageDeletePaths left = Bus.getStickyEvent(MessageDeletePaths.class);
    assertEquals("paths left for the next stop to delete", new HashSet<>(rest), left == null ? null : left.toDelete);
  }
}
