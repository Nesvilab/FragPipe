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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.fail;

import java.io.IOException;
import java.nio.file.AccessDeniedException;
import java.nio.file.FileVisitResult;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Map;
import java.util.TreeSet;
import org.junit.Assume;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.PropsFile;

/**
 * {@link TabWorkflow#findPropsFiles} finds the workflow files in a folder and the folders in it, such as the long-term
 * storage folder, which also holds the UI cache and, while it is being saved, its temporary file.
 */
public class TabWorkflowFindPropsFilesTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private static void write(Path path, String content) throws IOException {
    Files.createDirectories(path.getParent());
    Files.write(path, content.getBytes());
  }

  @Test
  public void findsTheWorkflowsInTheFolderAndItsFoldersOnly() throws IOException {
    Path dir = tmp.getRoot().toPath();
    write(dir.resolve("fragpipe-ui.cache"), "a=1\n");
    write(dir.resolve(PropsFile.temporaryFilePrefix(dir.resolve("fragpipe-ui.cache")) + "123.tmp"), "a=1\n");
    write(dir.resolve("workflows").resolve("Mine.workflow"), "workflow.description=mine\n");
    write(dir.resolve("Top.workflow"), "workflow.description=top\n");
    write(dir.resolve("Empty.workflow"), "");

    Map<String, PropsFile> found = TabWorkflow.findPropsFiles(dir);

    assertEquals(new TreeSet<>(Arrays.asList("Mine", "Top")), new TreeSet<>(found.keySet()));
    assertEquals("mine", found.get("Mine").getProperty("workflow.description"));
  }

  @Test(expected = NoSuchFileException.class)
  public void aMissingFolderStillThrows() throws IOException {
    TabWorkflow.findPropsFiles(tmp.getRoot().toPath().resolve("no-such-folder"));
  }

  /**
   * An entry that vanishes during the walk, such as the UI cache's temporary file once another FragPipe has moved it
   * into place, is skipped, and so is one that cannot be read; the walk goes on. The start folder failing still throws.
   */
  @Test
  public void anEntryThatVanishesOrCannotBeReadIsSkipped() throws IOException {
    Path dir = tmp.getRoot().toPath();
    TabWorkflow.PropsFileCollector collector = new TabWorkflow.PropsFileCollector(dir);
    Path gone = dir.resolve(".fragpipe-ui.cache.123.tmp");

    assertEquals(FileVisitResult.CONTINUE, collector.visitFileFailed(gone, new NoSuchFileException(gone.toString())));
    assertEquals(FileVisitResult.CONTINUE,
        collector.visitFileFailed(dir.resolve("locked"), new AccessDeniedException(dir.resolve("locked").toString())));
    try {
      collector.visitFileFailed(dir, new NoSuchFileException(dir.toString()));
      fail("The start folder failing did not throw");
    } catch (NoSuchFileException expected) {
      // as before
    }
  }

  /** A link to a workflow file, as one shared from another folder, is found, as Files.walk found it. */
  @Test
  public void aLinkToAWorkflowFileIsFound() throws IOException {
    Path dir = tmp.getRoot().toPath().resolve("workflows");
    Path shared = tmp.getRoot().toPath().resolve("shared").resolve("Lab.workflow");
    write(shared, "workflow.description=lab\n");
    Files.createDirectories(dir);
    try {
      Files.createSymbolicLink(dir.resolve("Lab.workflow"), shared);
    } catch (IOException | UnsupportedOperationException ex) {
      Assume.assumeNoException("Symbolic links cannot be made here", ex);
    }

    Map<String, PropsFile> found = TabWorkflow.findPropsFiles(dir);

    assertEquals(new TreeSet<>(Arrays.asList("Lab")), new TreeSet<>(found.keySet()));
  }
}
