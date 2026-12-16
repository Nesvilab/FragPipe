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

package org.nesvilab.utils;

import static org.junit.Assert.assertEquals;

import java.nio.file.Files;
import java.nio.file.Path;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * {@link FileCopy} with {@link FileCopy#MAKE_DIRS} makes the destination's folders, and with or without it copies to
 * a file of another name, replacing one there. The cases that exit the process are left out.
 */
public class FileCopyTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void makeDirsMakesTheDestinationsFolders() throws Exception {
    final Path origin = tmp.newFile("fragpipe-transfer-learning-model.zip").toPath();
    Files.writeString(origin, "model");
    final Path destination = tmp.getRoot().toPath().resolve("models").resolve("new").resolve("hela.zip");
    FileCopy.main(new String[] {FileCopy.NO_ERR, FileCopy.MAKE_DIRS, origin.toString(), destination.toString()});
    assertEquals("model", Files.readString(destination));

    Files.writeString(origin, "a newer model");
    FileCopy.main(new String[] {origin.toString(), destination.toString(), FileCopy.MAKE_DIRS});
    assertEquals("a newer model", Files.readString(destination));
    FileCopy.main(new String[] {origin.toString(), destination.toString()});
    assertEquals("a newer model", Files.readString(destination));
  }
}
