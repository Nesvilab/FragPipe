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

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/** A tool path that is not even a path, such as a placeholder, is not a readable file; it is reported, not thrown. */
public class FragpipeCommandLinePathTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void aPathThatIsNotAPathIsNotAReadableFile() {
    assertFalse(Fragpipe.isReadableFile("<path to DiaNN.exe>"));
    assertFalse(Fragpipe.isReadableFile("C:\\bad|name\\diann.exe"));
    assertFalse(Fragpipe.isReadableFile(""));
  }

  @Test
  public void anExistingFileIsReadableAndAFolderIsNot() throws IOException {
    assertTrue(Fragpipe.isReadableFile(tmp.newFile("DiaNN.exe").getAbsolutePath()));
    assertFalse(Fragpipe.isReadableFile(tmp.getRoot().getAbsolutePath()));
  }
}
