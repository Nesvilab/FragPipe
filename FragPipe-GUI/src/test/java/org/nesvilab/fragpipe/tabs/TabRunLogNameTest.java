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

import java.nio.file.Path;
import java.nio.file.Paths;
import org.junit.Test;

/** The name of a log saved in a folder that has a log of the same name: two saved in the same second. */
public class TabRunLogNameTest {

  /** It was log_x.txt_1, which the queue's Open log did not find, and which no program opens. */
  @Test
  public void aSecondLogOfTheSameNameStillEndsInTxt() {
    final Path log = Paths.get("out", "log_2026-12-04_10-00-00.txt");
    assertEquals(Paths.get("out", "log_2026-12-04_10-00-00_1.txt"), TabRun.numberedLog(log, 1));
    assertEquals(Paths.get("out", "log_2026-12-04_10-00-00_2.txt"), TabRun.numberedLog(log, 2));
  }

  @Test
  public void aNameWithoutAnExtensionIsNumberedAtItsEnd() {
    assertEquals(Paths.get("out", "mylog_1"), TabRun.numberedLog(Paths.get("out", "mylog"), 1));
  }
}
