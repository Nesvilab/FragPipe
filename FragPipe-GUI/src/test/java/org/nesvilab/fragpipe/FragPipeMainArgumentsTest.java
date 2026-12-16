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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;

import java.nio.file.Path;
import java.nio.file.Paths;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;

/** The command line of {@link FragPipeMain#parseArguments}, without --headless, which sets java.awt.headless. */
public class FragPipeMainArgumentsTest {

  private Integer ram;
  private Integer threads;
  private String workdir;
  private Path workflow;

  @Before
  public void save() {
    ram = Fragpipe.ram;
    threads = Fragpipe.nThreadsHeadlessOnly;
    workdir = Fragpipe.workdir;
    workflow = Fragpipe.workflowFile;
  }

  @After
  public void restore() {
    Fragpipe.ram = ram;
    Fragpipe.nThreadsHeadlessOnly = threads;
    Fragpipe.workdir = workdir;
    Fragpipe.workflowFile = workflow;
  }

  @Test
  public void theOptionsAreSet() {
    assertNull(FragPipeMain.parseArguments(new String[]{"--workflow", "a.workflow", "--ram", "8", "--threads", "0", "--workdir", " out "}));
    assertEquals(Paths.get("a.workflow"), Fragpipe.workflowFile);
    assertEquals(Integer.valueOf(8), Fragpipe.ram);
    assertEquals(Integer.valueOf(0), Fragpipe.nThreadsHeadlessOnly);
    assertEquals("out", Fragpipe.workdir);
  }

  /** An option with no value at the end threw ArrayIndexOutOfBoundsException. */
  @Test
  public void anOptionWithoutItsValueIsAnError() {
    assertEquals("The option --workdir needs a value.", FragPipeMain.parseArguments(new String[]{"--ram", "8", "--workdir"}));
    assertEquals("The option --threads needs a value.", FragPipeMain.parseArguments(new String[]{"--threads"}));
  }

  /** A value that is no number threw NumberFormatException. */
  @Test
  public void aRamOrThreadsThatIsNoNumberIsAnError() {
    assertEquals("The value given with --ram is not a whole number: 8G", FragPipeMain.parseArguments(new String[]{"--ram", "8G"}));
    assertEquals("The value given with --threads is not a whole number: all", FragPipeMain.parseArguments(new String[]{"--threads", "all"}));
  }

  @Test
  public void anUnknownArgumentIsAnError() {
    assertEquals("Cannot recognize the argument --thread", FragPipeMain.parseArguments(new String[]{"--thread", "4"}));
  }
}
