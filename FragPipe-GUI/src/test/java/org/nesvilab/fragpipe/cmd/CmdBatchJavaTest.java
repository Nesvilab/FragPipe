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
import static org.junit.Assert.assertTrue;

import java.nio.file.Paths;
import java.util.Arrays;
import org.junit.Test;

/** The Java a saved queue's Windows script runs its jobs on, as a queued job runs. */
public class CmdBatchJavaTest {

  /** Save queue... wrote a .bat without JAVA_HOME, which failed on a computer with no Java of its own. */
  @Test
  public void aWindowsScriptSetsJavaHomeToTheBundledJre() {
    assertEquals(Arrays.asList("set \"JAVA_HOME=C:\\FragPipe 25\\jre\"", "set \"Path=C:\\FragPipe 25\\jre\\bin;%Path%\""),
        CmdBatch.windowsScriptJava(Paths.get("C:\\FragPipe 25\\jre")));
  }

  /** Without a bundled JRE, as in a build from the repository, the jobs run on the Java there is. */
  @Test
  public void withoutABundledJreTheScriptSetsNothing() {
    assertTrue(CmdBatch.windowsScriptJava(null).isEmpty());
  }
}
