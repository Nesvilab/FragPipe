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
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotSame;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;

import org.junit.Test;

/**
 * Covers {@link PbiBuilder#withDescriptorDefaults(ProcessBuilderInfo, ProcessBuildersDescriptor)},
 * the merge step every run path (Run tab, the queue's headless runs, Downstream tab) applies right before
 * executing. The regression it guards: the merge used to rebuild each step from scratch and drop
 * {@code ignoreNonZeroExit}, so steps marked non-fatal (e.g. the DIA-NN plotter) still aborted the
 * whole run when they exited non-zero.
 */
public class PbiBuilderTest {

  private static ProcessBuilder pb() {
    return new ProcessBuilder("echo", "hello");
  }

  @Test
  public void withDescriptorDefaultsPreservesIgnoreNonZeroExitTrue() {
    ProcessBuilderInfo step = new PbiBuilder().setPb(pb()).setName("plot").setIgnoreNonZeroExit(true).create();
    ProcessBuildersDescriptor pbd = new ProcessBuildersDescriptor("DIA-Quant", "out.log", "err.log");

    ProcessBuilderInfo merged = PbiBuilder.withDescriptorDefaults(step, pbd);

    assertTrue("non-fatal flag must survive the merge", merged.ignoreNonZeroExit);
  }

  @Test
  public void withDescriptorDefaultsKeepsIgnoreNonZeroExitFalseByDefault() {
    ProcessBuilderInfo step = new PbiBuilder().setPb(pb()).setName("run").create();
    ProcessBuildersDescriptor pbd = new ProcessBuildersDescriptor("DIA-Quant", null, null);

    ProcessBuilderInfo merged = PbiBuilder.withDescriptorDefaults(step, pbd);

    assertFalse("fatal steps must stay fatal", merged.ignoreNonZeroExit);
  }

  @Test
  public void withDescriptorDefaultsInheritsMissingFieldsFromDescriptor() {
    ProcessBuilderInfo step = new PbiBuilder().setPb(pb()).create();
    ProcessBuildersDescriptor pbd = new ProcessBuildersDescriptor("Tool", "tool.out", "tool.err");
    pbd.setParallelGroup("group-A");

    ProcessBuilderInfo merged = PbiBuilder.withDescriptorDefaults(step, pbd);

    assertEquals("Tool", merged.name);
    assertEquals("tool.out", merged.fnStdout);
    assertEquals("tool.err", merged.fnStderr);
    assertEquals("group-A", merged.parallelGroup);
  }

  @Test
  public void withDescriptorDefaultsPrefersExplicitStepFields() {
    ProcessBuilderInfo step = new PbiBuilder().setPb(pb()).setName("step-name").setFnStdOut("step.out")
        .setFnStdErr("step.err").setParallelGroup("step-group").create();
    ProcessBuildersDescriptor pbd = new ProcessBuildersDescriptor("Tool", "tool.out", "tool.err");
    pbd.setParallelGroup("group-A");

    ProcessBuilderInfo merged = PbiBuilder.withDescriptorDefaults(step, pbd);

    assertEquals("step-name", merged.name);
    assertEquals("step.out", merged.fnStdout);
    assertEquals("step.err", merged.fnStderr);
    assertEquals("step-group", merged.parallelGroup);
  }

  @Test
  public void withDescriptorDefaultsReturnsNewObjectSharingProcessBuilder() {
    ProcessBuilder processBuilder = pb();
    ProcessBuilderInfo step = new PbiBuilder().setPb(processBuilder).setName("x").create();
    ProcessBuildersDescriptor pbd = new ProcessBuildersDescriptor("Tool", null, null);

    ProcessBuilderInfo merged = PbiBuilder.withDescriptorDefaults(step, pbd);

    assertNotSame("merge must not mutate the input", step, merged);
    assertSame(processBuilder, merged.pb);
  }
}
