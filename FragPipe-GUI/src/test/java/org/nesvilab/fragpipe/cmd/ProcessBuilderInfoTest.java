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

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessageKillAll;
import org.nesvilab.fragpipe.messages.MessagePrintToConsole;
import org.nesvilab.fragpipe.process.RunToken;

/**
 * End-to-end check of {@link ProcessBuilderInfo#toRunnable} for a step that exits non-zero: the
 * run must be killed for a regular step and must continue for a step flagged
 * {@code ignoreNonZeroExit} (the DIA-NN plotter case). The step goes through
 * {@link PbiBuilder#withDescriptorDefaults}, the helper the Run/Batch/Downstream tabs delegate their
 * descriptor merge to, so the flag has to survive that helper for the test to pass. The tabs
 * themselves are Swing panels and are not exercised here.
 */
public class ProcessBuilderInfoTest {

  private static final int EXIT_CODE = 3;

  private final List<MessageKillAll> killAllMessages = Collections.synchronizedList(new ArrayList<>());
  private final List<String> consoleLines = Collections.synchronizedList(new ArrayList<>());
  private Path tempDir;

  @Subscribe
  public void onKillAll(MessageKillAll m) {
    killAllMessages.add(m);
  }

  @Subscribe
  public void onPrintToConsole(MessagePrintToConsole m) {
    consoleLines.add(m.text);
  }

  @Before
  public void setUp() throws Exception {
    tempDir = Files.createTempDirectory("fragpipe-pbi-test");
    Bus.register(this);
  }

  @After
  public void tearDown() throws Exception {
    Bus.unregister(this);
    Files.deleteIfExists(tempDir);
  }

  private static ProcessBuilder failingProcess() {
    boolean windows = System.getProperty("os.name").toLowerCase().contains("win");
    List<String> cmd = windows
        ? Arrays.asList("cmd", "/c", "exit " + EXIT_CODE)
        : Arrays.asList("sh", "-c", "exit " + EXIT_CODE);
    return new ProcessBuilder(cmd);
  }

  /** Same merge FragpipeRun, the run queue and TabDownstream apply before running a step. */
  private static ProcessBuilderInfo mergedStep(boolean ignoreNonZeroExit) {
    ProcessBuilderInfo step = new PbiBuilder().setPb(failingProcess()).setName("DIA-Quant plot DIA-NN output")
        .setIgnoreNonZeroExit(ignoreNonZeroExit).create();
    ProcessBuildersDescriptor pbd = new ProcessBuildersDescriptor("DIA-Quant", null, null);
    return PbiBuilder.withDescriptorDefaults(step, pbd);
  }

  private void run(ProcessBuilderInfo pbi) {
    ProcessBuilderInfo.toRunnable(pbi, tempDir, null, null, false, new RunToken()).run();
  }

  @Test
  public void nonZeroExitOfNonFatalStepDoesNotKillTheRun() {
    run(mergedStep(true));

    assertEquals("no kill-all must be posted for a non-fatal step", 0, killAllMessages.size());
    assertTrue("console must explain the step was non-fatal: " + consoleLines,
        consoleLines.stream().anyMatch(s -> s != null && s.contains("non-fatal")));
    assertTrue("console must not announce a stop: " + consoleLines,
        consoleLines.stream().noneMatch(s -> s != null && s.contains("non-zero exit code, stopping")));
  }

  @Test
  public void nonZeroExitOfRegularStepKillsTheRun() {
    run(mergedStep(false));

    assertEquals("a regular failing step must post exactly one kill-all", 1, killAllMessages.size());
    assertEquals(MessageKillAll.REASON.NON_ZERO_RETURN_FROM_PROCESS, killAllMessages.get(0).reason);
    assertTrue("console must announce the stop: " + consoleLines,
        consoleLines.stream().anyMatch(s -> s != null && s.contains("non-zero exit code, stopping")));
  }
}
