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

package org.nesvilab.fragpipe.runqueue;

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.util.Arrays;
import java.util.Collections;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.process.RunProgress;

/**
 * A headless run of the queue runs in a process of its own: it has written all its results, and only
 * writes its summary report, once every step it recorded in its output folder since its launch has finished.
 */
public class HeadlessResultsWrittenTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void onceEveryStepItRecordedHasFinished() throws IOException {
    final Path wd = tmp.newFolder("out").toPath();
    final long launched = System.currentTimeMillis() - 60_000;
    assertFalse("it has recorded no step yet", QueueLauncher.headlessResultsWritten(wd, launched));

    final RunProgress progress = RunProgress.start(wd, Arrays.asList("MSFragger", "IonQuant"), 0, new int[] {1, 1});
    assertFalse(QueueLauncher.headlessResultsWritten(wd, launched));
    progress.taskFinished(0);
    assertFalse("a step is left", QueueLauncher.headlessResultsWritten(wd, launched));
    progress.taskFinished(1);

    assertTrue(QueueLauncher.headlessResultsWritten(wd, launched));
  }

  @Test
  public void notWithTheStepsAnEarlierRunRecorded() throws IOException {
    final Path wd = tmp.newFolder("out").toPath();
    RunProgress.start(wd, Collections.singletonList("MSFragger"), 1, new int[] {1}); // every step finished
    final long now = System.currentTimeMillis();
    Files.setLastModifiedTime(RunProgress.file(wd), FileTime.fromMillis(now - 3_600_000));

    assertFalse("the run launched since has not recorded its steps yet", QueueLauncher.headlessResultsWritten(wd, now - 60_000));
  }
}
