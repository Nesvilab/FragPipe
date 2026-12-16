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
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * A run records its steps in its output folder as they finish, and a resumed run skips the steps that
 * finished before the first that did not.
 */
public class RunProgressTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  /** Steps named {@code names}, the first {@code finished} of them finished. */
  private static List<RunProgress.Step> recorded(int finished, String... names) {
    final List<RunProgress.Step> steps = new ArrayList<>();
    for (int i = 0; i < names.length; i++) {
      steps.add(new RunProgress.Step(names[i], i < finished));
    }
    return steps;
  }

  private static String described(List<RunProgress.Step> steps) {
    return steps.stream().map(s -> s.name + (s.finished ? "+" : "-")).collect(Collectors.joining(" "));
  }

  @Test
  public void aStepFinishesWithItsLastTaskAndIsWrittenThen() throws IOException {
    final Path wd = tmp.getRoot().toPath();
    final RunProgress progress = RunProgress.start(wd, Arrays.asList("MSFragger", "Percolator", "IonQuant"), 0, new int[]{3, 1, 1});
    assertEquals("MSFragger- Percolator- IonQuant-", described(RunProgress.read(wd)));

    progress.taskFinished(0);
    progress.taskFinished(0);
    assertEquals("not before its last task", "MSFragger- Percolator- IonQuant-", described(RunProgress.read(wd)));
    progress.taskFinished(0);
    progress.taskFinished(1);

    assertEquals("MSFragger+ Percolator+ IonQuant-", described(RunProgress.read(wd)));
    assertEquals(2, RunProgress.firstUnfinished(RunProgress.read(wd)));
    assertTrue("no temporary file is left", Files.notExists(wd.resolve(RunProgress.FILE_NAME + ".tmp")));
  }

  @Test
  public void skippedStepsAndStepsWithoutTasksHaveFinished() throws IOException {
    final Path wd = tmp.getRoot().toPath();
    RunProgress.start(wd, Arrays.asList("A", "B", "C", "D"), 2, new int[]{1, 1, 1, 0});
    assertEquals("A+ B+ C- D+", described(RunProgress.read(wd)));
    assertEquals(2, RunProgress.firstUnfinished(RunProgress.read(wd)));
  }

  @Test
  public void aFolderWithoutARecordedRunHasNoSteps() throws IOException {
    assertEquals(Collections.emptyList(), RunProgress.read(tmp.getRoot().toPath()));
    assertEquals(0, RunProgress.firstUnfinished(Collections.emptyList()));
  }

  @Test
  public void aResumedRunSkipsTheStepsThatFinishedBeforeTheFirstThatDidNot() {
    final List<RunProgress.Step> before = recorded(3, "Start", "MSFragger", "MSBooster", "Percolator", "IonQuant");
    assertEquals(3, RunProgress.toSkip(before, Arrays.asList("Start", "MSFragger", "MSBooster", "Percolator", "IonQuant")));

    final List<RunProgress.Step> laterFinishedToo = Arrays.asList(new RunProgress.Step("A", true),
        new RunProgress.Step("B", false), new RunProgress.Step("C", true));
    assertEquals("a step after the first that did not finish runs again", 1, RunProgress.toSkip(laterFinishedToo, Arrays.asList("A", "B", "C")));
  }

  @Test
  public void aStepThatIsNoLongerRunIsPassedOver() {
    // diaTracer reuses the files it wrote, so the resumed run does not run it
    final List<RunProgress.Step> before = recorded(3, "Start", "diaTracer", "Check centroid", "MSFragger");
    assertEquals(2, RunProgress.toSkip(before, Arrays.asList("Start", "Check centroid", "MSFragger")));
  }

  @Test
  public void aNewStepAndEveryStepAfterItRun() {
    final List<RunProgress.Step> before = recorded(3, "A", "B", "C", "D");
    assertEquals(1, RunProgress.toSkip(before, Arrays.asList("A", "New", "B", "C", "D")));
  }

  @Test
  public void eachFinishedStepIsMatchedOnce() {
    final List<RunProgress.Step> before = recorded(2, "Phi wrk clean, init", "Phi wrk clean, init", "Phi wrk clean, init", "PeptideProphet");
    assertEquals(2, RunProgress.toSkip(before, Arrays.asList("Phi wrk clean, init", "Phi wrk clean, init", "Phi wrk clean, init", "PeptideProphet")));
  }

  @Test
  public void aStepThatMustRunAgainAndEveryStepAfterItRun() {
    // FragSpecLib finished, but did not write the library format a step of this run reads
    final List<RunProgress.Step> before = recorded(4, "MSFragger", "FragSpecLib", "MSBooster", "DIA-NN", "FragReporter");
    final List<String> names = Arrays.asList("MSFragger", "FragSpecLib", "MSBooster", "DIA-NN", "FragReporter");
    assertEquals(1, RunProgress.toSkip(before, names, Collections.singleton("FragSpecLib")));
    assertEquals("a step that would run anyway changes nothing", 4,
        RunProgress.toSkip(before, names, Collections.singleton("FragReporter")));
    assertEquals(4, RunProgress.toSkip(before, names, Collections.emptySet()));
  }

  @Test
  public void withoutARecordedRunNothingIsSkipped() {
    assertEquals(0, RunProgress.toSkip(Collections.emptyList(), Arrays.asList("A", "B")));
    assertEquals("every step finished", 2, RunProgress.toSkip(recorded(2, "A", "B"), Arrays.asList("A", "B")));
  }
}
