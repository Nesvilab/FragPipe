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

package org.nesvilab.fragpipe.tools.fragviz;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.nio.file.attribute.FileTime;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.cmd.ProcessBuilderInfo;

/** The summary report FragViz writes at the end of a run: {@code --summary <dir> --out <dir>/fragpipe-report.pdf --overwrite}. */
public class FragVizSummaryTest {

  private static final Path WD = Paths.get("results", "my_experiment").toAbsolutePath().normalize();

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void theReportIsWrittenInsideTheOutputDir() {
    assertEquals(WD.resolve("fragpipe-report.pdf"), FragVizSummary.reportPath(WD));
  }

  /** A relative or unnormalized output dir names the same file as its absolute form. */
  @Test
  public void theReportPathIsAbsolute() {
    assertEquals(WD.resolve("fragpipe-report.pdf"), FragVizSummary.reportPath(Paths.get("results", "other", "..", "my_experiment")));
  }

  /** An earlier run's report in the same folder is replaced, never a reason to fail. */
  @Test
  public void theCommandLineNamesTheFolderTheReportAndOverwrite() {
    assertEquals(Arrays.asList("--summary", WD.toString(), "--out", WD.resolve("fragpipe-report.pdf").toString(), "--overwrite"),
        FragVizSummary.summaryArgs(Paths.get("results", ".", "my_experiment"), null));
  }

  /** Custom glycan types go to FragViz as one argument; the default ones (null) are FragViz's own. */
  @Test
  public void customGlycanTypesAreGivenAsOneArgument() {
    final String types = "High mannose[N]HexNAc(2)Hex(5+)*(0);O-glycan[ST]";
    assertEquals(Arrays.asList("--summary", WD.toString(), "--out", WD.resolve("fragpipe-report.pdf").toString(),
            "--glycan-types", types, "--overwrite"),
        FragVizSummary.summaryArgs(WD, types));
  }

  /** Every result is written by the time the report is: a report that fails is non-fatal. */
  @Test
  public void theProcessIsNonFatalAndRunsInTheOutputDir() {
    final Path bin = Paths.get("tools", "fragviz", "linux", "fragviz-linux-x86_64").toAbsolutePath().normalize();
    final ProcessBuilderInfo pbi = FragVizSummary.processInfo(bin, WD, null);
    assertTrue(pbi.ignoreNonZeroExit);
    assertEquals(WD.toFile(), pbi.pb.directory());
    final List<String> expected = new ArrayList<>();
    expected.add(bin.toString());
    expected.addAll(FragVizSummary.summaryArgs(WD, null));
    assertEquals(expected, pbi.pb.command());
    assertEquals(FragVizSummary.NAME, pbi.name);
  }

  /** A run without FragViz runs on, and its log says which file was missing and that no report was written. */
  @Test
  public void theWarningsNameTheReport() {
    assertTrue(FragVizSummary.notFoundNote().startsWith("WARNING: "));
    assertTrue(FragVizSummary.notFoundNote().contains("fragpipe-report.pdf"));
    assertTrue(FragVizSummary.notFoundNote().contains("fragviz"));
    assertTrue(FragVizSummary.STOPPED_NOTE.startsWith("WARNING: "));
    assertTrue(FragVizSummary.STOPPED_NOTE.contains("fragpipe-report.pdf"));
    assertTrue(FragVizSummary.STOPPED_AFTER_NOTE.contains("fragpipe-report.pdf"));
  }

  /** Stop as FragViz ends: the report it wrote, beside the report and renamed over it, has a new time. */
  @Test
  public void aReportFragVizWroteHasANewTime() throws IOException {
    final Path wd = tmp.newFolder("out").toPath();
    assertNull("no report yet", FragVizSummary.reportTime(wd));
    final Path report = FragVizSummary.reportPath(wd);
    Files.write(report, "an earlier run's".getBytes(StandardCharsets.UTF_8));
    Files.setLastModifiedTime(report, FileTime.fromMillis(System.currentTimeMillis() - 3_600_000));
    final FileTime before = FragVizSummary.reportTime(wd);
    assertEquals("not written again", before, FragVizSummary.reportTime(wd));

    final Path partial = wd.resolve(FragVizSummary.FILE_NAME + ".partial");
    Files.write(partial, "this run's".getBytes(StandardCharsets.UTF_8));
    Files.move(partial, report, StandardCopyOption.REPLACE_EXISTING);

    assertNotEquals(before, FragVizSummary.reportTime(wd));
  }
}
