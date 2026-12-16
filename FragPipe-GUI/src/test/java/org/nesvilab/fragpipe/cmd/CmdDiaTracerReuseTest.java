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
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.InputLcmsFile;

/**
 * A .d with diaTracer output from an earlier run next to it is not converted again: the run takes
 * the existing _diatracer.mzML in its place, whether diaTracer is on or off, and says so in the log.
 */
public class CmdDiaTracerReuseTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private InputLcmsFile converted;
  private InputLcmsFile toConvert;
  private InputLcmsFile dda;

  @Before
  public void makeInputs() throws IOException {
    converted = new InputLcmsFile(tmp.newFolder("converted.d").toPath(), "exp", null, "DIA");
    Files.write(tmp.getRoot().toPath().resolve("converted_diatracer.mzML"), "<mzML/>".getBytes(StandardCharsets.UTF_8));
    toConvert = new InputLcmsFile(tmp.newFolder("toConvert.d").toPath(), "exp", null, "GPF-DIA");
    dda = new InputLcmsFile(tmp.newFile("dda.mzML").toPath(), "exp", null, "DDA");
  }

  @Test
  public void onlyADotDWithoutOutputIsLeftToConvert() {
    final CmdDiaTracer cmd = new CmdDiaTracer(true, tmp.getRoot().toPath());

    assertEquals(Collections.singletonList(toConvert), cmd.reuseExistingOutput(Arrays.asList(converted, toConvert, dda)));
  }

  @Test
  public void whenDiaTracerRunsEveryDotDItConvertsIsReplacedByItsOutput() {
    final CmdDiaTracer cmd = new CmdDiaTracer(true, tmp.getRoot().toPath());
    cmd.reuseExistingOutput(Arrays.asList(converted, toConvert, dda));

    assertTrue(cmd.isReplacedByOutput(converted));
    assertTrue(cmd.isReplacedByOutput(toConvert));
    assertFalse(cmd.isReplacedByOutput(dda));
  }

  @Test
  public void whenDiaTracerDoesNotRunOnlyADotDWithExistingOutputIsReplaced() {
    final CmdDiaTracer cmd = new CmdDiaTracer(false, tmp.getRoot().toPath());
    cmd.reuseExistingOutput(Arrays.asList(converted, toConvert, dda));

    assertTrue(cmd.isReplacedByOutput(converted));
    assertFalse(cmd.isReplacedByOutput(toConvert));
    assertFalse(cmd.isReplacedByOutput(dda));
  }

  @Test
  public void outputReplacesInputsWhenEveryDotDIsReusedAndDiaTracerDoesNotRun() {
    final CmdDiaTracer cmd = new CmdDiaTracer(true, tmp.getRoot().toPath());
    final boolean leftToConvert = !cmd.reuseExistingOutput(Arrays.asList(converted, dda)).isEmpty();
    cmd.setRun(cmd.isRun() && leftToConvert);

    assertFalse(cmd.isRun());
    assertTrue(cmd.replacesInputs());
  }

  @Test
  public void outputReplacesInputsWhenDiaTracerRuns() {
    final CmdDiaTracer cmd = new CmdDiaTracer(true, tmp.getRoot().toPath());
    cmd.reuseExistingOutput(Arrays.asList(toConvert, dda));

    assertTrue(cmd.replacesInputs());
  }

  @Test
  public void noOutputReplacesInputsWhenNothingIsReusedAndDiaTracerDoesNotRun() {
    final CmdDiaTracer cmd = new CmdDiaTracer(false, tmp.getRoot().toPath());
    cmd.reuseExistingOutput(Arrays.asList(toConvert, dda));

    assertFalse(cmd.replacesInputs());
  }

  @Test
  public void nothingIsReusedBeforeTheInputsAreChecked() {
    final CmdDiaTracer cmd = new CmdDiaTracer(false, tmp.getRoot().toPath());

    assertFalse(cmd.isReplacedByOutput(converted));
  }

  @Test
  public void aDotDThatIsNoLongerReusedIsConvertedAgain() throws IOException {
    final CmdDiaTracer cmd = new CmdDiaTracer(true, tmp.getRoot().toPath());
    cmd.reuseExistingOutput(Arrays.asList(converted, toConvert, dda));
    Files.delete(output("converted"));

    assertEquals(Arrays.asList(converted, toConvert), cmd.reuseExistingOutput(Arrays.asList(converted, toConvert, dda)));
    assertFalse(cmd.isReused(converted));
  }

  @Test
  public void theLogNamesEachReusedOutput() {
    final CmdDiaTracer cmd = new CmdDiaTracer(true, tmp.getRoot().toPath());
    cmd.reuseExistingOutput(Arrays.asList(converted, toConvert, dda));

    assertEquals("diaTracer output from an earlier run is reused (delete a file to run diaTracer on its .d again):\n"
        + "  - " + output("converted") + "\n", cmd.reuseNote());
  }

  @Test
  public void theLogSaysNothingWhenNothingIsReused() {
    final CmdDiaTracer cmd = new CmdDiaTracer(true, tmp.getRoot().toPath());
    cmd.reuseExistingOutput(Arrays.asList(toConvert, dda));

    assertEquals("", cmd.reuseNote());
  }

  private Path output(String name) {
    return tmp.getRoot().toPath().toAbsolutePath().normalize().resolve(name + "_diatracer.mzML");
  }
}
