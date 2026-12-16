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
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;

import java.util.Collections;
import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.messages.NoteConfigDiann;

/**
 * FragPipe does not include DIA-NN, so a run that would start DIA-NN without a usable DIA-NN executable is refused
 * before it starts, in the GUI and headless alike. DIA-NN runs when it is the selected engine, "Skip quantification"
 * is not checked, and an input file is typed DIA or DIA-Quant.
 */
public class FragpipeRunDiannRefusalTest {

  private static final String REFUSAL = "DIA-NN is selected in the Quant tab, but no DIA-NN executable is set. "
      + "Download DIA-NN, then set its executable in the Quant tab.";
  private static final String HEADLESS =
      "\nIn a headless run, set it in the workflow file instead: diann.executable-path=<path>";
  private static final List<String> DIA = List.of("DDA", "DIA");
  private static final NoteConfigDiann USABLE = new NoteConfigDiann("/opt/diann/diann-linux", "2.2.0", null, true);
  private static final NoteConfigDiann UNUSABLE = new NoteConfigDiann("/opt/diann/DiaNN.exe", "N/A",
      new ValidationException("The DIA-NN binary file is a windows version"), false);
  private static final NoteConfigDiann MISSING = new NoteConfigDiann("/opt/diann/diann-linux", "N/A",
      new ValidationException("The DIA-NN executable \"/opt/diann/diann-linux\" does not exist or is not a file."),
      false);

  @Test
  public void refusesDiannWhenNoExecutableIsSet() {
    assertEquals(REFUSAL, FragpipeRun.diannNotSetRefusal(true, false, DIA, new NoteConfigDiann(), false));
    assertEquals("before the Quant tab checked any", REFUSAL,
        FragpipeRun.diannNotSetRefusal(true, false, DIA, null, false));
  }

  /** A headless run, which shows no Quant tab, is told how its workflow file sets the executable. */
  @Test
  public void aHeadlessRunIsToldAboutTheWorkflowKey() {
    assertEquals(REFUSAL + HEADLESS, FragpipeRun.diannNotSetRefusal(true, false, DIA, new NoteConfigDiann(), true));
  }

  /**
   * An executable that is set but cannot be used gets a line with the reason, after the same first line. The path is
   * named once: the reason is prefixed with it only when the validation message does not name it.
   */
  @Test
  public void anUnusableExecutableIsNamedWithTheReason() {
    final String reason = "\nReason: The DIA-NN executable \"/opt/diann/DiaNN.exe\" cannot be used: "
        + "The DIA-NN binary file is a windows version";
    assertEquals(REFUSAL + reason, FragpipeRun.diannNotSetRefusal(true, false, DIA, UNUSABLE, false));
    assertEquals(REFUSAL + HEADLESS + reason, FragpipeRun.diannNotSetRefusal(true, false, DIA, UNUSABLE, true));
    assertEquals(REFUSAL + "\nReason: The DIA-NN executable \"/opt/diann/diann-linux\" does not exist or is not a file.",
        FragpipeRun.diannNotSetRefusal(true, false, DIA, MISSING, false));
  }

  @Test
  public void allowsAUsableDiann() {
    assertNull(FragpipeRun.diannNotSetRefusal(true, false, DIA, USABLE, false));
    assertNull(FragpipeRun.diannNotSetRefusal(true, false, List.of("DIA-Quant"), USABLE, true));
  }

  /** DIA-NN does not run, so its executable does not matter. */
  @Test
  public void allowsARunThatDoesNotStartDiann() {
    for (NoteConfigDiann note : new NoteConfigDiann[] {null, new NoteConfigDiann(), UNUSABLE}) {
      assertNull("another engine, or no DIA quantification",
          FragpipeRun.diannNotSetRefusal(false, false, DIA, note, false));
      assertNull("Skip quantification, run FragReporter only",
          FragpipeRun.diannNotSetRefusal(true, true, DIA, note, false));
      assertNull("no input file DIA-NN reads",
          FragpipeRun.diannNotSetRefusal(true, false, List.of("DDA", "GPF-DIA", "DIA-Lib"), note, false));
      assertNull("no input file", FragpipeRun.diannNotSetRefusal(true, false, Collections.emptyList(), note, false));
    }
  }

  @Test
  public void diaQuantInputAloneRunsDiann() {
    assertFalse(FragpipeRun.diannNotSetRefusal(true, false, List.of("DIA-Quant"), null, false).isEmpty());
  }
}
