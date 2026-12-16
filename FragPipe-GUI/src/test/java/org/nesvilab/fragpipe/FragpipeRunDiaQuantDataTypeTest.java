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

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import org.junit.Test;

/**
 * DIA-NN and FragDIA read only files typed DIA or DIA-Quant, so a run with "Run DIA
 * Analysis" checked in the Quant tab and none of those files is warned about before anything
 * runs ({@link FragpipeRun#diaQuantDataTypeWarning}). The DIA panel is greyed out
 * then, so the warning takes the box as checked, not as run.
 */
public class FragpipeRunDiaQuantDataTypeTest {

  private static final List<String> NO_QUANT_TYPES = Arrays.asList("DDA", "DDA+", "DIA-Lib", "GPF-DIA");

  @Test
  public void warnsWithoutDiaFiles() {
    final String message = FragpipeRun.diaQuantDataTypeWarning(true, NO_QUANT_TYPES);
    assertNotNull(message);
    assertTrue(message, message.contains("DIA-Quant") && message.contains("Workflow tab")
        && message.contains("\"Run DIA Analysis\" is checked in the Quant tab")
        && message.contains("uncheck \"Run DIA Analysis\" in the Quant tab"));
  }

  /**
   * The DIA panel is greyed out when this is warned about, so the message must not ask the user to
   * uncheck anything in it. It may ask to uncheck "Run DIA Analysis", which sits above the panel
   * and stays live while checked.
   */
  @Test
  public void doesNotAskToUncheckInTheGreyedOutPanel() {
    final String message = FragpipeRun.diaQuantDataTypeWarning(true, NO_QUANT_TYPES);
    assertFalse(message, message.replace("uncheck \"Run DIA Analysis\"", "").toLowerCase().contains("uncheck"));
  }

  /** The message names no engine: it reads the same under DIA-NN and FragDIA. */
  @Test
  public void doesNotNameTheEngine() {
    final String message = FragpipeRun.diaQuantDataTypeWarning(true, NO_QUANT_TYPES);
    assertFalse(message, message.contains("DIA-NN") || message.contains("FragDIA"));
  }

  @Test
  public void silentWithADiaOrDiaQuantFile() {
    assertNull(FragpipeRun.diaQuantDataTypeWarning(true, Arrays.asList("DDA", "DIA")));
    assertNull(FragpipeRun.diaQuantDataTypeWarning(true, Arrays.asList("DIA-Lib", "DIA-Quant")));
  }

  @Test
  public void silentWhenDiaQuantificationIsOff() {
    assertNull(FragpipeRun.diaQuantDataTypeWarning(false, NO_QUANT_TYPES));
  }

  @Test
  public void silentWithoutInputFiles() {
    assertNull(FragpipeRun.diaQuantDataTypeWarning(true, Collections.emptyList()));
  }
}
