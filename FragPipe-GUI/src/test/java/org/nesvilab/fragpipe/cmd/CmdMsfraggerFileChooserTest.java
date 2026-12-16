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

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.io.File;
import java.util.function.Predicate;
import javax.swing.filechooser.FileFilter;
import org.junit.Test;

/**
 * The file chooser for LC-MS files hides files FragPipe generates next to the inputs, diaTracer
 * output among them: the .d is loaded instead. mzBIN and _calibrated.mzML files are not loaded
 * however they are added.
 */
public class CmdMsfraggerFileChooserTest {

  private final FileFilter filter = CmdMsfragger.getFileChooserFilter();
  private final Predicate<File> supported = CmdMsfragger.getSupportedFilePredicate();

  @Test
  public void lcmsFilesAreShown() {
    assertTrue(filter.accept(new File("run1.mzML")));
    assertTrue(filter.accept(new File("run1.raw")));
  }

  @Test
  public void lcmsFilesAreLoaded() {
    assertTrue(supported.test(new File("run1.mzML")));
    assertTrue(supported.test(new File("run1.mzXML")));
    assertTrue(supported.test(new File("run1.mgf")));
    assertTrue(supported.test(new File("run1.raw")));
    assertTrue(supported.test(new File("run1.d")));
  }

  @Test
  public void mzBinIsHiddenAndNotLoaded() {
    assertFalse(filter.accept(new File("run1.mzBIN")));
    assertFalse(filter.accept(new File("run1.mzbin")));
    assertFalse(supported.test(new File("run1.mzBIN")));
    assertFalse(filter.getDescription().contains("mzBIN"));
  }

  @Test
  public void calibratedMzmlIsNotLoaded() {
    assertFalse(supported.test(new File("run1_calibrated.mzML")));
    assertFalse(supported.test(new File("run1_CALIBRATED.mzML")));
    assertTrue(supported.test(new File("run1_uncalibrated.mzML")));
  }

  @Test
  public void diaTracerOutputIsHidden() {
    assertFalse(filter.accept(new File("run1_diatracer.mzML")));
    assertFalse(filter.accept(new File("run1_DIATRACER.mzML")));
  }

  @Test
  public void calibratedFilesStayHidden() {
    assertFalse(filter.accept(new File("run1_calibrated.mzML")));
    assertFalse(filter.accept(new File("run1_uncalibrated.mzML")));
  }
}
