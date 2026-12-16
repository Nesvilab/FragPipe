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
import static org.junit.Assert.assertTrue;

import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.FragpipeRun.DiaLibraryFormats;

/**
 * Which engine a run quantifies with, FragDIA, which FragSpecLib's {@code --format both} follows,
 * or DIA-NN, and the format the predicted library is written in then
 * ({@link FragpipeRun.DiaLibraryFormats}): Parquet for FragDIA, whose footer it reads the digestion
 * rule from, whatever the Predicted Library panel says; TSV for DIA-NN on a prediction
 * server, which writes a large Parquet library as several files.
 */
public class FragpipeRunDiaLibraryFormatsTest {

  @Test
  public void fragDiaOnDiaFilesIsAlwaysPredictedParquet() {
    for (String panelFormat : List.of("tsv", "parquet")) {
      for (boolean isLocal : List.of(true, false)) {
        final DiaLibraryFormats formats = DiaLibraryFormats.of(true, false, true, false, panelFormat, isLocal);
        assertTrue(panelFormat, formats.isFragDiaQuant());
        assertFalse(panelFormat, formats.isDiannQuant());
        assertEquals(panelFormat, "parquet", formats.predictedLibraryFormat());
      }
    }
  }

  @Test
  public void diaQuantFilesAloneAreQuantifiedToo() {
    final DiaLibraryFormats formats = DiaLibraryFormats.of(true, false, false, true, "tsv", true);
    assertTrue(formats.isFragDiaQuant());
    assertEquals("parquet", formats.predictedLibraryFormat());
    assertTrue(DiaLibraryFormats.of(false, true, false, true, "tsv", true).isDiannQuant());
  }

  /** FragCast writes one file, which DIA-NN reads in either format: the panel's format is kept. */
  @Test
  public void diannKeepsThePanelsFormatFromFragCast() {
    for (String panelFormat : List.of("tsv", "parquet")) {
      final DiaLibraryFormats formats = DiaLibraryFormats.of(false, true, true, true, panelFormat, true);
      assertFalse(formats.isFragDiaQuant());
      assertTrue(formats.isDiannQuant());
      assertEquals(panelFormat, formats.predictedLibraryFormat());
    }
  }

  /** A prediction server appends every chunk to one TSV, but leaves Parquet chunks apart. */
  @Test
  public void diannIsPredictedTsvOnAServer() {
    for (String panelFormat : List.of("tsv", "parquet")) {
      final DiaLibraryFormats formats = DiaLibraryFormats.of(false, true, true, false, panelFormat, false);
      assertTrue(formats.isDiannQuant());
      assertEquals(panelFormat, "tsv", formats.predictedLibraryFormat());
    }
  }

  /** No DIA quantification, so nothing reads the library: the panel's format is kept. */
  @Test
  public void withoutAnEngineThePanelsFormatIsKept() {
    final DiaLibraryFormats formats = DiaLibraryFormats.of(false, false, true, true, "parquet", false);
    assertFalse(formats.isFragDiaQuant());
    assertFalse(formats.isDiannQuant());
    assertEquals("parquet", formats.predictedLibraryFormat());
  }

  /** FragDIA and DIA-NN read only DIA and DIA-Quant files, so with none neither runs. */
  @Test
  public void anEngineWithoutDiaFilesDoesNotQuantify() {
    final DiaLibraryFormats fragDia = DiaLibraryFormats.of(true, false, false, false, "tsv", false);
    assertFalse(fragDia.isFragDiaQuant());
    assertEquals("tsv", fragDia.predictedLibraryFormat());
    final DiaLibraryFormats diann = DiaLibraryFormats.of(false, true, false, false, "parquet", false);
    assertFalse(diann.isDiannQuant());
    assertEquals("parquet", diann.predictedLibraryFormat());
  }
}
