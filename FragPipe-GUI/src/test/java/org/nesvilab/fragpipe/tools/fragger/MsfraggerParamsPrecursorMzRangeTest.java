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

package org.nesvilab.fragpipe.tools.fragger;

import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;
import java.util.stream.Collectors;
import org.junit.Test;
import org.nesvilab.fragpipe.api.SearchTypeProp;

/**
 * MSFragger's {@code precursor_mz_range}, which the MSFragger tab writes in place of {@code digest_mass_range}: every
 * template of the tab sets it to 300-1800 Th and none has the mass range, a file without it reads as 300-1800, and a
 * range whose low end is not below its high end stops the run.
 */
public class MsfraggerParamsPrecursorMzRangeTest {

  @Test
  public void everyTemplateSearchesPrecursorsOf300To1800ThAndHasNoMassRange() throws Exception {
    for (SearchTypeProp type : List.of(SearchTypeProp.closed, SearchTypeProp.open, SearchTypeProp.nonspecific,
        SearchTypeProp.offset)) {
      final MsfraggerParams p = MsfraggerParams.getDefault(type);
      assertArrayEquals(type.name(), new double[] {300, 1800}, p.getPrecursorMzRange(), 0);
      final List<String> lines = written(p);
      assertTrue(type.name(), lines.contains("precursor_mz_range = 300.0 1800.0"));
      assertTrue(type.name() + ": " + lines, lines.stream().noneMatch(l -> l.contains("digest_mass_range")));
    }
  }

  /** The parameter goes under the charge settings, as in MSFragger's own parameter files. */
  @Test
  public void theRangeIsWrittenUnderTheChargeSettings() throws Exception {
    final MsfraggerParams p = new MsfraggerParams();
    p.setPrecursorMzRange(new double[] {350.5, 1600});
    final List<String> lines = written(p);
    final int override = lines.indexOf("override_charge = 0");
    assertTrue(lines.toString(), override >= 0);
    assertEquals("precursor_mz_range = 350.5 1600.0", lines.get(override + 1));
    assertArrayEquals(new double[] {350.5, 1600}, p.getPrecursorMzRange(), 0);
  }

  /** A parameter file saved before the range was added reads as MSFragger runs it: 300-1800. */
  @Test
  public void aFileWithoutTheRangeReadsAs300To1800() throws Exception {
    final MsfraggerParams p = new MsfraggerParams();
    p.load(new ByteArrayInputStream("precursor_charge = 1 4\ndigest_mass_range = 500.0 5000.0\n"
        .getBytes(StandardCharsets.UTF_8)), true);
    assertArrayEquals(new double[] {300, 1800}, p.getPrecursorMzRange(), 0);
  }

  /** The spinners stop at 0, but a loaded workflow can set a negative low end, which MSFragger also stops on. */
  @Test
  public void aRangeWhoseLowEndIsNegativeOrNotBelowItsHighEndIsRefused() {
    final MsfraggerParams p = new MsfraggerParams();
    assertNull(p.precursorMzRangeProblem());
    for (double[] range : new double[][] {{1800, 300}, {500, 500}, {-100, 1800}}) {
      p.setPrecursorMzRange(range);
      assertEquals(Arrays.toString(range), "The precursor m/z range on the MSFragger tab is "
              + (int) range[0] + "-" + (int) range[1] + " Th. Its low end must be at least 0 and below its high end.",
          p.precursorMzRangeProblem());
    }
    p.setPrecursorMzRange(new double[] {0, 0.5});
    assertNull(p.precursorMzRangeProblem());
  }

  @Test
  public void theMassRangeIsNoLongerAParameterOfTheTab() {
    assertFalse(MsfraggerParams.PROP_NAMES_SET.contains("digest_mass_range"));
    assertTrue(MsfraggerParams.PROP_NAMES_SET.contains(MsfraggerParams.PROP_precursor_mz_range));
  }

  private static List<String> written(MsfraggerParams p) throws Exception {
    final ByteArrayOutputStream out = new ByteArrayOutputStream();
    p.save(out);
    return Arrays.stream(out.toString(StandardCharsets.UTF_8).split("\\R"))
        .map(l -> l.replaceFirst("\\s*#.*$", "").trim())
        .collect(Collectors.toList());
  }
}
