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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.nio.file.Path;
import java.util.List;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.util.MassOffsetUtils;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

/** Mass offset tables and lists in files and pasted text */
public class MassOffsetsFileTest {

  @Rule
  public TemporaryFolder folder = new TemporaryFolder();

  private static String read(String text, boolean csv) {
    MassOffsetsFile.ReadResult r = MassOffsetsFile.parse(text, csv);
    assertTrue(r.problems.toString(), r.problems.isEmpty());
    return MassOffsetUtils.toListString(r.offsets);
  }

  @Test
  public void readsTheTabSeparatedFormatOfEarlierVersions() {
    // as written by earlier FragPipe versions (4 decimals, comment header)
    String text = "# Mass\tAllowed sites\tDiagnostic ions\tPeptide remainder ions\tFragment remainder ions\n"
        + "0.0000\t\t\t\t\n"
        + "365.1322\tST\t204.08660,366.14000\t203.07937,365.13220\t203.07937\n";
    assertEquals("0.00000(aa=);365.13220(aa=ST_d=204.08660,366.14000_p=203.07937,365.13220_f=203.07937)", read(text, false));
  }

  @Test
  public void readsColumnsByTheirHeaders() {
    String text = "Sites\tMass (Da)\tFragment remainders\n"
        + "STY\t79.96633\t-18.01056 79.96633\n";
    assertEquals("79.96633(aa=STY_f=-18.01056,79.96633)", read(text, false));
  }

  @Test
  public void readsSpreadsheetQuirks() {
    // quotes from Excel, empty leading cells, Windows line ends, shorter rows
    String text = "\t\"79.96633\"\t\"STY\"\r\n\t203.07937\tST\t\"204.08667, 366.13949\"\r\n";
    assertEquals("79.96633(aa=STY);203.07937(aa=ST_d=204.08667,366.13949)", read(text, false));
  }

  @Test
  public void readsCommaSeparatedTables() {
    String text = "Mass,Sites,Diagnostic ions\n203.07937,{N[^P][ST]},\"204.08667, 366.13949\"\n";
    assertEquals("203.07937(aa={N[^P][ST]}_d=204.08667,366.13949)", read(text, true));
  }

  @Test
  public void readsListsOfMasses() {
    MassOffsetsFile.ReadResult r = MassOffsetsFile.parse("0 79.96633, 15.9949/42.0106;\n203.07937\n", false);
    assertTrue(r.massList);
    assertEquals("0.00000(aa=);79.96633(aa=);15.99490(aa=);42.01060(aa=);203.07937(aa=)",
        MassOffsetUtils.toListString(r.offsets));
  }

  @Test
  public void reportsLinesThatAreNotOffsets() {
    MassOffsetsFile.ReadResult r = MassOffsetsFile.parse("100\tST\nabc\tST\n200\tS\t1, x\n", false);
    assertEquals(2, r.offsets.size());
    assertEquals(2, r.problems.size());
    assertTrue(r.problems.get(0).startsWith("Line 2"));
    assertTrue(r.problems.get(1).startsWith("Line 3"));
  }

  @Test
  public void savedTablesReadBack() throws Exception {
    List<MassOffset> offsets = MassOffsetUtils.parseList("0(aa=);203.07937(aa={N[^P][ST]}_d=204.08667,366.13949_p=0,203.07937_f=203.07937);"
        + "79.96633(aa=STY-_f=-18.01056)");
    for (String name : new String[]{"o.tsv", "o.csv"}) {
      Path path = folder.getRoot().toPath().resolve(name);
      MassOffsetsFile.write(path, offsets);
      MassOffsetsFile.ReadResult r = MassOffsetsFile.read(path);
      assertTrue(r.problems.isEmpty());
      assertFalse(r.massList);
      assertEquals(name, offsets, r.offsets);
    }
    String tsv = MassOffsetsFile.toText(offsets, '\t');
    assertTrue(tsv.startsWith("#Mass (Da)\tSites\t"));
    assertTrue(tsv.contains("203.07937\t{N[^P][ST]}\t204.08667, 366.13949\t0, 203.07937\t203.07937\n"));
  }
}
