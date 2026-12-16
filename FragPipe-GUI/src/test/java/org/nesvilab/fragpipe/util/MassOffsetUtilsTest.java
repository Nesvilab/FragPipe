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

package org.nesvilab.fragpipe.util;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collections;
import java.util.Locale;
import org.junit.Assert;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.tools.fragger.MassOffsetsFile;
import org.nesvilab.fragpipe.util.MassOffsetUtils.MassOffset;

/**
 * Reading and writing detailed mass offsets.
 *
 * <p>A site list is a set of residues, termini, and sequons, so a space in one is always an artifact of how the
 * user's offsets .tsv was written (Excel, a hand-typed column) and never meaningful. It used to be copied verbatim
 * into {@code msfragger.mass_offsets_detailed}, where it made the sites fail to parse at all, silently broadening the
 * offset from those residues to every residue.
 */
public class MassOffsetUtilsTest {

  @Rule
  public TemporaryFolder folder = new TemporaryFolder();

  @Test
  public void trailingSpaceInTheSiteListIsNotDropped() {
    MassOffset offset = new MassOffset("67.98739(aa=ADEFGHIKLNQRSTVWY )");

    Assert.assertEquals("ADEFGHIKLNQRSTVWY", offset.allowedResidues);
    Assert.assertEquals("67.98739(aa=ADEFGHIKLNQRSTVWY)", offset.toString());
  }

  @Test
  public void leadingAndInternalWhitespaceIsStrippedFromTheSiteList() {
    Assert.assertEquals("STY", new MassOffset("79.96633(aa= STY)").allowedResidues);
    Assert.assertEquals("STY", new MassOffset("79.96633(aa=S T\tY)").allowedResidues);
  }

  /** The sites stop at the '_' that separates them from the ion lists, with or without a stray space before it. */
  @Test
  public void siteListStopsAtTheIonListSeparator() {
    MassOffset clean = new MassOffset("365.13220(aa=ST_d=204.08660_p=203.07937_f=203.07937)");
    Assert.assertEquals("ST", clean.allowedResidues);
    Assert.assertArrayEquals(new double[]{204.0866}, clean.diagnosticIons, 1e-4);
    Assert.assertArrayEquals(new double[]{203.07937}, clean.peptideRemainderIons, 1e-4);
    Assert.assertArrayEquals(new double[]{203.07937}, clean.fragmentRemainderIons, 1e-4);

    MassOffset spaced = new MassOffset("365.13220(aa=ST _d=204.08660_p=203.07937_f=203.07937)");
    Assert.assertEquals("ST", spaced.allowedResidues);
    Assert.assertEquals(clean.toString(), spaced.toString());
  }

  @Test
  public void emptyAndAbsentSiteListsStayEmpty() {
    Assert.assertEquals("", new MassOffset("0.00000(aa=)").allowedResidues);
    Assert.assertEquals("", new MassOffset("0.00000(aa= )").allowedResidues);
    // old format, from a workflow file written before site lists existed
    Assert.assertEquals("", new MassOffset("203.07937").allowedResidues);
  }

  /** The offset editor hands its site cell straight to the 5-arg constructor. */
  @Test
  public void siteListFromTheEditTableIsNormalized() {
    MassOffset offset = new MassOffset(67.98739, " ADEF ", new double[0], new double[0], new double[0]);

    Assert.assertEquals("ADEF", offset.allowedResidues);
    Assert.assertEquals("67.98739(aa=ADEF)", offset.toString());
  }

  /**
   * The whole path a user hits: a .tsv whose sites column has a trailing space must not put that space into
   * {@code msfragger.mass_offsets_detailed}.
   */
  @Test
  public void readingAFileStripsWhitespaceFromTheSitesColumn() throws IOException {
    Path tsv = folder.newFile("offsets.tsv").toPath();
    Files.write(tsv, ("# Mass\tAllowed sites\tDiagnostic ions\tPeptide remainders\tFragment remainders\n"
        + "0.0\t\t\t\t\n"
        + "67.98739\tADEFGHIKLNQRSTVWY \t\t\t\n").getBytes(StandardCharsets.UTF_8));

    String offsets = MassOffsetUtils.toListString(MassOffsetsFile.read(tsv).offsets);

    Assert.assertEquals("0.00000(aa=);67.98739(aa=ADEFGHIKLNQRSTVWY)", offsets);
  }

  /** Sequons are read brace-aware, like MSFragger does: '_', '(' and ')' inside a regex do not end the sites. */
  @Test
  public void sequonsMayContainFieldSeparators() {
    MassOffset group = new MassOffset("100.00000(aa={[A-Z](T)P[A-Z]P}_d=204.08667_f=0.00000)");
    Assert.assertEquals("{[A-Z](T)P[A-Z]P}", group.allowedResidues);
    Assert.assertArrayEquals(new double[]{204.08667}, group.diagnosticIons, 1e-4);
    Assert.assertArrayEquals(new double[]{0}, group.fragmentRemainderIons, 0);

    MassOffset noIons = new MassOffset("100.00000(aa={[A-Z](T)P[A-Z]P})");
    Assert.assertEquals("{[A-Z](T)P[A-Z]P}", noIons.allowedResidues);
    Assert.assertEquals(0, noIons.diagnosticIons.length);

    // a regex containing "d=" or "_p=" must not be read as an ion list
    MassOffset tricky = new MassOffset("50.00000(aa=ST{N_d=[^P](S)}_p=0.00000)");
    Assert.assertEquals("ST{N_d=[^P](S)}", tricky.allowedResidues);
    Assert.assertEquals(0, tricky.diagnosticIons.length);
    Assert.assertArrayEquals(new double[]{0}, tricky.peptideRemainderIons, 0);
    Assert.assertEquals(tricky, new MassOffset(tricky.toString()));

    MassOffset quantifier = new MassOffset("10.00000(aa={C[^C]{0,2}C})");
    Assert.assertEquals("{C[^C]{0,2}C}", quantifier.allowedResidues);
  }

  @Test
  public void glycanOffsetsAsShippedRoundTrip() {
    MassOffset o = new MassOffset("892.3172(aa={N[^P][ST]}_d=186.07609,168.06553_p=0.0,203.07937,406.15874_f=203.07937)");
    Assert.assertEquals(892.3172, o.mass, 1e-4);
    Assert.assertEquals("{N[^P][ST]}", o.allowedResidues);
    Assert.assertEquals(3, o.peptideRemainderIons.length);
    Assert.assertEquals("892.31720(aa={N[^P][ST]}_d=186.07609,168.06553_p=0.00000,203.07937,406.15874_f=203.07937)", o.toString());
    Assert.assertEquals(o, new MassOffset(o.toString()));
  }

  /** MSFragger reads '.' as the decimal separator, whatever the system locale */
  @Test
  public void numbersAreWrittenWithADecimalPointInAnyLocale() {
    Locale before = Locale.getDefault();
    try {
      Locale.setDefault(Locale.GERMANY);
      MassOffset o = new MassOffset(79.96633, "STY", new double[]{216.04}, new double[0], new double[]{-18.01056});
      Assert.assertEquals("79.96633(aa=STY_d=216.04000_f=-18.01056)", o.toString());
    } finally {
      Locale.setDefault(before);
    }
  }

  @Test
  public void listsSkipBlankEntries() {
    Assert.assertTrue(MassOffsetUtils.parseList("").isEmpty());
    Assert.assertEquals(2, MassOffsetUtils.parseList("0.00000(aa=);;79.96633(aa=STY);").size());
  }

  @Test
  public void numberListsAcceptCommonSeparators() {
    Assert.assertArrayEquals(new double[]{1, 2, 3, 4, 5}, MassOffsetUtils.parseNumberList("1, 2;3/4 5"), 0);
    Assert.assertNull(MassOffsetUtils.parseNumberList("1, x"));
    Assert.assertEquals(Collections.singletonList("x"), MassOffsetUtils.invalidNumbers("1, x"));
    Assert.assertEquals("203.07937", MassOffsetUtils.formatMass(203.07937));
    Assert.assertEquals("0", MassOffsetUtils.formatMass(-0.0));
  }
}
