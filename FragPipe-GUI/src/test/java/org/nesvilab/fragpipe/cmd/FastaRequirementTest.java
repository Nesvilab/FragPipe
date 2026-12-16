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
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.messages.NoteConfigDatabase;

/**
 * FragNovo reads spectra only and augments a FASTA only when one is given, so a run with FragNovo as
 * the sole tool must start without a FASTA. Every other tool reads it, and a tool nobody has marked
 * as FASTA-free has to keep asking for one.
 */
public class FastaRequirementTest {

  private static final Path WD = Paths.get("wd");

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void noValidatedFastaMeansNoFastaPath() {
    assertNull(FastaRequirement.usableFastaPath(null));
    // What the Database tab posts for an empty box, for a folder such as the default databases
    // folder a fresh install puts there, and for an unreadable file.
    assertNull(FastaRequirement.usableFastaPath(new NoteConfigDatabase()));
  }

  @Test
  public void aValidatedFastaDeletedSinceIsNotUsable() {
    Path gone = tmp.getRoot().toPath().resolve("gone.fasta");
    assertNull(FastaRequirement.usableFastaPath(new NoteConfigDatabase(gone, 10, 5, false, true)));
  }

  @Test
  public void aValidatedFastaIsUsed() throws IOException {
    Path fasta = tmp.newFile("db.fasta").toPath();
    String path = FastaRequirement.usableFastaPath(new NoteConfigDatabase(fasta, 10, 5, false, true));
    assertEquals(fasta.toRealPath(), Paths.get(path).toRealPath());
  }

  @Test
  public void fragNovoAloneNeedsNoFasta() {
    assertFalse(FastaRequirement.isRequired(Arrays.asList(
        new CmdStart(true, WD), new CmdCheckCentroid(true, WD), new CmdDeNovo(true, WD))));
  }

  // diaTracer runs whenever a .d is typed DIA, GPF-DIA or DIA-Lib, and only converts spectra.
  @Test
  public void diaTracerNeedsNoFasta() {
    assertFalse(FastaRequirement.isRequired(Arrays.asList(
        new CmdStart(true, WD), new CmdDiaTracer(true, WD), new CmdDeNovo(true, WD))));
  }

  @Test
  public void anotherEnabledToolNeedsTheFasta() {
    assertTrue(FastaRequirement.isRequired(Arrays.asList(
        new CmdStart(true, WD), new CmdDeNovo(true, WD), new CmdPeptideProphet(true, WD))));
  }

  @Test
  public void disabledToolsDoNotCount() {
    assertFalse(FastaRequirement.isRequired(Arrays.asList(
        new CmdStart(true, WD), new CmdDeNovo(true, WD), new CmdPeptideProphet(false, WD))));
  }

  @Test
  public void aToolNotKnownToWorkWithoutFastaIsAssumedToNeedIt() {
    CmdBase newTool = new CmdBase(true, WD) {
      @Override
      public String getCmdName() {
        return "NewTool";
      }
    };
    assertTrue(FastaRequirement.isRequired(Arrays.asList(new CmdDeNovo(true, WD), newTool)));
  }
}
