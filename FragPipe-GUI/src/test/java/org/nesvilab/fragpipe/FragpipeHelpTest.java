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
import static org.junit.Assert.assertTrue;

import org.junit.Test;

/**
 * What --help says about --config-tools-folder in each edition: every edition uses the tools folder
 * in its installation, and a run given the flag warns and ignores it.
 */
public class FragpipeHelpTest {

  @Test
  public void everyEditionSaysTheFlagIsIgnored() {
    for (Edition edition : Edition.values()) {
      assertEquals("(ignored) " + edition.programTitle() + " always uses the tools folder in its installation."
              + " A run given this flag warns and ignores it.",
          Fragpipe.configToolsFolderHelp(edition));
    }
  }

  @Test
  public void helpDescribesTheCurrentEdition() {
    final String help = Fragpipe.help();
    assertTrue(help, help.contains("\t--config-tools-folder <string>  # " + Fragpipe.configToolsFolderHelp(Edition.CURRENT) + "\n"));
  }
}
