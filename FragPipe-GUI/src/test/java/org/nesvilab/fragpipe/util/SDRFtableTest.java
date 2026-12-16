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

import static org.junit.Assert.assertEquals;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.util.SDRFtable.SDRFtypes;

public class SDRFtableTest {

  @Rule
  public TemporaryFolder tempFolder = new TemporaryFolder();

  /** Each type's characteristics, after source name and organism; non-vertebrates and plants used to fall through. */
  @Test
  public void eachTypeHasItsOwnCharacteristicsOnce() throws Exception {
    assertEquals(Arrays.asList("characteristics[strain/breed]", "characteristics[age]",
            "characteristics[developmental stage]", "characteristics[sex]", "characteristics[individual]"),
        characteristics(SDRFtypes.NonVertebrates));
    assertEquals(Arrays.asList("characteristics[ecotype/cultivar]", "characteristics[age]",
            "characteristics[developmental stage]", "characteristics[individual]"),
        characteristics(SDRFtypes.Plants));
    assertEquals(Collections.singletonList("characteristics[cell line]"), characteristics(SDRFtypes.CellLines));
    for (SDRFtypes type : SDRFtypes.values()) {
      final List<String> header = header(type);
      assertEquals(type + ": " + header, header.size(), new HashSet<>(header).size());
    }
  }

  /** The columns between organism and disease, which the type decides. */
  private List<String> characteristics(SDRFtypes type) throws Exception {
    final List<String> header = header(type);
    return header.subList(header.indexOf("characteristics[organism]") + 1, header.indexOf("characteristics[disease]"));
  }

  private List<String> header(SDRFtypes type) throws Exception {
    final Path path = tempFolder.getRoot().toPath().resolve(type + ".sdrf.tsv");
    new SDRFtable(type, 1, 1, Collections.emptyList()).printTable(path);
    return Arrays.asList(Files.readAllLines(path, StandardCharsets.UTF_8).get(0).split("\t"));
  }
}
