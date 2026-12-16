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

package org.nesvilab.fragpipe.api;

import static org.junit.Assert.assertEquals;

import java.util.HashMap;
import java.util.Map;
import org.junit.Test;
import org.nesvilab.fragpipe.FragpipeLocations;

public class FragpipeCacheUtilsTest {

  /**
   * The UI cache and the workflow files are loaded into the UI through these values. Ones saved before FragPipe's
   * own data moved to resources/ may name it in an old tools/ folder.
   */
  @Test
  public void loadedPathToMovedDataNamesItInResources() {
    Map<String, String> loaded = new HashMap<>();
    loaded.put("ptmshepherd.annotation_file", "/opt/no-such-fragpipe-24.1/tools/unimod.obo");
    loaded.put("msfragger.misc.fragger.precursor-mz-lo", "300");

    Map<String, String> ui = FragpipeCacheUtils.translateValuesToUi(loaded);

    assertEquals(FragpipeLocations.get().getDirResources().resolve("unimod/unimod.obo").toString(),
        ui.get("ptmshepherd.annotation_file"));
    assertEquals("300", ui.get("msfragger.misc.fragger.precursor-mz-lo"));
  }
}
