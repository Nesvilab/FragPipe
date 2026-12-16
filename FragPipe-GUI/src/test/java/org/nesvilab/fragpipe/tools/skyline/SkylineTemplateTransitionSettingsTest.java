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

package org.nesvilab.fragpipe.tools.skyline;

import static org.junit.Assert.assertEquals;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import javax.xml.parsers.DocumentBuilderFactory;
import org.junit.Assume;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.api.PropsFile;
import org.w3c.dom.Element;
import org.w3c.dom.Node;

/**
 * Skyline reads the children of transition_settings in one order (TransitionSettings.ReadXml in pwiz): prediction,
 * filter, ion_mobility_filtering, libraries, integration, instrument, transition_full_scan. A child out of that order
 * makes Skyline refuse the whole template ("The file contains an error on line ..."), so the template FragPipe writes
 * for compensation-voltage (FAIMS) data puts ion_mobility_filtering before transition_full_scan.
 */
public class SkylineTemplateTransitionSettingsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void ionMobilityFilteringComesBeforeTheFullScanSettings() throws Exception {
    assertEquals(Arrays.asList("ion_mobility_filtering", "transition_full_scan"), transitionSettings(true));
  }

  @Test
  public void withoutCompensationVoltagesOnlyTheFullScanSettingsAreWritten() throws Exception {
    assertEquals(Collections.singletonList("transition_full_scan"), transitionSettings(false));
  }

  /** The children of transition_settings, in order, in the template WriteSkylineTemplate writes for LFQ-MBR. */
  private List<String> transitionSettings(boolean hasCv) throws Exception {
    Path workflow = Paths.get("..", "workflows", "LFQ-MBR.workflow");
    Assume.assumeTrue("no built-in workflows next to the GUI project", Files.isRegularFile(workflow));
    PropsFile pf = new PropsFile(workflow, "test");
    pf.load();
    Path template = tmp.getRoot().toPath().resolve("skyline_template.xml");
    new WriteSkylineTemplate(template, pf, 0, true, new HashMap<>(), hasCv, "", "centroided", 3, 10.0);

    Element settings = (Element) DocumentBuilderFactory.newInstance().newDocumentBuilder().parse(template.toFile())
        .getElementsByTagName("transition_settings").item(0);
    List<String> children = new ArrayList<>();
    for (Node n = settings.getFirstChild(); n != null; n = n.getNextSibling()) {
      if (n.getNodeType() == Node.ELEMENT_NODE) {
        children.add(n.getNodeName());
      }
    }
    return children;
  }
}
