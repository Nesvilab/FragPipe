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

package org.nesvilab.fragpipe.tools.tmtintegrator;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import org.junit.Test;

/** The reference tag must be in exactly one sample name per subplex, as TMT-Integrator requires. */
public class FindRepeatedRefTagsTest {

  private static List<String> reagentNames(String labelName) {
    return QuantLabel.LABELS.stream().filter(ql -> ql.getName().equals(labelName))
        .findFirst().orElseThrow(AssertionError::new).getReagentNames();
  }

  /** Annotations from alternating channel and sample names. */
  private static List<QuantLabelAnnotation> annotations(String... channelThenSample) {
    List<QuantLabelAnnotation> list = new ArrayList<>();
    for (int i = 0; i < channelThenSample.length; i += 2) {
      list.add(new QuantLabelAnnotation(channelThenSample[i], channelThenSample[i + 1]));
    }
    return list;
  }

  private static Map<String, List<String>> repeated(List<QuantLabelAnnotation> annotations, String labelName,
      String refTag) {
    Map<String, List<QuantLabelAnnotation>> found = TmtiPanel.findRepeatedRefTags(
        annotations, reagentNames(labelName), refTag, labelName.equals("TMT-35"));
    return found.entrySet().stream().collect(Collectors.toMap(Map.Entry::getKey,
        e -> e.getValue().stream().map(QuantLabelAnnotation::getSample).collect(Collectors.toList())));
  }

  @Test
  public void oneBridgePerPlexIsAccepted() {
    assertTrue(repeated(annotations("126", "Bridge1", "127N", "A", "127C", "B"), "TMT-10", "Bridge").isEmpty());
  }

  @Test
  public void twoBridgesInOnePlexAreReported() {
    assertEquals(Map.of("Bridge", List.of("Bridge1", "Bridge2")),
        repeated(annotations("126", "Bridge1", "127N", "Bridge2", "127C", "B"), "TMT-10", "Bridge"));
  }

  @Test
  public void matchingIsCaseSensitiveLikeTmtIntegrator() {
    assertTrue(repeated(annotations("126", "Bridge1", "127N", "bridge2"), "TMT-10", "Bridge").isEmpty());
  }

  @Test
  public void tmt35AcceptsOneTmtproAndOneDeuteratedBridge() {
    // 127D is the first deuterated channel; BridgeD1 also contains Bridge, but is in the other subplex.
    assertTrue(repeated(annotations("126", "Bridge1", "127N", "A", "127D", "BridgeD1", "128ND", "B"),
        "TMT-35", "Bridge").isEmpty());
  }

  @Test
  public void tmt35AnnotationOrderAndChannelCaseDoNotMatter() {
    // IonQuant writes psm.tsv columns in label order and matches channel names ignoring case.
    assertTrue(repeated(annotations("127d", "BridgeD1", "128ND", "B", "126", "Bridge1", "127N", "A"),
        "TMT-35", "Bridge").isEmpty());
  }

  @Test
  public void tmt35ReportsADeuteratedBridgeInATmtproChannel() {
    assertEquals(Map.of("Bridge", List.of("Bridge1", "BridgeD1")),
        repeated(annotations("126", "Bridge1", "127N", "BridgeD1", "127D", "A"), "TMT-35", "Bridge"));
  }

  @Test
  public void hyperplexingChecksEachLabelOnItsOwn() {
    assertTrue(repeated(annotations("light_126", "lightBridge1", "light_127N", "A",
        "medium_126", "mediumBridge1", "medium_127N", "B"), "TMT-10", "Bridge").isEmpty());
    assertEquals(Map.of("lightBridge", List.of("lightBridge1", "lightBridge2")),
        repeated(annotations("light_126", "lightBridge1", "light_127N", "lightBridge2",
            "medium_126", "mediumBridge1", "medium_127N", "B"), "TMT-10", "Bridge"));
  }
}
