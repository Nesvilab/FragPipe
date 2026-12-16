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

package org.nesvilab.fragpipe.tools.denovo;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.EditionTextAssert.assertMentionsNoServer;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.KEY_CREDENTIAL;
import static org.nesvilab.fragpipe.tools.denovo.DeNovoPanel.PREFIX;

import java.util.Collections;
import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;

/**
 * What a FragNovo run makes of the tab's settings in each edition, checked for both whichever one
 * {@link Edition#CURRENT} selects. FragPipePlus has no FragNovo server: a credential file a workflow
 * or the UI cache loads is an explicit request the run refuses, naming the setting; "Remote server"
 * runs locally; and the tab's text never points at a server. No panel is built, so none of this
 * needs a display.
 */
public class DeNovoEditionTest {

  @Test
  public void fragpipeRunsRequestNothingTheyCannotHave() {
    assertEquals(Collections.emptyList(), DeNovoPanel.remoteRequests(Edition.FRAGPIPE, "fragnovo.key"));
    assertEquals(Collections.emptyList(), DeNovoPanel.remoteRequests(Edition.FRAGPIPE, ""));
  }

  @Test
  public void plusRefusesACredentialAsAnExplicitRequest() {
    // left in the UI cache by a FragPipe build, or named in a workflow file
    final List<String> requests = DeNovoPanel.remoteRequests(Edition.FRAGPIPEPLUS, "fragnovo.key");
    assertEquals(requests.toString(), 1, requests.size());
    assertNamesTheCredential(requests.get(0));
  }

  @Test
  public void plusRequestsNothingWithoutACredential() {
    // "Remote server" alone is not a request, and neither is any source: they all run locally
    assertEquals(Collections.emptyList(), DeNovoPanel.remoteRequests(Edition.FRAGPIPEPLUS, ""));
    assertEquals(Collections.emptyList(), DeNovoPanel.remoteRequests(Edition.FRAGPIPEPLUS, "  "));
    assertEquals(Collections.emptyList(), DeNovoPanel.remoteRequests(Edition.FRAGPIPEPLUS, null));
  }

  @Test
  public void fragpipeTooltipsCoverBothExecutionModes() {
    assertTrue(DeNovoPanel.useRtTooltip(Edition.FRAGPIPE).contains("(remote and local execution)"));
    assertTrue(DeNovoPanel.calFileTooltip(Edition.FRAGPIPE).contains("in remote and local execution alike"));
  }

  @Test
  public void plusTooltipsMentionNoServer() {
    for (String tooltip : new String[] {DeNovoPanel.useRtTooltip(Edition.FRAGPIPEPLUS), DeNovoPanel.calFileTooltip(Edition.FRAGPIPEPLUS)}) {
      assertMentionsNoServer(tooltip);
    }
  }

  @Test
  public void plusTooltipsKeepWhatTheOptionsDo() {
    assertTrue(DeNovoPanel.useRtTooltip(Edition.FRAGPIPEPLUS).contains("Feed calibrated retention time to the model"));
    assertTrue(DeNovoPanel.useRtTooltip(Edition.FRAGPIPEPLUS).contains("Needs an RT calibration file"));
    assertTrue(DeNovoPanel.useRtTooltip(Edition.FRAGPIPEPLUS).contains("the run stops before it starts"));
    assertTrue(DeNovoPanel.calFileTooltip(Edition.FRAGPIPEPLUS).contains("RT calibration file used for prediction and fine-tuning"));
    assertTrue(DeNovoPanel.calFileTooltip(Edition.FRAGPIPEPLUS).contains("_RTcalibration.txt"));
  }

  /** A credential request is worded like any other (CmdBaseTest); here it has to name FragNovo's key. */
  private static void assertNamesTheCredential(String request) {
    assertTrue(request, request.startsWith("FragNovo "));
    assertTrue(request, request.contains("(" + PREFIX + KEY_CREDENTIAL + ")"));
  }
}
