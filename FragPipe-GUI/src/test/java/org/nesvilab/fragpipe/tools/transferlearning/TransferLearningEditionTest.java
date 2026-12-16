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

package org.nesvilab.fragpipe.tools.transferlearning;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.EditionTextAssert.assertMentionsNoServer;

import java.util.Collections;
import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;

/**
 * What the Transfer Learning and Predicted Library steps make of a prediction
 * server in each edition, checked for both whichever one {@link Edition#CURRENT} selects.
 * FragPipePlus reaches no server: the Config tab's checkbox checked with a credential file is an
 * explicit request the run refuses, naming the setting; should one get past that, it is dropped
 * before any run reads it ({@code Edition.onlyWithRemoteServices}, covered in EditionTest); and the
 * panels' tooltips never point at a server. No panel is built, so none of this needs a display.
 */
public class TransferLearningEditionTest {

  @Test
  public void fragpipeRunsRequestNothingTheyCannotHave() {
    for (boolean useServer : new boolean[]{true, false}) {
      assertEquals(Collections.emptyList(), PredictionServerPanel.remoteRequests(Edition.FRAGPIPE, useServer, "server.key"));
      assertEquals(Collections.emptyList(), PredictionServerPanel.remoteRequests(Edition.FRAGPIPE, useServer, ""));
    }
  }

  @Test
  public void plusRefusesACheckedBoxWithACredentialAsAnExplicitRequest() {
    // left in the UI cache by a FragPipe build, or named in a headless workflow file: the run
    // stops naming the setting rather than quietly running FragCast; CmdBaseTest pins the wording
    final List<String> requests = PredictionServerPanel.remoteRequests(Edition.FRAGPIPEPLUS, true, "server.key");
    assertEquals(requests.toString(), 1, requests.size());
    assertNamesTheCredential(requests.get(0));
  }

  /** FragPipePlus shows no checkbox to uncheck, so a checked one that names no server is not held against the run. */
  @Test
  public void plusRequestsNothingWithoutACredential() {
    assertEquals(Collections.emptyList(), PredictionServerPanel.remoteRequests(Edition.FRAGPIPEPLUS, true, ""));
    assertEquals(Collections.emptyList(), PredictionServerPanel.remoteRequests(Edition.FRAGPIPEPLUS, true, "  "));
    assertEquals(Collections.emptyList(), PredictionServerPanel.remoteRequests(Edition.FRAGPIPEPLUS, true, null));
  }

  /** An unchecked box asks for FragCast, which is what FragPipePlus runs: the credential file kept under it is ignored. */
  @Test
  public void plusRequestsNothingWithTheBoxUnchecked() {
    assertEquals(Collections.emptyList(), PredictionServerPanel.remoteRequests(Edition.FRAGPIPEPLUS, false, "server.key"));
    assertEquals(Collections.emptyList(), PredictionServerPanel.remoteRequests(Edition.FRAGPIPEPLUS, false, ""));
    assertEquals(Collections.emptyList(), PredictionServerPanel.remoteRequests(Edition.FRAGPIPEPLUS, false, null));
  }

  @Test
  public void bothEditionsNameTheLibraryFormats() {
    for (Edition edition : Edition.values()) {
      assertTrue(TransferLearningPanel.libraryTooltip(edition).contains("library.tsv or library.parquet"));
    }
  }

  /** The checkbox selects the server, so it is what the tooltips send a user to, by the name it has in the Config tab. */
  @Test
  public void fragpipeTooltipsNameTheConfigTabsCheckbox() {
    final String checked = "<b>Use an AlphaPeptDeep prediction server</b> is checked in the <b>Config</b> tab.";
    final String library = TransferLearningPanel.libraryTooltip(Edition.FRAGPIPE);
    assertTrue(library, library.contains("A Parquet library needs the local FragCast backend - the run stops if " + checked));
    final String model = PredSpecLibPanel.modelPathTooltip(Edition.FRAGPIPE);
    assertTrue(model, model.contains("or AlphaPeptDeep's when " + checked));
  }

  @Test
  public void plusTooltipsNeverMentionAServer() {
    assertMentionsNoServer(TransferLearningPanel.libraryTooltip(Edition.FRAGPIPEPLUS));
    assertMentionsNoServer(PredSpecLibPanel.modelPathTooltip(Edition.FRAGPIPEPLUS));
  }

  @Test
  public void plusTooltipKeepsWhatTheOptionDoes() {
    assertTrue(PredSpecLibPanel.modelPathTooltip(Edition.FRAGPIPEPLUS).contains("FragCast's pretrained model"));
  }

  /** A credential request is worded like any other (CmdBaseTest); here it has to name the prediction server's key. */
  private static void assertNamesTheCredential(String request) {
    assertTrue(request, request.startsWith("Prediction server "));
    assertTrue(request, request.contains("(" + PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_CREDENTIAL + ")"));
  }
}
