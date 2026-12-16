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
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.cmd.CmdDeNovo.Source;
import org.nesvilab.fragpipe.tools.enums.MassTolUnits;
import org.nesvilab.fragpipe.tools.fragspeclib.TrainingFilter;
import org.nesvilab.fragpipe.tools.transferlearning.PredictionServerPanel;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.LoggerFactory;

/**
 * The error a run stops with when a tab explicitly asks for a remote service in an edition without
 * them, and the stop itself. The error is the only thing the user sees, in a dialog or the headless
 * log, so it has to say which edition this is, that the edition runs without remote services, and
 * which setting asked, each by its workflow key.
 *
 * <p>The stop is read where a headless run shows it: {@link SwingUtils#showErrorDialog} logs the
 * message there rather than opening a modal dialog, which would wait for someone to close it.
 */
public class CmdBaseTest {

  private static final String CREDENTIAL_KEY = PredictionServerPanel.PREFIX + PredictionServerPanel.KEY_CREDENTIAL;
  private static final String CREDENTIAL = "Prediction server credential file (" + CREDENTIAL_KEY + ")";
  // Worded as DeNovoPanel words it (DeNovoEditionTest checks that); here it is only an input.
  private static final String FRAGNOVO_CREDENTIAL = "FragNovo credential file (fragnovo.credential)";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final ListAppender<ILoggingEvent> shown = new ListAppender<>();
  private boolean wasHeadless;

  @Before
  public void showErrorsInTheLog() {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    shown.start();
    swingUtilsLog().addAppender(shown);
  }

  @After
  public void restore() {
    swingUtilsLog().detachAppender(shown);
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void aCredentialFileIsARequestNamedByItsWorkflowKey() {
    assertEquals(Collections.singletonList(CREDENTIAL),
        CmdBase.credentialRequest("Prediction server", CREDENTIAL_KEY, "server.key"));
  }

  @Test
  public void aBlankCredentialFileIsNoRequest() {
    for (String blank : new String[] {"", "  ", null}) {
      assertEquals(Collections.emptyList(), CmdBase.credentialRequest("Prediction server", CREDENTIAL_KEY, blank));
    }
  }

  @Test
  public void theMessageSaysTheEditionRunsWithoutRemoteServices() {
    final String message = CmdBase.remoteRequestsMessage(Edition.FRAGPIPEPLUS, Collections.singletonList(CREDENTIAL));
    assertTrue(message, message.startsWith("FragPipePlus runs without remote services"));
  }

  @Test
  public void theMessageNamesEverySettingThatAsked() {
    final String message = CmdBase.remoteRequestsMessage(Edition.FRAGPIPEPLUS, Arrays.asList(CREDENTIAL, FRAGNOVO_CREDENTIAL));
    assertTrue(message, message.contains(CREDENTIAL));
    assertTrue(message, message.contains(FRAGNOVO_CREDENTIAL));
  }

  @Test
  public void theMessageSaysWhereTheSettingCameFrom() {
    // the controls are hidden in that edition, so the value came from a workflow file or the UI cache
    final String message = CmdBase.remoteRequestsMessage(Edition.FRAGPIPEPLUS, Collections.singletonList(FRAGNOVO_CREDENTIAL));
    assertTrue(message, message.contains("workflow file"));
    assertTrue(message, message.contains("fragpipe-ui.cache"));
  }

  @Test
  public void theMessageTakesItsTitleFromTheEdition() {
    // never shown in FragPipe, which allows remote services, but the title must not be hardcoded
    final String message = CmdBase.remoteRequestsMessage(Edition.FRAGPIPE, Collections.singletonList(CREDENTIAL));
    assertTrue(message, message.startsWith("FragPipe runs without remote services"));
  }

  @Test
  public void aRunThatAsksForNothingIsNotStopped() {
    assertFalse(new CmdDeNovo(true, wd()).refuseRemoteRequests(null, Collections.emptyList()));
    assertEquals(Collections.emptyList(), errorsShown());
  }

  @Test
  public void aRunThatAsksIsStoppedWithTheMessage() {
    final List<String> requests = Arrays.asList(CREDENTIAL, FRAGNOVO_CREDENTIAL);
    assertTrue(new CmdDeNovo(true, wd()).refuseRemoteRequests(null, requests));
    assertEquals(Collections.singletonList(theMessage(requests)), errorsShown());
  }

  /** No DDA file, no installed model and no calibration file: its own first check would stop it too. */
  @Test
  public void aFragNovoRunStopsOnARequestBeforeAnyCheckOfItsOwn() {
    final CmdDeNovo cmd = new CmdDeNovo(true, wd());
    final List<String> requests = Collections.singletonList(FRAGNOVO_CREDENTIAL);
    assertFalse(cmd.configure(null, wd(), true, null, "", requests, Collections.emptyList(), Source.FINE_TUNE_AND_PREDICT,
        50, 0, 1, true, "", "", "", "DDA", 3600, 0.85f, "", "rev_", false, 1, 20, MassTolUnits.PPM, 7, 50,
        null));
    assertEquals(Collections.singletonList(theMessage(requests)), errorsShown());
    assertThrows(IllegalStateException.class, cmd::getBuilderDescriptor);
  }

  /**
   * Training with no library named and the Empirical Library step off, so no empirical
   * spectral library to train on: a check of its own would stop it too.
   */
  @Test
  public void aTransferLearningRunStopsOnARequestBeforeAnyCheckOfItsOwn() {
    final CmdTransferLearning cmd = new CmdTransferLearning(true, wd());
    final List<String> requests = Collections.singletonList(CREDENTIAL);
    assertFalse(cmd.configure(null, false, 8, 1, Collections.emptyMap(), true, "", requests,
        true, false, false, "", TrainingFilter.DEFAULT, "", "", "tsv", "", List.of(), false, 0, 2, 4, 300, 1800, "QE", 30, "", false, "", "", "", "rev_",
        new LibraryMeta(Collections.emptyMap()), false, null, null));
    assertEquals(Collections.singletonList(theMessage(requests)), errorsShown());
    assertThrows(IllegalStateException.class, cmd::getBuilderDescriptor);
  }

  private Path wd() {
    return tmp.getRoot().toPath();
  }

  /** The stop's message as a headless run logs it. */
  private static String theMessage(List<String> requests) {
    return SwingUtils.stripHtml(CmdBase.remoteRequestsMessage(Edition.CURRENT, requests));
  }

  private List<String> errorsShown() {
    return shown.list.stream().filter(e -> e.getLevel() == Level.ERROR)
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.toList());
  }

  private static Logger swingUtilsLog() {
    return (Logger) LoggerFactory.getLogger(SwingUtils.class);
  }
}
