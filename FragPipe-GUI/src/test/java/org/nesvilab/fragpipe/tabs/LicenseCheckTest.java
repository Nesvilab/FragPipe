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

package org.nesvilab.fragpipe.tabs;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertSame;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.Edition.ACADEMIC_LICENSE;
import static org.nesvilab.fragpipe.Edition.COMMERCIAL_LICENSE;
import static org.nesvilab.fragpipe.Edition.NO_LICENSE;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.nio.file.Paths;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.function.UnaryOperator;
import java.util.stream.Collectors;
import javax.swing.JLabel;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessageBalloon;
import org.nesvilab.fragpipe.messages.ToolVersionInfo;
import org.slf4j.LoggerFactory;

/**
 * What the Config tab says about the license of a tool it found, in each edition. FragPipePlus uses
 * only commercially licensed MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast: an
 * academic or unlicensed one is refused ({@code NoteConfig*.isValid()}), and the tab has to say so
 * where the other configuration errors show, a balloon on the tools folder and the log in a headless
 * run, or it reads as if the tool were configured while its own controls are greyed out. The tool's
 * tile says it too ({@link EngineStateTest}). No balloon is drawn here; the test reads the messages
 * that ask for one.
 */
public class LicenseCheckTest {

  private static final String TIP = TabConfig.TIP_MSFRAGGER_BIN;
  private static final String INSTALLATION = Paths.get("", "FragPipePlus", "tools").toAbsolutePath().toString();
  /** What the Config tab of FragPipePlus adds to a tool error when it searched the installation's folder. */
  private static final UnaryOperator<String> ADVICE =
      message -> ToolsFolder.withReinstallAdvice(Edition.FRAGPIPEPLUS, message, INSTALLATION);

  private final List<MessageBalloon> balloons = new CopyOnWriteArrayList<>();
  private final ListAppender<ILoggingEvent> logged = new ListAppender<>();
  private boolean wasHeadless;

  @Subscribe
  public void on(MessageBalloon m) {
    balloons.add(m);
  }

  @Before
  public void listen() {
    wasHeadless = Fragpipe.headless;
    Bus.register(this);
    logged.start();
    licenseCheckLog().addAppender(logged);
  }

  @After
  public void stopListening() {
    licenseCheckLog().detachAppender(logged);
    Bus.unregister(this);
    Fragpipe.headless = wasHeadless;
  }

  /**
   * The refusal also goes where the other configuration errors show: a balloon on the tools folder.
   * It ends as they do, with what the Config tab says to do about it.
   */
  @Test
  public void plusPointsABalloonAtTheToolsFolderWhenItRefusesTheLicense() {
    final ToolVersionInfo tool = msfragger(ACADEMIC_LICENSE);
    final JLabel toolsFolder = new JLabel();

    LicenseCheck.report(Edition.FRAGPIPEPLUS, tool, TIP, toolsFolder, ADVICE);

    assertEquals(balloons.toString(), 1, balloons.size());
    final MessageBalloon balloon = balloons.get(0);
    assertEquals(TIP, balloon.topic);
    assertSame(toolsFolder, balloon.parent);
    assertEquals(Edition.FRAGPIPEPLUS.licenseRejection("MSFragger", ACADEMIC_LICENSE) + " "
        + ToolsFolder.reinstallAdvice(Edition.FRAGPIPEPLUS, INSTALLATION), balloon.html);
    assertTrue("a headless run stops on it, as on the other configuration errors", balloon.exitHeadless);
    assertEquals("the log is for a headless run", Collections.emptyList(), errorsLogged());
  }

  /** A headless run shows no balloon, so the refusal is logged. */
  @Test
  public void plusLogsTheRefusalInAHeadlessRun() {
    Fragpipe.headless = true;

    LicenseCheck.report(Edition.FRAGPIPEPLUS, msfragger(NO_LICENSE), TIP, new JLabel(), ADVICE);

    assertEquals(Collections.singletonList("MSFragger was not configured. "
        + Edition.FRAGPIPEPLUS.licenseRejection("MSFragger", NO_LICENSE) + " "
        + ToolsFolder.reinstallAdvice(Edition.FRAGPIPEPLUS, INSTALLATION)), errorsLogged());
  }

  /**
   * FragDIA, FragNovo and FragCast are needed only by a run that uses them, so their refusal does not
   * stop a headless run: the balloon says so, and the log has a warning rather than an error.
   */
  @Test
  public void aRefusalThatDoesNotStopAHeadlessRunIsAWarning() {
    final ToolVersionInfo tool = new ToolVersionInfo("FragDIA", "0.2.0", ACADEMIC_LICENSE, "N/A", "N/A", "N/A", true);
    final JLabel toolsFolder = new JLabel();

    LicenseCheck.report(Edition.FRAGPIPEPLUS, tool, TabConfig.TIP_FRAGDIA_BIN, toolsFolder, ADVICE, false);

    assertEquals(balloons.toString(), 1, balloons.size());
    final MessageBalloon balloon = balloons.get(0);
    assertSame(toolsFolder, balloon.parent);
    assertEquals(Edition.FRAGPIPEPLUS.licenseRejection("FragDIA", ACADEMIC_LICENSE) + " "
        + ToolsFolder.reinstallAdvice(Edition.FRAGPIPEPLUS, INSTALLATION), balloon.html);
    assertFalse(balloon.exitHeadless);

    Fragpipe.headless = true;
    balloons.clear();
    LicenseCheck.report(Edition.FRAGPIPEPLUS, tool, TabConfig.TIP_FRAGDIA_BIN, toolsFolder, ADVICE, false);
    assertEquals(Collections.emptyList(), errorsLogged());
    assertEquals(Collections.singletonList("FragDIA was not configured. " + balloon.html), logged(Level.WARN));
    assertFalse(balloons.get(0).exitHeadless);
  }

  /**
   * A license the edition accepts closes the tool's balloon, which may still hold an earlier
   * configuration error, and is not logged even in a headless run.
   */
  @Test
  public void aLicenseTheEditionAcceptsClosesTheToolsBalloon() {
    Fragpipe.headless = true;

    assertClosesTheBalloon(Edition.FRAGPIPE, ACADEMIC_LICENSE);
    assertClosesTheBalloon(Edition.FRAGPIPE, NO_LICENSE);
    assertClosesTheBalloon(Edition.FRAGPIPEPLUS, COMMERCIAL_LICENSE);

    assertEquals(Collections.emptyList(), errorsLogged());
  }

  private void assertClosesTheBalloon(Edition edition, String license) {
    balloons.clear();
    final ToolVersionInfo tool = msfragger(license);

    LicenseCheck.report(edition, tool, TIP, new JLabel(), ADVICE);

    final String what = edition + " " + license;
    assertEquals(what + " " + balloons, 1, balloons.size());
    final MessageBalloon balloon = balloons.get(0);
    assertEquals(what, TIP, balloon.topic);
    // a balloon message with nothing to show is how Notifications.tryClose asks for a close
    assertNull(what, balloon.parent);
    assertNull(what, balloon.html);
  }

  private static ToolVersionInfo msfragger(String license) {
    return new ToolVersionInfo("MSFragger", "4.5", license, "N/A", "N/A", "N/A", true);
  }

  private List<String> errorsLogged() {
    return logged(Level.ERROR);
  }

  private List<String> logged(Level level) {
    return logged.list.stream().filter(e -> e.getLevel() == level)
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.toList());
  }

  private static Logger licenseCheckLog() {
    return (Logger) LoggerFactory.getLogger(LicenseCheck.class);
  }
}
