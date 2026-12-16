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

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import java.nio.file.Path;
import java.nio.file.Paths;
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
import org.nesvilab.fragpipe.tabs.ToolsFolder;
import org.slf4j.LoggerFactory;

/**
 * What a headless run says when the Bruker libraries that come with MSFragger are missing for
 * diaTracer: the tools come with the installation and nothing downloads them, so every edition says
 * what it says about its other tool errors, to reinstall. The GUI shows the same advice in a dialog.
 */
public class CmdDiaTracerLibraryAdviceTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  private final ListAppender<ILoggingEvent> logged = new ListAppender<>();
  private boolean wasHeadless;

  @Before
  public void listen() {
    wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    logged.start();
    cmdDiaTracerLog().addAppender(logged);
  }

  @After
  public void stopListening() {
    cmdDiaTracerLog().detachAppender(logged);
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void aMissingExtFolderIsAdvisedOnByReinstalling() {
    assertFalse(configure(null, Paths.get("diaTracer-2.2.1")));

    assertEquals(Collections.singletonList("diaTracer requires native Bruker libraries, which come with MSFragger in its ext/bruker folder. "
            + reinstallAdvice()),
        errorsLogged());
  }

  @Test
  public void aMissingTimsdataLibraryIsAdvisedOnByReinstalling() {
    final Path extBruker = tmp.getRoot().toPath();

    assertFalse(configure(extBruker, Paths.get("diaTracer-2.2.1")));

    final String missing = "diaTracer requires the Bruker timsdata library, but it was not found in " + extBruker + ".";
    assertEquals(Collections.singletonList(missing + " " + reinstallAdvice()), errorsLogged());
  }

  private static boolean configure(Path extLibsBruker, Path binDiaTracer) {
    return new CmdDiaTracer(true, Paths.get("")).configure(null, 8, 4, extLibsBruker, binDiaTracer, false, 0.01f, 3,
        false, 0.1f, 0.3f, 500, Collections.emptyList());
  }

  private static String reinstallAdvice() {
    return "The tools folder of this " + Edition.CURRENT.programTitle() + " installation is " + ToolsFolder.installation()
        + ". Reinstall " + Edition.CURRENT.programTitle() + ".";
  }

  private List<String> errorsLogged() {
    return logged.list.stream().filter(e -> e.getLevel() == Level.ERROR)
        .map(ILoggingEvent::getFormattedMessage).collect(Collectors.toList());
  }

  private static Logger cmdDiaTracerLog() {
    return (Logger) LoggerFactory.getLogger(CmdDiaTracer.class);
  }
}
