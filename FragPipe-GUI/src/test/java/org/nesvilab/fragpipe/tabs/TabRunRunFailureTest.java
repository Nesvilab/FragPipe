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
import static org.junit.Assert.assertTrue;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessagePrintToConsole;

/**
 * A run of the Run tab that throws while it is configured. The bus only logs what its subscribers
 * throw, so a headless run, which waits until its run is done, would wait forever: it must get a
 * code to exit with instead.
 */
public class TabRunRunFailureTest {

  private final List<String> consoleLines = Collections.synchronizedList(new ArrayList<>());
  private boolean wasHeadless;

  @Subscribe
  public void on(MessagePrintToConsole m) {
    consoleLines.add(m.text);
  }

  @Before
  public void setUp() {
    wasHeadless = Fragpipe.headless;
    Bus.register(this);
  }

  @After
  public void tearDown() {
    Bus.unregister(this);
    Fragpipe.headless = wasHeadless;
  }

  @Test
  public void aHeadlessRunThatThrowsGetsACodeToExitWith() {
    Fragpipe.headless = true;

    final int code = TabRun.runReportingFailure(() -> {
      throw new IllegalStateException("could not delete a file");
    }, null);

    assertEquals(1, code);
    assertTrue("the console must say why the run failed: " + consoleLines,
        consoleLines.stream().anyMatch(line -> line.contains("could not delete a file")));
  }
}
