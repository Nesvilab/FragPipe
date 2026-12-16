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
import static org.nesvilab.fragpipe.cmd.CmdPercolator.OPT_NO_ANALYTICS;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import org.junit.Test;

/**
 * Percolator 3.7.1 reports usage analytics to its developers unless started with
 * {@code --no-analytics}. FragPipe always passes the switch, in every edition, right after the
 * options the user typed on the Validation tab, and never twice: a user who already typed it keeps
 * the one copy.
 */
public class CmdPercolatorTest {

  @Test
  public void theSwitchIsSpelledAsPercolatorExpects() {
    assertEquals("--no-analytics", OPT_NO_ANALYTICS);
  }

  @Test
  public void analyticsAreSwitchedOffRightAfterTheUsersOptions() {
    assertEquals(Arrays.asList("--only-psms", "--testFDR", "0.01", OPT_NO_ANALYTICS),
        CmdPercolator.freeOptions("--only-psms --testFDR 0.01"));
  }

  @Test
  public void aUserWhoAlreadySwitchedAnalyticsOffIsNotToldTwice() {
    final List<String> options = CmdPercolator.freeOptions(OPT_NO_ANALYTICS + " --only-psms");
    assertEquals(Arrays.asList(OPT_NO_ANALYTICS, "--only-psms"), options);
    assertEquals(1, Collections.frequency(options, OPT_NO_ANALYTICS));
  }

  @Test
  public void analyticsAreSwitchedOffWithNoUserOptionsAtAll() {
    assertEquals(Collections.singletonList(OPT_NO_ANALYTICS), CmdPercolator.freeOptions(""));
    assertEquals(Collections.singletonList(OPT_NO_ANALYTICS), CmdPercolator.freeOptions("   "));
    assertEquals(Collections.singletonList(OPT_NO_ANALYTICS), CmdPercolator.freeOptions(null));
  }
}
