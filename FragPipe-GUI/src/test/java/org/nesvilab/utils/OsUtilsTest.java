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
package org.nesvilab.utils;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import org.junit.Test;

public class OsUtilsTest {

  @Test
  public void windowsCountsAllGroupsOnlyAbove64() {
    // Windows 11 22H2 and later report the processors of both groups of a 2 x 48 computer.
    assertEquals(96, OsUtils.logicalProcessors(true, "96", 48));
    assertEquals(128, OsUtils.logicalProcessors(true, " 128 ", 64));
    // Earlier Windows reports one group, which Java already counts.
    assertEquals(48, OsUtils.logicalProcessors(true, "48", 48));
    // One group with a process affinity: the variable still says 32, Java says 8.
    assertEquals(8, OsUtils.logicalProcessors(true, "32", 8));
    assertEquals(8, OsUtils.logicalProcessors(true, "64", 8));
  }

  @Test
  public void javaCountIsKeptUnderARestriction() {
    // Several groups, but FragPipe runs under an affinity or a job limit that the tools inherit.
    assertEquals(8, OsUtils.logicalProcessors(true, "96", 8));
    assertEquals(8, OsUtils.logicalProcessors(true, "128", 8));
    assertEquals(24, OsUtils.logicalProcessors(true, "96", 24));
  }

  @Test
  public void javaCountIsKeptWithoutAUsableVariable() {
    assertEquals(12, OsUtils.logicalProcessors(true, null, 12));
    assertEquals(12, OsUtils.logicalProcessors(true, "", 12));
    assertEquals(12, OsUtils.logicalProcessors(true, "many", 12));
  }

  @Test
  public void countIsNeverBelowJavas() {
    assertEquals(96, OsUtils.logicalProcessors(true, "72", 96));
  }

  @Test
  public void otherSystemsKeepJavaCount() {
    assertEquals(16, OsUtils.logicalProcessors(false, "96", 16));
  }

  @Test
  public void windows11AndServer2022AndLaterScheduleAllGroups() {
    assertTrue(OsUtils.schedulesAllProcessorGroups("Windows 11", "10.0"));
    assertTrue(OsUtils.schedulesAllProcessorGroups("Windows Server 2022", "10.0"));
    assertTrue(OsUtils.schedulesAllProcessorGroups("Windows Server 2025", "10.0"));
    assertTrue(OsUtils.schedulesAllProcessorGroups("Windows 12", "10.0"));
    assertTrue(OsUtils.schedulesAllProcessorGroups("Windows NT (unknown)", "11.0"));
  }

  @Test
  public void olderWindowsDoesNot() {
    assertFalse(OsUtils.schedulesAllProcessorGroups("Windows 10", "10.0"));
    assertFalse(OsUtils.schedulesAllProcessorGroups("Windows Server 2019", "10.0"));
    assertFalse(OsUtils.schedulesAllProcessorGroups("Windows Server 2016", "10.0"));
    assertFalse(OsUtils.schedulesAllProcessorGroups("Windows 8.1", "6.3"));
    assertFalse(OsUtils.schedulesAllProcessorGroups("Windows 2000", "5.0"));
  }

  @Test
  public void unknownWindows10VersionDoesNot() {
    assertFalse(OsUtils.schedulesAllProcessorGroups("Windows NT (unknown)", "10.1"));
  }

  @Test
  public void otherSystemsDoNot() {
    assertFalse(OsUtils.schedulesAllProcessorGroups("Linux", "6.8.0-45-generic"));
    assertFalse(OsUtils.schedulesAllProcessorGroups("Mac OS X", "14.5"));
    assertFalse(OsUtils.schedulesAllProcessorGroups(null, "10.0"));
    assertFalse(OsUtils.schedulesAllProcessorGroups("Windows 11", null));
    assertFalse(OsUtils.schedulesAllProcessorGroups("Windows 11", ""));
  }
}
