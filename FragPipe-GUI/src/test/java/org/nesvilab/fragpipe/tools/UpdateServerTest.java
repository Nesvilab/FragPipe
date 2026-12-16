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

package org.nesvilab.fragpipe.tools;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.fail;

import java.util.Optional;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;

public class UpdateServerTest {

  private static final String NOT_CONTACTED =
      Edition.CURRENT.programTitle() + " does not contact the update server.";

  @Test
  public void requireNamesTheEditionWhenNetworkSentNothing() {
    try {
      UpdateServer.require(Optional.empty());
      fail("expected an exception naming the edition");
    } catch (IllegalStateException expected) {
      assertEquals(NOT_CONTACTED, expected.getMessage());
    }
  }

  @Test
  public void requireReturnsWhatNetworkAnswered() {
    assertEquals("24.1", UpdateServer.require(Optional.of("24.1")));
  }
}
