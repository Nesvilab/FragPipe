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

import java.util.Optional;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Network;

/**
 * How FragPipe's update package download ({@code FragpipeUpdater.download}) treats what
 * {@link Network} answered. MSFragger, IonQuant and diaTracer come with FragPipe; nothing downloads
 * or updates them.
 */
public final class UpdateServer {

  private UpdateServer() {
  }

  /**
   * What {@link Network} answered, or an exception naming the edition when it answered empty, as it
   * does without remote services. Thrown rather than returned as null or false, which already mean
   * the user cancelled, so the caller's error handling shows it.
   */
  public static <T> T require(Optional<T> answer) {
    return answer.orElseThrow(() -> new IllegalStateException(
        Edition.CURRENT.programTitle() + " does not contact the update server."));
  }
}
