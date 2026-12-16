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

package org.nesvilab.fragpipe;

public final class NetworkFlags {

  /**
   * Whether FragPipe itself may make outbound Internet calls; follows
   * {@link Edition#allowsRemoteServices()}. The callers below check it before going through
   * {@link Network}, so that when it is off they skip their work entirely:
   * <ul>
   *   <li>Startup remote properties fetch (fragpipe.info)</li>
   *   <li>Update checks for MSFragger, IonQuant, diaTracer</li>
   * </ul>
   * Does not affect browser-launch links or network calls made by bundled external tools.
   *
   * <p>Not declared final so unit tests can toggle it at runtime. Production code should treat it
   * as read-only; non-test code must never assign to it.
   */
  public static boolean ENABLE_NETWORK = Edition.CURRENT.allowsRemoteServices();

  private NetworkFlags() {}
}
