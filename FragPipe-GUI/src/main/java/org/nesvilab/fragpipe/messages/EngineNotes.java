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

package org.nesvilab.fragpipe.messages;

import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.exceptions.ValidationException;

/**
 * What the notes of FragDIA, FragNovo and FragCast share: the generic error of a note without a
 * binary or a version, and the one reason a note gives for its tool not being usable, which the
 * tool's greyed-out controls and a refused run show.
 */
final class EngineNotes {

  static final String NA = "N/A";

  private EngineNotes() {
  }

  /** {@code ex}, or a generic error when there is none and {@code path} or {@code version} is missing. */
  static Throwable orMissing(String name, String path, String version, Throwable ex) {
    if (ex != null) {
      return ex;
    }
    return isMissing(path) || isMissing(version) ? new ValidationException(name + " path or version does not exist.") : null;
  }

  /**
   * Why the tool {@code name} cannot be used in {@code edition}, or null when it can: it has no
   * build for this OS, it could not be probed ({@code ex}), the edition refuses its license
   * ({@link Edition#licenseRejection}), or it refuses its own license ({@code licenseMessage} says
   * why).
   */
  static String problem(Edition edition, String name, boolean unsupportedPlatform, Throwable ex, String path,
      String version, String license, boolean isLicenseValid, String licenseMessage) {
    if (unsupportedPlatform) {
      return name + " is available for Windows and Linux only.";
    }
    if (ex != null) {
      return ex.getMessage() == null ? ex.toString() : ex.getMessage();
    }
    if (isMissing(path) || isMissing(version)) {
      return name + " path or version does not exist.";
    }
    final String rejection = edition.licenseRejection(name, license);
    if (!rejection.isEmpty()) {
      return rejection;
    }
    if (!isLicenseValid) {
      return "The " + name + " license is not valid" + (licenseMessage == null || licenseMessage.isBlank()
          ? "." : ": " + licenseMessage.strip());
    }
    return null;
  }

  private static boolean isMissing(String s) {
    return s == null || s.isBlank() || s.strip().equalsIgnoreCase(NA);
  }
}
