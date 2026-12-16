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

import org.nesvilab.fragpipe.exceptions.ValidationException;

/**
 * Why the Config tab found an engine unusable, with the few words its tile shows for it ({@link #status}) beside the
 * full message, which the balloon on the tools folder and the tile's tooltip show. An engine's error that is not one
 * of these, such as a probe that threw, shows on its tile as {@link #COULD_NOT_RUN}.
 */
final class EngineProblem extends ValidationException {

  static final String NOT_FOUND = "Not found";
  static final String PATH_HAS_SPACES = "Path contains spaces";
  static final String UNKNOWN_VERSION = "Unknown version";
  static final String COULD_NOT_RUN = "Could not run";

  /** What the engine's tile shows in place of its version. */
  final String status;

  EngineProblem(String status, String message) {
    super(message);
    this.status = status;
  }

  EngineProblem(String status, String message, Throwable cause) {
    super(message, cause);
    this.status = status;
  }

  /** No binary of the engine was found. */
  static EngineProblem notFound(String message) {
    return new EngineProblem(NOT_FOUND, message);
  }

  /** The file found is not the engine's {@code name}'s jar. */
  static EngineProblem notAJar(String name, String message) {
    return new EngineProblem("Not a valid " + name + " jar", message);
  }

  /** The path to the binary has a space in it, which the engines do not run from. */
  static EngineProblem pathHasSpaces(String path) {
    return new EngineProblem(PATH_HAS_SPACES, "There are spaces in the path: \"" + path + "\"");
  }

  /** The engine ran, but its version could not be read from what it printed. */
  static EngineProblem unknownVersion() {
    return new EngineProblem(UNKNOWN_VERSION, "Could not parse the version.");
  }

  /** The short status of {@code ex} on a tile: its own, or {@link #COULD_NOT_RUN} for any other error. */
  static String statusOf(Throwable ex) {
    return ex instanceof EngineProblem ? ((EngineProblem) ex).status : COULD_NOT_RUN;
  }
}
