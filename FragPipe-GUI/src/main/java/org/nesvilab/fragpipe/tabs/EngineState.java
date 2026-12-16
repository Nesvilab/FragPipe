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

import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.UnaryOperator;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.exceptions.ValidationException;
import org.nesvilab.fragpipe.messages.ToolVersionInfo;
import org.nesvilab.utils.StringUtils;

/**
 * What the Config tab shows for one engine, MSFragger, IonQuant, diaTracer, FragDIA, FragNovo or FragCast, on its tile:
 * how it stands ({@link Kind}, which picks the icon), the words beside its name ({@link #status}: its version, or what
 * is wrong), the line of a commercial license ({@link #licenseLine}), and the tooltip ({@link #tooltip}). Also what the
 * title row of the Engines section sums up over the six ({@link #summary}). Pure, so that both editions are testable
 * without a display.
 */
final class EngineState {

  /** How the engine stands, which picks the tile's icon. */
  enum Kind {
    /** Not checked yet: the tab was just built. */
    CHECKING,
    /** Found, recent enough, with a license the edition accepts and the engine accepts: a run can use it. */
    OK,
    /** Not found, unusable, too old, or its license is invalid. */
    ERROR,
    /** Usable, but the edition refuses its license: FragPipePlus and an academic build. */
    REFUSED,
    /** No build for this OS. Not counted among the engines on this computer. */
    UNSUPPORTED
  }

  static final String CHECKING_STATUS = "Checking…";
  static final String UNSUPPORTED_STATUS = "Windows and Linux only";
  /** Between a version and what is wrong with it, and between the parts of the title row and the license line. */
  static final String DASH = " — ";
  static final String DOT = " · ";

  final String name;
  final Kind kind;
  /** Beside the engine's name: its version, or what is wrong. */
  final String status;
  /** For a commercial license, "Licensed to X · expires Y"; otherwise null. */
  final String licenseLine;
  /** The tile's tooltip, plain text with one item a line: the binary, the license's terms, the full error. */
  final String tooltip;
  /** The license the engine reported, as it reported it, or null when it reported none. */
  final String license;

  private EngineState(String name, Kind kind, String status, String licenseLine, String tooltip, String license) {
    this.name = name;
    this.kind = kind;
    this.status = status;
    this.licenseLine = licenseLine;
    this.tooltip = tooltip;
    this.license = license;
  }

  /** The engine {@code name} before the tab has heard about it. */
  static EngineState checking(String name) {
    return new EngineState(name, Kind.CHECKING, CHECKING_STATUS, null, "", null);
  }

  /** The engine {@code name} has no build for this OS (macOS): no error, and not counted. */
  static EngineState unsupported(String name) {
    return new EngineState(name, Kind.UNSUPPORTED, UNSUPPORTED_STATUS, null,
        name + " is available for Windows and Linux only.", null);
  }

  /**
   * The engine as its config note reports it, in {@code edition}.
   *
   * @param path        the binary, or blank when none was found
   * @param ex          why it could not be used, or null; an {@link EngineProblem} names the status
   * @param tooOld      whether its version is older than {@code minVersion}
   * @param minVersion  the oldest version the tab accepts, or null for an engine without one
   * @param tool        what it reported about its version and license
   * @param withAdvice  what the edition says to do about a problem, added to the message as the balloon shows it
   */
  static EngineState of(Edition edition, String name, String path, Throwable ex, boolean tooOld, String minVersion,
      ToolVersionInfo tool, UnaryOperator<String> withAdvice) {
    final List<String> tip = new ArrayList<>();
    if (!isMissing(path)) {
      tip.add(path.strip());
    }
    if (ex != null) {
      // as the balloon shows it: a validation failure ends with the advice, another error is shown as it is
      tip.add(ex instanceof ValidationException ? withAdvice.apply(message(ex)) : message(ex));
      return new EngineState(name, Kind.ERROR, EngineProblem.statusOf(ex), null, lines(tip), null);
    }

    final String version = tool.version;
    final String license = isMissing(tool.license) ? null : tool.license;
    final String licenseLine = Edition.COMMERCIAL_LICENSE.equals(tool.license)
        ? "Licensed to " + tool.customer + DOT + "expires " + tool.expiryDate : null;
    if (licenseLine != null) {
      tip.add("License: " + Edition.COMMERCIAL_LICENSE + ", to " + tool.customer + ". Mode: " + tool.mode
          + ". Expires on " + tool.expiryDate + ".");
    }

    if (tooOld) {
      tip.add(withAdvice.apply(name + " " + minVersion + " is required."));
      return new EngineState(name, Kind.ERROR, version + DASH + "too old, needs " + minVersion + " or later",
          licenseLine, lines(tip), license);
    }
    final String rejection = edition.licenseRejection(name, tool.license);
    if (!rejection.isEmpty()) {
      tip.add(withAdvice.apply(rejection));
      return new EngineState(name, Kind.REFUSED, version + DASH + "needs a commercial license", licenseLine,
          lines(tip), license);
    }
    if (!tool.isLicenseValid) {
      tip.add("The " + name + " license is not valid.");
      return new EngineState(name, Kind.ERROR, version + DASH + "license invalid", licenseLine, lines(tip), license);
    }
    return new EngineState(name, Kind.OK, version, licenseLine, lines(tip), license);
  }

  /** Whether a run can use the engine. */
  boolean usable() {
    return kind == Kind.OK;
  }

  /** Whether the engine counts among the engines on this computer: all but one without a build for this OS. */
  boolean counted() {
    return kind != Kind.UNSUPPORTED;
  }

  /**
   * The title row of the Engines section: how many of the engines {@link #counted} are {@link #usable}, "6 detected"
   * when all are and "4 of 6 detected" otherwise, then the license they have, over the usable ones only:
   * "Academic license" or "Commercial license" when they all have it, "Mixed licenses" when they differ, and nothing
   * when none is usable or they report none.
   */
  static String summary(Collection<EngineState> engines) {
    int counted = 0;
    int usable = 0;
    final Set<String> licenses = new TreeSet<>();
    for (EngineState e : engines) {
      if (!e.counted()) {
        continue;
      }
      counted++;
      if (e.usable()) {
        usable++;
        licenses.add(Objects.toString(e.license, Edition.NO_LICENSE));
      }
    }
    final String detected = (usable == counted ? String.valueOf(usable) : usable + " of " + counted) + " detected";
    final String license = licenseSummary(licenses);
    return license.isEmpty() ? detected : detected + DOT + license;
  }

  private static String licenseSummary(Set<String> licenses) {
    if (licenses.size() > 1) {
      return "Mixed licenses";
    }
    if (licenses.contains(Edition.ACADEMIC_LICENSE)) {
      return "Academic license";
    }
    if (licenses.contains(Edition.COMMERCIAL_LICENSE)) {
      return "Commercial license";
    }
    return "";
  }

  /** Whether any engine reports the academic license, usable or not: the link to its terms is shown then. */
  static boolean anyAcademic(Collection<EngineState> engines) {
    return engines.stream().anyMatch(e -> Edition.ACADEMIC_LICENSE.equals(e.license));
  }

  private static String message(Throwable ex) {
    return ex.getMessage() == null ? ex.toString() : ex.getMessage();
  }

  private static String lines(List<String> lines) {
    return String.join("\n", lines);
  }

  private static boolean isMissing(String s) {
    return StringUtils.isBlank(s) || s.strip().equalsIgnoreCase(Edition.NO_LICENSE);
  }
}
