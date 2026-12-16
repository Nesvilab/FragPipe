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

import static org.nesvilab.fragpipe.messages.EngineNotes.NA;

import java.util.StringJoiner;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;

/**
 * What the Config tab found out about FragNovo: its version and its license, from its {@code -V} and,
 * for a commercial build, its {@code --license}
 * ({@link org.nesvilab.fragpipe.tools.probe.RustProbe RustProbe}), or why it could not. Unless
 * {@link #isValid()}, the de novo panel is greyed out for a local run, and a run with de novo
 * sequencing that starts FragNovo on this computer is refused, which a run on the server does only for
 * some steps; {@link #problem()} says why. Like the other tools' notes, it keeps its state in static
 * fields.
 */
public class NoteConfigFragNovo implements INoteConfig {

  public static String path;
  public static String version;
  public static String license;
  public static String customer;
  public static String mode;
  public static String expiryDate;
  /** Whether the tool accepts its own license: an academic build always does. */
  public static boolean isValid;
  /** What the tool said about its license, or null when it said nothing. */
  public static String licenseMessage;
  public static boolean isUnsupportedPlatform;
  public static Throwable ex;

  public NoteConfigFragNovo(String path, String version, String license, String customer, String mode, String expiryDate,
      boolean isValid, String licenseMessage, Throwable ex) {
    NoteConfigFragNovo.path = path;
    NoteConfigFragNovo.version = version;
    NoteConfigFragNovo.license = license;
    NoteConfigFragNovo.customer = customer;
    NoteConfigFragNovo.mode = mode;
    NoteConfigFragNovo.expiryDate = expiryDate;
    NoteConfigFragNovo.isValid = isValid;
    NoteConfigFragNovo.licenseMessage = licenseMessage;
    // The fields are static, so a flag left over from an earlier post would be read as this one's.
    NoteConfigFragNovo.isUnsupportedPlatform = false;
    NoteConfigFragNovo.ex = EngineNotes.orMissing("FragNovo", path, version, ex);
  }

  /** What the probe of the binary at {@code path} reported. */
  public NoteConfigFragNovo(String path, Version v) {
    this(path, v.version.toString(), v.license, v.customer, v.mode, v.expiryDate, v.isValid, v.licenseMessage, null);
  }

  /** Why the binary at {@code path} could not be probed. */
  public NoteConfigFragNovo(String path, Throwable ex) {
    this(path, NA, NA, NA, NA, NA, false, null, ex);
  }

  /**
   * FragNovo has no build for this OS (macOS): the installation is not broken, so this state carries no
   * exception and is not reported as a configuration error.
   */
  public static NoteConfigFragNovo unsupportedPlatform() {
    final NoteConfigFragNovo note = new NoteConfigFragNovo(NA, NA, NA, NA, NA, NA, false, null, null);
    NoteConfigFragNovo.isUnsupportedPlatform = true;
    NoteConfigFragNovo.ex = null; // the constructor supplies a generic one when path and version are N/A
    return note;
  }

  @Override
  public boolean isValid() {
    return problem() == null;
  }

  /** Why FragNovo cannot be used in this edition, or null when it can. */
  public String problem() {
    return EngineNotes.problem(Edition.CURRENT, "FragNovo", isUnsupportedPlatform, ex, path, version, license, isValid,
        licenseMessage);
  }

  /** What FragNovo reported about its version and license, for the Config tab's version line. */
  public ToolVersionInfo versionInfo() {
    return new ToolVersionInfo("FragNovo", version, license, customer, mode, expiryDate, isValid);
  }

  @Override
  public String toString() {
    return new StringJoiner(", ", NoteConfigFragNovo.class.getSimpleName() + "[", "]")
        .add("path='" + path + "'")
        .add("version='" + version + "'")
        .add("license='" + license + "'")
        .add("customer='" + customer + "'")
        .add("mode='" + mode + "'")
        .add("expiryDate='" + expiryDate + "'")
        .add("isValid=" + isValid)
        .add("licenseMessage='" + licenseMessage + "'")
        .add("isUnsupportedPlatform=" + isUnsupportedPlatform)
        .add("validation=" + (ex == null ? "null" : ex.getMessage()))
        .toString();
  }
}
