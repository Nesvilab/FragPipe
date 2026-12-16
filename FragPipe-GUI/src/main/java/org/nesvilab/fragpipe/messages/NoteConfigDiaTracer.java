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
import java.util.StringJoiner;

public class NoteConfigDiaTracer implements INoteConfig {

  public static String path;
  public static String version;
  public static String license;
  public static String customer;
  public static String mode;
  public static String expiryDate;
  public static boolean isValid;
  public static boolean isTooOld;
  public static boolean isUnsupportedPlatform;
  public static Throwable ex;

  public NoteConfigDiaTracer(String path, String version, String license, String customer, String mode, String expiryDate, boolean isValid, boolean isTooOld, Throwable ex) {
    NoteConfigDiaTracer.path = path;
    NoteConfigDiaTracer.version = version;
    NoteConfigDiaTracer.license = license;
    NoteConfigDiaTracer.customer = customer;
    NoteConfigDiaTracer.mode = mode;
    NoteConfigDiaTracer.expiryDate = expiryDate;
    NoteConfigDiaTracer.isValid = isValid;
    NoteConfigDiaTracer.isTooOld = isTooOld;
    // These fields are static, so a flag left over from an earlier post would otherwise be read as
    // the state of this one.
    NoteConfigDiaTracer.isUnsupportedPlatform = false;
    // Keep the caller's diagnosis when there is one. Every failure path passes a specific reason
    // (binary missing, not a jar, spaces in the path, version probe failed); replacing it with the
    // generic message below leaves a headless user with nothing to act on.
    NoteConfigDiaTracer.ex = ex != null ? ex
        : (path == null || path.trim().isEmpty() || version.trim().equalsIgnoreCase("n/a")) ? new ValidationException("DiaTracer path or version does not exist.") : null;
  }

  /**
   * diaTracer has no build for this OS (macOS): the installation is not broken, so this state
   * carries no exception and must not be reported as a configuration error.
   */
  public static NoteConfigDiaTracer unsupportedPlatform() {
    NoteConfigDiaTracer note = new NoteConfigDiaTracer("N/A", "N/A", "N/A", "N/A", "N/A", "N/A", false, false, null);
    NoteConfigDiaTracer.isUnsupportedPlatform = true;
    NoteConfigDiaTracer.ex = null; // the constructor supplies a generic one when path/version are N/A
    return note;
  }

  @Override
  public boolean isValid() {
    // see Edition.acceptsLicense
    return ex == null && !isTooOld && isValid && Edition.CURRENT.acceptsLicense(license) && !path.contentEquals("N/A") && !version.contentEquals("N/A");
  }

  /** What this diaTracer reported about its version and license, for the Config tab's version line. */
  public ToolVersionInfo versionInfo() {
    return new ToolVersionInfo("diaTracer", version, license, customer, mode, expiryDate, isValid);
  }

  @Override
  public String toString() {
    return new StringJoiner(", ", NoteConfigDiaTracer.class.getSimpleName() + "[", "]")
        .add("path='" + path + "'")
        .add("version='" + version + "'")
        .add("license='" + license + "'")
        .add("customer='" + customer + "'")
        .add("mode='" + mode + "'")
        .add("expiryDate='" + expiryDate + "'")
        .add("isTooOld=" + isTooOld)
        .add("validation=" + (ex == null ? "null" : ex.getMessage()))
        .toString();
  }
}
