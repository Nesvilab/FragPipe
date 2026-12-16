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

package org.nesvilab.fragpipe.tools.probe;

import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * What a licensed tool said about its license, read from what it printed. MSFragger, IonQuant,
 * diaTracer, FragDIA, FragNovo and FragCast print the same sentences: one of
 * <pre>
 *   The license (&lt;file&gt;) is valid. Customer: C. Mode: M. Expiry date: yyyy-MM-dd.
 *   The license (&lt;file&gt;) is corrupted. Customer: C. Mode: M. Expiry date: yyyy-MM-dd.
 *   The license (&lt;file&gt;) is not valid for this product. Customer: C. Mode: M. Expiry date: yyyy-MM-dd.
 *   The license (&lt;file&gt;) has expired. Customer: C. Mode: M. Expiry date: yyyy-MM-dd. Contact Fragmatics ...
 *   No license file found. Contact Fragmatics to get a license.
 *   Error in verifying license: &lt;reason&gt;
 * </pre>
 * Each is found with {@code contains}, not by how the line starts or ends: the verdict is followed by
 * the customer, mode and expiry date, and FragDIA and FragCast put something before the sentence.
 * They log a valid license at INFO, after a timestamp and a level, and print any other sentence as
 * their fatal error, after {@code error: }. The first line that says anything about the license
 * decides.
 */
public final class LicenseOutput {

  static final String LICENSE = "The license (";
  static final String VALID = " is valid.";
  static final String CORRUPTED = " is corrupted.";
  static final String WRONG_PRODUCT = " is not valid for this product.";
  static final String EXPIRED = " has expired.";
  /** What the tools print when they find no license file, and what FragPipe says when it finds none to give them. */
  public static final String NOT_FOUND = "No license file found.";
  static final String VERIFICATION_ERROR = "Error in verifying license:";
  /** What a field the tool did not print is shown as. */
  public static final String NA = "N/A";

  /** The terms, separated as the tools write them; a dot inside the customer's name is kept. */
  private static final Pattern TERMS = Pattern.compile(
      "Customer: (.*?)\\. Mode: (.*?)\\. Expiry date: (\\d{4}-\\d{2}-\\d{2})");
  /** Each term on its own, for a sentence that lacks one of the others. */
  private static final Pattern CUSTOMER = Pattern.compile("Customer: ([^.]+)\\.");
  private static final Pattern MODE = Pattern.compile("Mode: ([^.]+)\\.");
  private static final Pattern EXPIRY_DATE = Pattern.compile("Expiry date: (\\d{4}-\\d{2}-\\d{2})");

  public enum Verdict {
    /** The license is valid for the tool, and has not expired. */
    VALID,
    /** The license's signature does not verify. */
    CORRUPTED,
    /** The license is for other products. */
    WRONG_PRODUCT,
    /** The license has expired. */
    EXPIRED,
    /** "The license (" without a verdict this parser knows: not taken as valid. */
    UNKNOWN,
    /** The tool found no license file. */
    NOT_FOUND,
    /** The tool could not read or decode the license file. */
    VERIFICATION_ERROR,
    /** The tool said nothing about a license. */
    NONE
  }

  public final Verdict verdict;
  /** The customer the license names, or {@link #NA}. */
  public final String customer;
  /** The license's mode, or {@link #NA}. */
  public final String mode;
  /** The license's expiry date, yyyy-MM-dd, or {@link #NA}. */
  public final String expiryDate;
  /** The sentence that decided, from its first word on, or null for {@link Verdict#NONE}. */
  public final String message;

  LicenseOutput(Verdict verdict, String customer, String mode, String expiryDate, String message) {
    this.verdict = verdict;
    this.customer = customer;
    this.mode = mode;
    this.expiryDate = expiryDate;
    this.message = message;
  }

  /** Whether the tool accepted its license. */
  public boolean isValid() {
    return verdict == Verdict.VALID;
  }

  /**
   * Whether the tool read a license file, and so is a commercial build: it gave a verdict on one, or
   * could not verify it. A tool without a license check prints none of the sentences.
   */
  public boolean readALicense() {
    return verdict != Verdict.NONE && verdict != Verdict.NOT_FOUND;
  }

  /** What {@code lines} say about the license: the first line that says anything decides. */
  public static LicenseOutput parse(Iterable<String> lines) {
    for (String line : lines) {
      int at = line.indexOf(LICENSE);
      if (at >= 0) {
        return ofLicenseSentence(line.substring(at).strip());
      }
      at = line.indexOf(NOT_FOUND);
      if (at >= 0) {
        return new LicenseOutput(Verdict.NOT_FOUND, NA, NA, NA, line.substring(at).strip());
      }
      at = line.indexOf(VERIFICATION_ERROR);
      if (at >= 0) {
        return new LicenseOutput(Verdict.VERIFICATION_ERROR, NA, NA, NA, line.substring(at).strip());
      }
    }
    return new LicenseOutput(Verdict.NONE, NA, NA, NA, null);
  }

  /** "The license (...) ...": a verdict that is not plainly "is valid." is no valid license. */
  private static LicenseOutput ofLicenseSentence(String sentence) {
    final Verdict verdict;
    if (sentence.contains(CORRUPTED)) {
      verdict = Verdict.CORRUPTED;
    } else if (sentence.contains(WRONG_PRODUCT)) {
      verdict = Verdict.WRONG_PRODUCT;
    } else if (sentence.contains(EXPIRED)) {
      verdict = Verdict.EXPIRED;
    } else if (sentence.contains(VALID)) {
      verdict = Verdict.VALID;
    } else {
      verdict = Verdict.UNKNOWN;
    }
    final Matcher terms = TERMS.matcher(sentence);
    if (terms.find()) {
      return new LicenseOutput(verdict, terms.group(1), terms.group(2), terms.group(3), sentence);
    }
    return new LicenseOutput(verdict, find(CUSTOMER, sentence), find(MODE, sentence), find(EXPIRY_DATE, sentence),
        sentence);
  }

  private static String find(Pattern pattern, String sentence) {
    final Matcher m = pattern.matcher(sentence);
    return m.find() ? m.group(1) : NA;
  }

  @Override
  public String toString() {
    return verdict + (message == null ? "" : ": " + message);
  }
}
