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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.tools.probe.LicenseOutput.NA;

import java.util.Collections;
import java.util.List;
import org.junit.Test;
import org.nesvilab.fragpipe.tools.probe.LicenseOutput.Verdict;

/**
 * The one reader of what MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast print about
 * their license. Every verdict but "is valid." is followed by the customer, mode and expiry date,
 * so a verdict read from the end of the line was never found, and a corrupted or wrong-product
 * license passed as valid. FragDIA and FragCast log a valid license after a timestamp and a level,
 * and print every other sentence as their fatal error, after "error: ".
 */
public class LicenseOutputTest {

  private static final String FILE = "/opt/fragpipe/license.dat";
  private static final String TERMS = " Customer: Acme. Mode: Commercial. Expiry date: 2027-01-31.";

  @Test
  public void aValidLicenseGivesItsTerms() {
    final String sentence = "The license (" + FILE + ") is valid." + TERMS;
    final LicenseOutput lic = parse("MSFragger version MSFragger-Commercial-4.5", sentence, "Usage: ...");

    assertEquals(Verdict.VALID, lic.verdict);
    assertTrue(lic.isValid());
    assertTrue(lic.readALicense());
    assertEquals("Acme", lic.customer);
    assertEquals("Commercial", lic.mode);
    assertEquals("2027-01-31", lic.expiryDate);
    assertEquals(sentence, lic.message);
  }

  @Test
  public void aCorruptedOrWrongProductLicenseIsInvalidThoughTheTermsFollowTheVerdict() {
    final LicenseOutput corrupted = parse("The license (" + FILE + ") is corrupted." + TERMS);
    assertEquals(Verdict.CORRUPTED, corrupted.verdict);
    assertFalse(corrupted.isValid());
    assertTrue("a corrupted license was still read", corrupted.readALicense());
    assertEquals("Acme", corrupted.customer);

    final LicenseOutput wrongProduct = parse("The license (" + FILE + ") is not valid for this product." + TERMS);
    assertEquals(Verdict.WRONG_PRODUCT, wrongProduct.verdict);
    assertFalse(wrongProduct.isValid());
    assertEquals("2027-01-31", wrongProduct.expiryDate);
  }

  @Test
  public void anExpiredLicenseIsInvalid() {
    final LicenseOutput lic = parse("The license (" + FILE + ") has expired. Customer: Acme. Mode: Commercial. "
        + "Expiry date: 2020-01-01. Contact Fragmatics to renew the license.");
    assertEquals(Verdict.EXPIRED, lic.verdict);
    assertFalse(lic.isValid());
    assertEquals("2020-01-01", lic.expiryDate);
  }

  /** FragDIA and FragCast log a valid license at INFO. FragDIA pads the level to five characters, FragCast does not. */
  @Test
  public void aLoggedSentenceIsFoundAfterTheTimestampAndLevel() {
    final String sentence = "The license (" + FILE + ") is valid." + TERMS;

    final LicenseOutput fragDia = parse("[2026-11-16 10:00:00 INFO ] " + sentence);
    assertEquals(Verdict.VALID, fragDia.verdict);
    assertEquals(sentence, fragDia.message);

    final LicenseOutput fragCast = parse("[2026-11-16 10:00:00 INFO] " + sentence);
    assertEquals(Verdict.VALID, fragCast.verdict);
    assertEquals("Acme", fragCast.customer);
    assertEquals(sentence, fragCast.message);
  }

  /** FragDIA and FragCast print every other sentence as their fatal error, after "error: ", and exit 1. */
  @Test
  public void aSentencePrintedAsAFatalErrorIsFoundAfterError() {
    final String expired = "The license (" + FILE + ") has expired." + TERMS
        + " Contact Fragmatics to renew the license.";
    final LicenseOutput lic = parse("error: " + expired);
    assertEquals(Verdict.EXPIRED, lic.verdict);
    assertFalse(lic.isValid());
    assertEquals("Acme", lic.customer);
    assertEquals("2027-01-31", lic.expiryDate);
    assertEquals(expired, lic.message);

    assertEquals(Verdict.CORRUPTED, parse("error: The license (" + FILE + ") is corrupted." + TERMS).verdict);
    assertEquals(Verdict.WRONG_PRODUCT,
        parse("error: The license (" + FILE + ") is not valid for this product." + TERMS).verdict);

    final LicenseOutput notFound = parse("error: No license file found. Contact Fragmatics to get a license.");
    assertEquals(Verdict.NOT_FOUND, notFound.verdict);
    assertEquals("No license file found. Contact Fragmatics to get a license.", notFound.message);

    final LicenseOutput error = parse("error: Error in verifying license: serialized license is corrupt");
    assertEquals(Verdict.VERIFICATION_ERROR, error.verdict);
    assertEquals("Error in verifying license: serialized license is corrupt", error.message);
  }

  @Test
  public void aDotInTheCustomersNameIsKept() {
    final LicenseOutput lic = parse("The license (" + FILE + ") is valid. Customer: Acme Inc.. Mode: Site. "
        + "Expiry date: 2027-01-31.");
    assertEquals("Acme Inc.", lic.customer);
    assertEquals("Site", lic.mode);
  }

  @Test
  public void noLicenseFileFoundIsInvalidAndNoLicenseWasRead() {
    final LicenseOutput lic = parse("No license file found. Contact Fragmatics to get a license.");
    assertEquals(Verdict.NOT_FOUND, lic.verdict);
    assertFalse(lic.isValid());
    assertFalse(lic.readALicense());
    assertEquals(NA, lic.customer);
    assertEquals("No license file found. Contact Fragmatics to get a license.", lic.message);
  }

  /** The tools print it when the file cannot be read or decoded: a license file was given, and it is not valid. */
  @Test
  public void anErrorInVerifyingTheLicenseIsInvalid() {
    final LicenseOutput lic = parse("Error in verifying license: serialized license is corrupt");
    assertEquals(Verdict.VERIFICATION_ERROR, lic.verdict);
    assertFalse(lic.isValid());
    assertTrue(lic.readALicense());
    assertEquals("Error in verifying license: serialized license is corrupt", lic.message);
    assertEquals(NA, lic.expiryDate);
  }

  @Test
  public void aSentenceWithoutAKnownVerdictIsNotValid() {
    final LicenseOutput lic = parse("The license (" + FILE + ") is suspended." + TERMS);
    assertEquals(Verdict.UNKNOWN, lic.verdict);
    assertFalse(lic.isValid());
    assertTrue(lic.readALicense());
  }

  @Test
  public void termsMissingFromTheSentenceAreNotAvailable() {
    final LicenseOutput lic = parse("The license (" + FILE + ") is valid. Customer: Acme.");
    assertEquals(Verdict.VALID, lic.verdict);
    assertEquals("Acme", lic.customer);
    assertEquals(NA, lic.mode);
    assertEquals(NA, lic.expiryDate);
  }

  @Test
  public void theFirstSentenceAboutTheLicenseDecides() {
    final LicenseOutput lic = parse("The license (" + FILE + ") has expired." + TERMS,
        "The license (" + FILE + ") is valid." + TERMS);
    assertEquals(Verdict.EXPIRED, lic.verdict);
  }

  @Test
  public void outputSayingNothingAboutALicenseHasNoVerdict() {
    for (List<String> lines : List.of(Collections.<String>emptyList(), List.of("FragDIA 0.2.0 (1853b0b, 2026-11-13)"))) {
      final LicenseOutput lic = LicenseOutput.parse(lines);
      assertEquals(Verdict.NONE, lic.verdict);
      assertFalse(lic.isValid());
      assertFalse(lic.readALicense());
      assertNull(lic.message);
      assertEquals(NA, lic.customer);
      assertEquals(NA, lic.mode);
      assertEquals(NA, lic.expiryDate);
    }
  }

  private static LicenseOutput parse(String... lines) {
    return LicenseOutput.parse(List.of(lines));
  }
}
