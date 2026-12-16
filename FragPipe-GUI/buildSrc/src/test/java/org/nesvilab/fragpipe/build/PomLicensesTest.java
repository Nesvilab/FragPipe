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

package org.nesvilab.fragpipe.build;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertThrows;

import java.util.List;
import org.junit.Test;

/** The SPDX expression of the license names the POMs of the GUI's libraries give. */
public class PomLicensesTest {

  @Test
  public void namesMapToSpdxIds() {
    assertEquals("Apache-2.0",
        PomLicenses.expression("org.example:a", List.of("The Apache Software License, Version 2.0")));
    assertEquals("Apache-2.0", PomLicenses.expression("org.example:a", List.of(" Apache License,\n  Version 2.0 ")));
    assertEquals("MIT", PomLicenses.expression("org.bouncycastle:bcprov-jdk18on", List.of("Bouncy Castle Licence")));
    assertEquals("BSD-3-Clause", PomLicenses.expression("com.google.re2j:re2j", List.of("The Go license")));
    assertEquals("BSD-3-Clause",
        PomLicenses.expression("jakarta.activation:jakarta.activation-api", List.of("EDL 1.0")));
    assertEquals("LicenseRef-Public-Domain",
        PomLicenses.expression("aopalliance:aopalliance", List.of("Public Domain")));
  }

  /** Several licenses are a choice of them; one that is a choice in itself is put in parentheses. */
  @Test
  public void severalLicensesAreJoinedWithOr() {
    assertEquals("Apache-2.0 OR EPL-1.0", PomLicenses.expression("org.eclipse.jetty:jetty-io",
        List.of("Apache Software License - Version 2.0", "Eclipse Public License - Version 1.0")));
    assertEquals("CDDL-1.1 OR GPL-2.0-only WITH Classpath-exception-2.0",
        PomLicenses.expression("javax.xml.bind:jaxb-api", List.of("CDDL 1.1", "GPL2 w/ CPE")));
    assertEquals("MPL-1.1 OR GPL-3.0-only OR LGPL-3.0-only", PomLicenses.expression(
        "com.github.albfernandez:juniversalchardet", List.of("Mozilla Public License Version 1.1",
            "GENERAL PUBLIC LICENSE, version 3 (GPL-3.0)", "GNU LESSER GENERAL PUBLIC LICENSE, version 3 (LGPL-3.0)")));
    assertEquals("Apache-2.0", PomLicenses.expression("org.example:a", List.of("Apache-2.0", "Apache License 2.0")));
  }

  /** "BSD" and an LGPL without a version are read per module, from what each one's texts say. */
  @Test
  public void namesWithoutAVersionAreReadPerModule() {
    assertEquals("BSD-3-Clause", PomLicenses.expression("com.miglayout:miglayout-core", List.of("BSD")));
    assertEquals("BSD-2-Clause", PomLicenses.expression("org.codehaus.woodstox:stax2-api", List.of("The BSD License")));
    assertEquals("EPL-2.0 OR LGPL-2.1-only", PomLicenses.expression("ch.qos.logback:logback-classic",
        List.of("Eclipse Public License - v 2.0", "GNU Lesser General Public License")));
    assertEquals("LGPL-2.1-or-later",
        PomLicenses.expression("org.jfree:jfreechart", List.of("GNU Lesser General Public Licence")));
    IllegalArgumentException e = assertThrows(IllegalArgumentException.class,
        () -> PomLicenses.expression("org.example:other", List.of("BSD")));
    assertEquals("org.example:other: its POM names the license \"BSD\"", e.getMessage());
  }

  /**
   * Names that give a version but not whether a later one may be chosen, or that name the CDDL without its version, are
   * read per module too: jgrapht's sources say the LGPL 2.1 or later, and the javax APIs' sources the CDDL 1.1.
   */
  @Test
  public void namesWithoutTheirVariantAreReadPerModule() {
    assertEquals("LGPL-2.1-or-later OR EPL-2.0", PomLicenses.expression("org.jgrapht:jgrapht-core",
        List.of("GNU Lesser General Public License Version 2.1, February 1999", "Eclipse Public License - v 2.0")));
    for (String module : List.of("javax.annotation:javax.annotation-api", "javax.servlet:javax.servlet-api")) {
      assertEquals("CDDL-1.1 OR GPL-2.0-only WITH Classpath-exception-2.0",
          PomLicenses.expression(module, List.of("CDDL + GPLv2 with classpath exception")));
    }
    assertThrows(IllegalArgumentException.class,
        () -> PomLicenses.expression("org.example:other", List.of("CDDL + GPLv2 with classpath exception")));
  }

  @Test
  public void aPomWithoutALicenseFails() {
    IllegalArgumentException e = assertThrows(IllegalArgumentException.class,
        () -> PomLicenses.expression("org.example:none", List.of()));
    assertEquals("org.example:none: its POM names no license", e.getMessage());
  }
}
