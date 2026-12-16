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

import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;

/**
 * The SPDX expression of the licenses a Maven POM names. A POM that names several licenses offers a choice of them
 * (Maven's own reading), so their ids are joined with OR. Names are matched after folding case and spaces. A name
 * that does not say which version or variant it is (such as "BSD", or "GNU Lesser General Public License" without a
 * version) is read per module, from the texts its jar or the repository's lib/licenses/ holds; a module that names
 * one that is not listed here fails the package, so that its license is looked at instead of guessed.
 */
public final class PomLicenses {

  private PomLicenses() {
  }

  /**
   * The names POMs give the Apache License 2.0, folded (see {@link #fold}), such as "the apache software license,
   * version 2.0", "apache license 2.0" or "apache-2.0".
   */
  private static final Pattern APACHE =
      Pattern.compile("(the )?apache( software)?( license)?(,| -)?( version| v)?[ -]?2\\.0");

  /** The names POMs give, folded, and their SPDX ids or expressions. */
  private static final Map<String, String> BY_NAME = Map.ofEntries(
      Map.entry("mit", "MIT"),
      Map.entry("mit license", "MIT"),
      Map.entry("the mit license", "MIT"),
      Map.entry("mit-0", "MIT-0"),
      // The Bouncy Castle Licence is the MIT License with Bouncy Castle's copyright notice
      // (https://www.bouncycastle.org/about/license/).
      Map.entry("bouncy castle licence", "MIT"),
      Map.entry("bsd-3-clause", "BSD-3-Clause"),
      Map.entry("3-clause bsd license", "BSD-3-Clause"),
      Map.entry("revised bsd", "BSD-3-Clause"),
      Map.entry("new bsd license", "BSD-3-Clause"),
      // re2j: the license of Go, a 3-clause BSD license.
      Map.entry("the go license", "BSD-3-Clause"),
      Map.entry("bsd-2-clause", "BSD-2-Clause"),
      Map.entry("bsd 2-clause license", "BSD-2-Clause"),
      // The Eclipse Distribution License 1.0 is the 3-clause BSD license (SPDX lists it as BSD-3-Clause).
      Map.entry("edl 1.0", "BSD-3-Clause"),
      Map.entry("eclipse distribution license - v 1.0", "BSD-3-Clause"),
      Map.entry("eclipse public license - version 1.0", "EPL-1.0"),
      Map.entry("eclipse public license - v 1.0", "EPL-1.0"),
      Map.entry("eclipse public license - v 2.0", "EPL-2.0"),
      Map.entry("eclipse public license, version 2.0", "EPL-2.0"),
      Map.entry("eclipse public license (epl) 2.0", "EPL-2.0"),
      Map.entry("cddl 1.1", "CDDL-1.1"),
      Map.entry("gpl2 w/ cpe", "GPL-2.0-only WITH Classpath-exception-2.0"),
      Map.entry("mozilla public license version 1.1", "MPL-1.1"),
      Map.entry("general public license, version 3 (gpl-3.0)", "GPL-3.0-only"),
      Map.entry("gnu lesser general public license, version 3 (lgpl-3.0)", "LGPL-3.0-only"),
      Map.entry("public domain", "LicenseRef-Public-Domain"),
      Map.entry("unlicense", "Unlicense"),
      Map.entry("the unlicense", "Unlicense"));

  /**
   * Names that do not say which version or variant they are, per module (group:artifact) and folded name, read from
   * the texts the module's jar or the repository's lib/licenses/ holds.
   */
  private static final Map<String, String> BY_MODULE = Map.ofEntries(
      // jgraphx, miglayout and jline: "BSD"; their texts are 3-clause BSD licenses.
      Map.entry("com.github.vlsi.mxgraph:jgraphx|bsd", "BSD-3-Clause"),
      Map.entry("com.miglayout:miglayout-core|bsd", "BSD-3-Clause"),
      Map.entry("com.miglayout:miglayout-swing|bsd", "BSD-3-Clause"),
      Map.entry("org.jline:jline|the bsd license", "BSD-3-Clause"),
      // stax2-api: "The BSD License"; its jar's LICENSE says the 2-clause BSD license.
      Map.entry("org.codehaus.woodstox:stax2-api|the bsd license", "BSD-2-Clause"),
      // jsr311-api: "CDDL License"; the text the repository keeps for it is the CDDL 1.0.
      Map.entry("javax.ws.rs:jsr311-api|cddl license", "CDDL-1.0"),
      // logback: "GNU Lesser General Public License"; logback is under the LGPL 2.1 (or the EPL).
      Map.entry("ch.qos.logback:logback-classic|gnu lesser general public license", "LGPL-2.1-only"),
      Map.entry("ch.qos.logback:logback-core|gnu lesser general public license", "LGPL-2.1-only"),
      // jfreechart: "GNU Lesser General Public Licence"; its sources say the LGPL 2.1 or any later version.
      Map.entry("org.jfree:jfreechart|gnu lesser general public licence", "LGPL-2.1-or-later"),
      // jgrapht-core: "GNU Lesser General Public License Version 2.1, February 1999"; its sources say
      // "SPDX-License-Identifier: EPL-2.0 OR LGPL-2.1-or-later".
      Map.entry("org.jgrapht:jgrapht-core|gnu lesser general public license version 2.1, february 1999",
          "LGPL-2.1-or-later"),
      // javax.annotation-api and javax.servlet-api: "CDDL + GPLv2 with classpath exception". Their jars carry the
      // CDDL 1.0 as LICENSE.txt, but their sources name the CDDL 1.1 (CDDL+GPL-1.1 and CDDL+GPL_1_1), as does the
      // LICENSE of javax.annotation-api's source at its tag 1.3.2.
      Map.entry("javax.annotation:javax.annotation-api|cddl + gplv2 with classpath exception",
          "CDDL-1.1 OR GPL-2.0-only WITH Classpath-exception-2.0"),
      Map.entry("javax.servlet:javax.servlet-api|cddl + gplv2 with classpath exception",
          "CDDL-1.1 OR GPL-2.0-only WITH Classpath-exception-2.0"));

  /** Every SPDX id or expression the names listed here map to. */
  static Set<String> expressions() {
    Set<String> all = new TreeSet<>(BY_NAME.values());
    all.addAll(BY_MODULE.values());
    all.add("Apache-2.0");
    return all;
  }

  /** A POM license name, folded: lower case, its spaces each one blank. */
  static String fold(String name) {
    return name.strip().replaceAll("\\s+", " ").toLowerCase(Locale.ROOT);
  }

  /** Whether the POM license name {@code name} names the Apache License 2.0. */
  static boolean isApache(String name) {
    return APACHE.matcher(fold(name)).matches();
  }

  /**
   * The SPDX id of the license {@code name} that the POM of {@code module} names, or null when it is not one of those
   * listed here.
   */
  static String id(String module, String name) {
    if (isApache(name)) {
      return "Apache-2.0";
    }
    String folded = fold(name);
    String byModule = BY_MODULE.get(module + "|" + folded);
    return byModule != null ? byModule : BY_NAME.get(folded);
  }

  /**
   * The SPDX expression of the licenses {@code names} that the POM of {@code module} names, joined with OR; an
   * expression of several ids that is a choice in itself is put in parentheses. {@link LibraryLicenses} replaces it
   * where a POM names the wrong license, and adds the licenses of the code a jar bundles.
   *
   * @throws IllegalArgumentException when a name is not one of those listed here, or the POM names none
   */
  public static String expression(String module, List<String> names) {
    if (names.isEmpty()) {
      throw new IllegalArgumentException(module + ": its POM names no license");
    }
    List<String> ids = new ArrayList<>();
    for (String name : names) {
      String id = id(module, name);
      if (id == null) {
        throw new IllegalArgumentException(module + ": its POM names the license \"" + name + "\"");
      }
      String term = names.size() > 1 && id.contains(" OR ") ? "(" + id + ")" : id;
      if (!ids.contains(term)) {
        ids.add(term);
      }
    }
    return String.join(" OR ", ids);
  }
}
