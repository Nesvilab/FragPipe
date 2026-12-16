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

import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * The program a build makes, FragPipe or FragPipePlus, as {@code Edition.CURRENT} in the GUI's Edition.java selects
 * it. build.gradle names the application after its title, and takes from it the edition of the engines that come in
 * an academic and a commercial build (MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast) to fetch:
 * FragPipePlus runs them only with a commercial license, and since nothing downloads them, a FragPipePlus package has
 * to carry the commercial builds.
 *
 * @param constant the Edition constant that CURRENT names, such as FRAGPIPE
 * @param title the program title, the constant's first constructor argument
 * @param requiresCommercialLicense the constant's third constructor argument
 */
public record ProgramEdition(String constant, String title, boolean requiresCommercialLicense) {

  private static final Pattern CURRENT =
      Pattern.compile("static\\s+final\\s+Edition\\s+CURRENT\\s*=\\s*(?:Edition\\s*\\.\\s*)?([A-Z][A-Z0-9_]*)\\s*;");

  /**
   * Reads Edition.java.
   *
   * @param source the text of Edition.java
   * @param file where it is, for the messages
   */
  public static ProgramEdition parse(String source, String file) {
    Matcher current = CURRENT.matcher(source);
    if (!current.find()) {
      throw new IllegalArgumentException("Cannot find 'public static final Edition CURRENT = <CONSTANT>;' in " + file);
    }
    String constant = current.group(1);
    Matcher declaration = Pattern.compile("(?m)^\\s*" + constant
        + "\\s*\\(\\s*\"([^\"]+)\"\\s*,\\s*(true|false)\\s*,\\s*(true|false)\\s*,").matcher(source);
    if (!declaration.find()) {
      throw new IllegalArgumentException("Cannot read Edition." + constant + " in " + file + "; expected its declaration"
          + " to start with " + constant + "(\"<title>\", <allowsRemoteServices>, <requiresCommercialLicense>, ...");
    }
    return new ProgramEdition(constant, declaration.group(1), Boolean.parseBoolean(declaration.group(3)));
  }

  /** The edition of the engines that a build fetches when -Pedition does not name one. */
  public Edition defaultToolsEdition() {
    return requiresCommercialLicense ? Edition.COMMERCIAL : Edition.ACADEMIC;
  }

  /**
   * Refuses to build a package with the engines of the {@code tools} edition when this program would refuse to run
   * them: the academic builds in FragPipePlus. FragPipe runs either.
   */
  public void checkPackageEdition(Edition tools) {
    if (requiresCommercialLicense && tools != Edition.COMMERCIAL) {
      throw new IllegalArgumentException(title + " runs MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast"
          + " only with a commercial license (Edition." + constant + "), so its package must carry their commercial"
          + " builds, not the " + tools.id + " ones: build it with -Pedition=commercial, or without -Pedition");
    }
  }
}
