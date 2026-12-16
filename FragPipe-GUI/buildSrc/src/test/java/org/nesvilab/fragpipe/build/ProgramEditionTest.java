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

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import org.junit.Test;

/**
 * Edition.CURRENT selects FragPipe or FragPipePlus, and with it the edition of the engines the packages carry: nothing
 * downloads MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast, and FragPipePlus runs only their commercial
 * builds.
 */
public class ProgramEditionTest {

  private static String editionJava(String current) {
    return "public enum Edition {\n\n"
        + "  FRAGPIPE(\"FragPipe\", true, false, true),\n"
        + "  FRAGPIPEPLUS(\"FragPipePlus\", false, true, true);\n\n"
        + "  public static final Edition CURRENT = " + current + ";\n}\n";
  }

  @Test
  public void fragPipeFetchesTheAcademicEnginesUnlessToldOtherwiseAndPackagesEither() {
    ProgramEdition edition = ProgramEdition.parse(editionJava("FRAGPIPE"), "Edition.java");

    assertEquals(new ProgramEdition("FRAGPIPE", "FragPipe", false), edition);
    assertEquals(Edition.ACADEMIC, edition.defaultToolsEdition());
    edition.checkPackageEdition(Edition.ACADEMIC);
    edition.checkPackageEdition(Edition.COMMERCIAL);
  }

  /** A FragPipePlus package with the academic engines would refuse all six at its first start. */
  @Test
  public void fragPipePlusFetchesTheCommercialEnginesAndRefusesToPackageTheAcademicOnes() {
    ProgramEdition edition = ProgramEdition.parse(editionJava("Edition.FRAGPIPEPLUS"), "Edition.java");

    assertEquals(new ProgramEdition("FRAGPIPEPLUS", "FragPipePlus", true), edition);
    assertEquals(Edition.COMMERCIAL, edition.defaultToolsEdition());
    edition.checkPackageEdition(Edition.COMMERCIAL);
    IllegalArgumentException e = assertThrows(IllegalArgumentException.class,
        () -> edition.checkPackageEdition(Edition.ACADEMIC));
    assertEquals("FragPipePlus runs MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast only with a"
        + " commercial license (Edition.FRAGPIPEPLUS), so its package must carry their commercial builds, not the"
        + " academic ones: build it with -Pedition=commercial, or without -Pedition", e.getMessage());
  }

  @Test
  public void editionJavaWithoutCurrentIsRefused() {
    IllegalArgumentException e = assertThrows(IllegalArgumentException.class,
        () -> ProgramEdition.parse("public enum Edition { FRAGPIPE(\"FragPipe\", true, false, true) }", "Edition.java"));

    assertEquals("Cannot find 'public static final Edition CURRENT = <CONSTANT>;' in Edition.java", e.getMessage());
  }

  /** The build reads the title and requiresCommercialLicense by position, so a declaration of another shape stops it. */
  @Test
  public void declarationOfAnotherShapeIsRefused() {
    String source = editionJava("FRAGPIPE").replace("FRAGPIPE(\"FragPipe\", true, false, true)",
        "FRAGPIPE(\"FragPipe\", Remote.ALLOWED, false, true)");

    IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> ProgramEdition.parse(source, "Edition.java"));

    assertEquals("Cannot read Edition.FRAGPIPE in Edition.java; expected its declaration to start with"
        + " FRAGPIPE(\"<title>\", <allowsRemoteServices>, <requiresCommercialLicense>, ...", e.getMessage());
  }

  /** The repository's own Edition.java: FragPipe, or FragPipePlus, which alone requires a commercial license. */
  @Test
  public void repositorysEditionJavaIsRead() throws IOException {
    Path file = GitWorkTree.repository().resolve("FragPipe-GUI/src/main/java/org/nesvilab/fragpipe/Edition.java");

    ProgramEdition edition = ProgramEdition.parse(Files.readString(file), file.toString());

    assertEquals(edition.toString(), "FragPipePlus".equals(edition.title()), edition.requiresCommercialLicense());
  }
}
