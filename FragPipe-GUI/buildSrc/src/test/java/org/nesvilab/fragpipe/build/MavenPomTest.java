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

import java.util.List;
import java.util.Map;
import org.junit.Test;

/**
 * The components-and-licenses file names the license of each Java library the GUI ships, as the
 * library's Maven POM declares it.
 */
public class MavenPomTest {

  private static final String JFREECHART = "<project><modelVersion>4.0.0</modelVersion>"
      + "<groupId>org.jfree</groupId><artifactId>jfreechart</artifactId><version>1.5.3</version>"
      + "<url>http://www.jfree.org/jfreechart/</url>"
      + "<licenses><license><name>GNU Lesser General Public Licence</name>"
      + "<url>http://www.gnu.org/licenses/lgpl.txt</url></license></licenses></project>";

  @Test
  public void licenseAndUrlComeFromThePom() {
    MasterLicense.Library library = MavenPom.library("org.jfree", "jfreechart", "1.5.3",
        Map.of("org.jfree:jfreechart:1.5.3", JFREECHART)::get);

    assertEquals(new MasterLicense.Library("org.jfree:jfreechart", "1.5.3",
        List.of("GNU Lesser General Public Licence"), "http://www.jfree.org/jfreechart/"), library);
  }

  private static final String COMMONS_MATH3 = "<project xmlns=\"http://maven.apache.org/POM/4.0.0\">"
      + "<parent><groupId>org.apache.commons</groupId><artifactId>commons-parent</artifactId><version>39</version></parent>"
      + "<artifactId>commons-math3</artifactId><version>3.6.1</version>"
      + "<scm><url>http://git-wip-us.apache.org/repos/asf?p=commons-math.git</url></scm></project>";

  private static final String COMMONS_PARENT = "<project xmlns=\"http://maven.apache.org/POM/4.0.0\">"
      + "<parent><groupId>org.apache</groupId><artifactId>apache</artifactId><version>16</version></parent>"
      + "<groupId>org.apache.commons</groupId><artifactId>commons-parent</artifactId><version>39</version>"
      + "<url>http://commons.apache.org/commons-parent-pom.html</url></project>";

  private static final String APACHE = "<project xmlns=\"http://maven.apache.org/POM/4.0.0\">"
      + "<groupId>org.apache</groupId><artifactId>apache</artifactId><version>16</version>"
      + "<url>http://www.apache.org/</url>"
      + "<licenses><license><name>The Apache Software License, Version 2.0</name></license></licenses></project>";

  /**
   * Apache Commons declares its license two parents up. The home page is not inherited: a parent's
   * page is not the library's, so the library's source repository stands in.
   */
  @Test
  public void licenseIsInheritedFromTheParentsButTheHomePageIsNot() {
    MasterLicense.Library library = MavenPom.library("org.apache.commons", "commons-math3", "3.6.1",
        Map.of("org.apache.commons:commons-math3:3.6.1", COMMONS_MATH3, "org.apache.commons:commons-parent:39", COMMONS_PARENT,
            "org.apache:apache:16", APACHE)::get);

    assertEquals(new MasterLicense.Library("org.apache.commons:commons-math3", "3.6.1",
        List.of("The Apache Software License, Version 2.0"), "http://git-wip-us.apache.org/repos/asf?p=commons-math.git"),
        library);
  }

  @Test
  public void libraryWithoutAnyPomOrLicenseHasNone() {
    MasterLicense.Library noParent = MavenPom.library("org.apache.commons", "commons-math3", "3.6.1",
        Map.of("org.apache.commons:commons-math3:3.6.1", COMMONS_MATH3)::get);
    MasterLicense.Library noPom = MavenPom.library("org.example", "gone", "1.0", Map.<String, String>of()::get);

    assertEquals(List.of(), noParent.licenses());
    assertEquals(new MasterLicense.Library("org.example:gone", "1.0", List.of(), null), noPom);
  }

  /** A license that the POM gives by its URL alone is named by it; one with neither name nor URL is left out. */
  @Test
  public void licenseWithoutANameIsNamedByItsUrl() {
    String pom = "<project><groupId>org.example</groupId><artifactId>tool</artifactId><version>1.0</version><licenses>"
        + "<license><url>https://www.apache.org/licenses/LICENSE-2.0.txt</url></license>"
        + "<license><name> </name><distribution>repo</distribution></license></licenses></project>";

    MasterLicense.Library library = MavenPom.library("org.example", "tool", "1.0",
        Map.of("org.example:tool:1.0", pom)::get);

    assertEquals(List.of("https://www.apache.org/licenses/LICENSE-2.0.txt"), library.licenses());
  }
}
