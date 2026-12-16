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

import java.io.IOException;
import java.io.StringReader;
import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.parsers.ParserConfigurationException;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.Node;
import org.xml.sax.InputSource;
import org.xml.sax.SAXException;

/** The license and home page of a Maven module, as its POM declares them. */
public final class MavenPom {

  /** Guards against a parent chain that loops. */
  private static final int MAX_PARENTS = 10;

  private MavenPom() {
  }

  /**
   * @param pomOf the POM of group:artifact:version, or null when it cannot be had
   */
  public static MasterLicense.Library library(String group, String artifact, String version,
      Function<String, String> pomOf) {
    String name = group + ":" + artifact;
    Element project = parse(pomOf.apply(name + ":" + version));
    if (project == null) {
      return new MasterLicense.Library(name, version, List.of(), null);
    }
    String url = text(project, "url");
    if (url == null && child(project, "scm") != null) {
      url = text(child(project, "scm"), "url");
    }
    return new MasterLicense.Library(name, version, licenses(project, pomOf), url);
  }

  /**
   * The licenses the POM declares, or else its nearest parent with any: each by its name, or by its URL when it has
   * no name; a license with neither is left out.
   */
  private static List<String> licenses(Element project, Function<String, String> pomOf) {
    for (int depth = 0; project != null && depth < MAX_PARENTS; depth++) {
      Element licensesElement = child(project, "licenses");
      List<String> licenses = new ArrayList<>();
      if (licensesElement != null) {
        for (Element license : children(licensesElement, "license")) {
          String name = text(license, "name");
          String named = name == null || name.isEmpty() ? text(license, "url") : name;
          if (named != null && !named.isEmpty()) {
            licenses.add(named);
          }
        }
      }
      if (!licenses.isEmpty()) {
        return licenses;
      }
      Element parent = child(project, "parent");
      project = parent == null ? null
          : parse(pomOf.apply(text(parent, "groupId") + ":" + text(parent, "artifactId") + ":" + text(parent, "version")));
    }
    return List.of();
  }

  /** The POM's project element, or null when there is no POM. */
  private static Element parse(String pom) {
    if (pom == null) {
      return null;
    }
    try {
      DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
      factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
      Document doc = factory.newDocumentBuilder().parse(new InputSource(new StringReader(pom)));
      return doc.getDocumentElement();
    } catch (ParserConfigurationException | SAXException | IOException e) {
      throw new IllegalArgumentException("Cannot read a POM: " + e.getMessage(), e);
    }
  }

  private static List<Element> children(Element parent, String name) {
    List<Element> children = new ArrayList<>();
    for (Node n = parent.getFirstChild(); n != null; n = n.getNextSibling()) {
      if (n instanceof Element e && name.equals(e.getTagName())) {
        children.add(e);
      }
    }
    return children;
  }

  private static Element child(Element parent, String name) {
    List<Element> children = children(parent, name);
    return children.isEmpty() ? null : children.get(0);
  }

  private static String text(Element parent, String name) {
    Element child = child(parent, name);
    return child == null ? null : child.getTextContent().trim();
  }
}
