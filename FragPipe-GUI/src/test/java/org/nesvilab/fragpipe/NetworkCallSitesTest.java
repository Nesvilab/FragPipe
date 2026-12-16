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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Test;

/**
 * {@link Network} is the only class that may talk to the network, because it is the one place that
 * asks the edition first. This walks the main sources and fails, naming file and line, when any
 * other file uses a network API. The scan is textual, so a comment that names one of these APIs
 * fails it too; word such comments differently.
 */
public class NetworkCallSitesTest {

  private static final Path MAIN_SOURCES = Paths.get("src/main/java");
  private static final Path ALLOWED_FILE = Paths.get("org/nesvilab/fragpipe/Network.java");

  /** Substrings whose presence on a line means the line reaches for the network. */
  private static final List<String> NETWORK_APIS = Arrays.asList(
      "okhttp3",
      "java.net.http",
      "HttpURLConnection",
      "HttpsURLConnection",
      ".openConnection(",
      ".openStream(",
      ".getContent(",
      // URI.toURL(), for URL's own fetch methods or commons-io's IOUtils.toString(URL)
      ".toURL()",
      "copyURLToFile",
      "new URL(",
      "new java.net.URL(",
      "new Socket(",
      "new java.net.Socket(",
      "new ServerSocket(",
      "new java.net.ServerSocket(",
      "SocketChannel",
      "DatagramSocket",
      "DatagramChannel",
      "MulticastSocket",
      "SocketFactory",
      "createSocket(",
      "org.apache.http",
      "HttpClient",
      "InetAddress.getByName",
      "InetAddress.getAllByName",
      "isReachable");

  /**
   * A line of code using each entry of {@link #NETWORK_APIS}, and the entry that must catch it, so
   * a mistyped entry fails here rather than silently catching nothing.
   */
  private static final String[][] EXAMPLES = {
      {"import okhttp3.Request;", "okhttp3"},
      {"import java.net.http.HttpRequest;", "java.net.http"},
      {"import java.net.HttpURLConnection;", "HttpURLConnection"},
      {"import javax.net.ssl.HttpsURLConnection;", "HttpsURLConnection"},
      {"URLConnection connection = url.openConnection();", ".openConnection("},
      {"try (InputStream in = url.openStream()) {", ".openStream("},
      {"Object content = url.getContent();", ".getContent("},
      {"String text = IOUtils.toString(uri.toURL(), StandardCharsets.UTF_8);", ".toURL()"},
      {"FileUtils.copyURLToFile(url, target);", "copyURLToFile"},
      {"URL url = new URL(spec);", "new URL("},
      {"java.net.URL url = new java.net.URL(spec);", "new java.net.URL("},
      {"Socket socket = new Socket(host, port);", "new Socket("},
      {"java.net.Socket socket = new java.net.Socket(host, port);", "new java.net.Socket("},
      {"ServerSocket server = new ServerSocket(port);", "new ServerSocket("},
      {"java.net.ServerSocket server = new java.net.ServerSocket(port);",
          "new java.net.ServerSocket("},
      {"SocketChannel channel = SocketChannel.open(address);", "SocketChannel"},
      {"DatagramSocket socket = new DatagramSocket();", "DatagramSocket"},
      {"DatagramChannel channel = DatagramChannel.open();", "DatagramChannel"},
      {"MulticastSocket socket = new MulticastSocket(port);", "MulticastSocket"},
      {"SocketFactory factory = SSLSocketFactory.getDefault();", "SocketFactory"},
      {"Socket socket = factory.createSocket(host, port);", "createSocket("},
      {"import org.apache.http.client.methods.HttpGet;", "org.apache.http"},
      {"HttpClient client = HttpClients.createDefault();", "HttpClient"},
      {"InetAddress address = InetAddress.getByName(host);", "InetAddress.getByName"},
      {"InetAddress[] all = InetAddress.getAllByName(host);", "InetAddress.getAllByName"},
      {"boolean up = address.isReachable(1000);", "isReachable"},
  };

  /**
   * JarUtils.extractMainFilePath turns the running jar's jar: URI into a URL and opens a
   * JarURLConnection on it only to ask where the jar file is, which never touches the network.
   * These two lines, whole and in that file only, are let through; any other line there is not.
   */
  private static final Path JAR_UTILS = Paths.get("org/nesvilab/utils/JarUtils.java");
  private static final Set<String> JAR_UTILS_LOCAL_LINES = Set.of(
      "uriUrl = uri.toURL();",
      "conJar = (JarURLConnection) uriUrl.openConnection();");

  @Test
  public void onlyNetworkJavaUsesNetworkApis() throws IOException {
    final List<String> offenders = new ArrayList<>();
    for (Path file : mainSourceFiles()) {
      if (file.endsWith(ALLOWED_FILE)) {
        continue;
      }
      final String[] lines = new String(Files.readAllBytes(file), StandardCharsets.UTF_8)
          .split("\r?\n");
      for (int i = 0; i < lines.length; i++) {
        final String api = networkApiOn(file, lines[i]);
        if (api != null) {
          offenders.add(file + ":" + (i + 1) + " uses " + api);
        }
      }
    }
    assertTrue("Network API use outside " + ALLOWED_FILE + "; route it through Network:\n  "
        + String.join("\n  ", offenders), offenders.isEmpty());
  }

  @Test
  public void everyApiCatchesTheLineThatUsesIt() {
    final Path anyFile = Paths.get("org/nesvilab/fragpipe/Example.java");
    for (String[] example : EXAMPLES) {
      assertEquals(example[0], example[1], networkApiOn(anyFile, example[0]));
    }
    assertEquals("one example per entry, in the list's order", NETWORK_APIS,
        Arrays.stream(EXAMPLES).map(example -> example[1]).collect(Collectors.toList()));
  }

  @Test
  public void onlyJarUtilsOwnLocalLinesAreLetThrough() {
    final String localOpen = "conJar = (JarURLConnection) uriUrl.openConnection();";
    assertNull(networkApiOn(JAR_UTILS, "                  " + localOpen));
    assertNull(networkApiOn(JAR_UTILS, "          uriUrl = uri.toURL();"));
    assertEquals(".openConnection(",
        networkApiOn(Paths.get("org/nesvilab/utils/OsUtils.java"), localOpen));
    assertEquals(".openConnection(", networkApiOn(JAR_UTILS,
        "conJar = (JarURLConnection) new URL(remoteJar).openConnection();"));
  }

  private static List<Path> mainSourceFiles() throws IOException {
    try (Stream<Path> files = Files.walk(MAIN_SOURCES)) {
      return files.filter(p -> p.toString().endsWith(".java")).sorted()
          .collect(Collectors.toList());
    }
  }

  /** The first network API named on a line of {@code file}, or null when the line names none. */
  private static String networkApiOn(Path file, String line) {
    if (file.endsWith(JAR_UTILS) && JAR_UTILS_LOCAL_LINES.contains(line.trim())) {
      return null;
    }
    for (String api : NETWORK_APIS) {
      if (line.contains(api)) {
        return api;
      }
    }
    return null;
  }
}
