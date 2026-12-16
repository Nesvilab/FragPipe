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

import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;
import static org.junit.Assume.assumeTrue;

import com.sun.net.httpserver.HttpServer;
import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Optional;
import java.util.Random;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * An update package is written to its file as it arrives and, when the download fails, nothing is
 * left in the updates folder. Checked against a loopback HTTP server, which this build reaches only
 * where the edition allows remote services. What the download does when {@link Network} answers
 * empty, as it does without remote services, is checked in either build through the overload that
 * takes the answer.
 */
public class FragpipeUpdaterTest {

  @Rule
  public final TemporaryFolder tmp = new TemporaryFolder();

  private HttpServer server;
  private volatile byte[] body = new byte[0];
  private volatile long declaredLength;

  @Before
  public void startServer() throws IOException {
    server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
    server.createContext("/", exchange -> {
      try {
        exchange.sendResponseHeaders(200, declaredLength);
        exchange.getResponseBody().write(body);
        exchange.getResponseBody().flush();
      } catch (IOException e) {
        // The client hung up; nothing left to send.
      } finally {
        // Short of the declared length, this drops the connection mid-body.
        exchange.close();
      }
    });
    server.start();
  }

  @After
  public void stopServer() {
    server.stop(0);
  }

  private String url(String fileName) {
    return "http://127.0.0.1:" + server.getAddress().getPort() + "/updates/" + fileName;
  }

  @Test
  public void downloadWritesTheWholePackage() throws IOException {
    assumeTrue(Edition.CURRENT.allowsRemoteServices());
    final byte[] data = bytes(100_000);
    body = data;
    declaredLength = data.length;
    final Path target = tmp.getRoot().toPath().resolve("workflows.zip");

    assertTrue(FragpipeUpdater.download(url("workflows.zip"), target));

    assertArrayEquals(data, Files.readAllBytes(target));
  }

  @Test
  public void failedDownloadLeavesNoPartialPackage() {
    assumeTrue(Edition.CURRENT.allowsRemoteServices());
    body = bytes(20_000);
    declaredLength = 100_000;
    final Path target = tmp.getRoot().toPath().resolve("workflows.zip");

    try {
      FragpipeUpdater.download(url("workflows.zip"), target);
      fail("expected the truncated body to fail the download");
    } catch (IOException expected) {
      // OkHttp reports the missing bytes; the wording is its own.
    }

    assertFalse("a failed download must not leave its file behind", Files.exists(target));
  }

  /**
   * Without an answer from Network, as without remote services, the download fails naming the
   * edition rather than returning the false that means the user cancelled, and a package already at
   * the target stays as it was.
   */
  @Test
  public void downloadWithoutAnAnswerFailsNamingTheEditionAndKeepsTheTarget() throws IOException {
    final byte[] existing = bytes(1000);
    final Path target = Files.write(tmp.getRoot().toPath().resolve("workflows.zip"), existing);

    try {
      FragpipeUpdater.download(Optional.empty(), url("workflows.zip"), target);
      fail("expected an exception naming the edition");
    } catch (IllegalStateException expected) {
      assertEquals(Edition.CURRENT.programTitle() + " does not contact the update server.", expected.getMessage());
    }

    assertArrayEquals(existing, Files.readAllBytes(target));
  }

  private static byte[] bytes(int n) {
    final byte[] data = new byte[n];
    new Random(11).nextBytes(data);
    return data;
  }
}
