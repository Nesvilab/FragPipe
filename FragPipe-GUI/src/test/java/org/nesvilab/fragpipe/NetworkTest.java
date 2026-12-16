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
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;

import com.sun.net.httpserver.Headers;
import com.sun.net.httpserver.HttpServer;
import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicInteger;
import okio.Okio;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;

/**
 * The guard is checked against a loopback HTTP server that counts what reaches it, so "opens no
 * connection" is observed rather than inferred. Both editions are exercised through the
 * edition-taking overloads regardless of which one {@link Edition#CURRENT} selects.
 */
public class NetworkTest {

  private static final String RESPONSE = "24.1\n";
  private static final int TIMEOUT_MS = 2000;

  private HttpServer server;
  private final AtomicInteger hits = new AtomicInteger();
  private volatile int status = 200;
  private volatile String lastMethod;
  private volatile Headers lastHeaders;
  private volatile String lastBody;

  @Before
  public void startServer() throws IOException {
    server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
    server.createContext("/", exchange -> {
      hits.incrementAndGet();
      lastMethod = exchange.getRequestMethod();
      lastHeaders = exchange.getRequestHeaders();
      lastBody = new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8);
      final byte[] out = RESPONSE.getBytes(StandardCharsets.UTF_8);
      exchange.sendResponseHeaders(status, out.length);
      exchange.getResponseBody().write(out);
      exchange.close();
    });
    server.start();
  }

  @After
  public void stopServer() {
    server.stop(0);
  }

  private String url(String path) {
    return "http://127.0.0.1:" + server.getAddress().getPort() + path;
  }

  @Test
  public void plusGetReturnsEmptyAndSendsNothing() throws IOException {
    final Optional<Network.Reply> reply = Network.get(Edition.FRAGPIPEPLUS, url("/cancel/1"),
        Collections.singletonMap("X-API-Key", "key"), TIMEOUT_MS);
    assertFalse(reply.isPresent());
    assertEquals(0, hits.get());
  }

  @Test
  public void plusGetTextReturnsEmptyAndSendsNothing() throws IOException {
    assertFalse(Network.getText(Edition.FRAGPIPEPLUS, url("/latest_version.php"), TIMEOUT_MS)
        .isPresent());
    assertEquals(0, hits.get());
  }

  /** The edition is asked before the URL is even parsed, so nothing about the URL can throw. */
  @Test
  public void plusAnswersBeforeLookingAtTheUrl() throws IOException {
    assertFalse(Network.get(Edition.FRAGPIPEPLUS, "not a url", Collections.emptyMap(), TIMEOUT_MS)
        .isPresent());
    assertFalse(Network.getText(Edition.FRAGPIPEPLUS, "not a url", TIMEOUT_MS).isPresent());
  }

  @Test
  public void fragpipeGetReachesTheServerWithItsHeaders() throws IOException {
    final Optional<Network.Reply> maybe = Network.get(Edition.FRAGPIPE, url("/cancel/1"),
        Collections.singletonMap("X-API-Key", "key"), TIMEOUT_MS);
    assertTrue(maybe.isPresent());
    try (Network.Reply reply = maybe.get()) {
      assertEquals(200, reply.code());
      assertTrue(reply.isSuccessful());
      assertEquals(RESPONSE, reply.bodyText());
    }
    assertEquals(1, hits.get());
    assertEquals("GET", lastMethod);
    assertEquals("key", lastHeaders.getFirst("X-API-Key"));
  }

  @Test
  public void fragpipeGetReportsAnErrorStatusWithoutThrowing() throws IOException {
    status = 404;
    try (Network.Reply reply = Network.get(Edition.FRAGPIPE, url("/gone"), Collections.emptyMap(),
        TIMEOUT_MS).get()) {
      assertEquals(404, reply.code());
      assertFalse(reply.isSuccessful());
    }
  }

  @Test
  public void fragpipeReplyStreamsTheBody() throws IOException {
    try (Network.Reply reply = Network.get(Edition.FRAGPIPE, url("/download"),
        Collections.emptyMap(), TIMEOUT_MS).get()) {
      assertEquals(RESPONSE.getBytes(StandardCharsets.UTF_8).length, reply.contentLength());
      assertEquals(RESPONSE, Okio.buffer(reply.body()).readUtf8());
    }
  }

  @Test
  public void fragpipeGetTextReturnsTheBody() throws IOException {
    assertEquals(Optional.of(RESPONSE),
        Network.getText(Edition.FRAGPIPE, url("/latest_version.php"), TIMEOUT_MS));
    assertEquals(1, hits.get());
  }

  @Test
  public void fragpipeGetTextFailsOnAnErrorStatus() {
    status = 500;
    try {
      Network.getText(Edition.FRAGPIPE, url("/latest_version.php"), TIMEOUT_MS);
      fail("expected an IOException for HTTP 500");
    } catch (IOException expected) {
      assertTrue(expected.getMessage(), expected.getMessage().contains("500"));
    }
  }

  /** The public methods follow {@link Edition#CURRENT}, whichever edition this build is. */
  @Test
  public void publicMethodsFollowTheCurrentEdition() throws IOException {
    final boolean allowed = Edition.CURRENT.allowsRemoteServices();
    final Optional<Network.Reply> reply = Network.get(url("/x"));
    assertEquals(allowed, reply.isPresent());
    reply.ifPresent(Network.Reply::close);
    assertEquals(allowed, Network.getText(url("/x")).isPresent());
    assertEquals(allowed, Network.getText(url("/x"), TIMEOUT_MS).isPresent());
    assertEquals(allowed ? 3 : 0, hits.get());
  }
}
