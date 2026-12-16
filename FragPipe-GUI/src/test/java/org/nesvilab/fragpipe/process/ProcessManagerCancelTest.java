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

package org.nesvilab.fragpipe.process;

import static org.junit.Assert.assertEquals;
import static org.junit.Assume.assumeTrue;

import com.sun.net.httpserver.HttpServer;
import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Optional;
import org.greenrobot.eventbus.Subscribe;
import org.junit.After;
import org.junit.AfterClass;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.Network;
import org.nesvilab.fragpipe.api.Bus;
import org.nesvilab.fragpipe.messages.MessagePrintToConsole;

/**
 * What the console says once a prediction-server cancel request has gone out, or has
 * not: "Cancelling ... job" is printed first, so the next line must say how it ended, also when
 * {@link Network} sent nothing.
 */
public class ProcessManagerCancelTest {

  private static final int TIMEOUT_MS = 2000;

  private final List<String> consoleLines = Collections.synchronizedList(new ArrayList<>());
  private HttpServer server;
  private volatile int status = 200;
  private volatile String body = "";

  @Subscribe
  public void onPrintToConsole(MessagePrintToConsole m) {
    consoleLines.add(m.text);
  }

  @Before
  public void setUp() throws IOException {
    Bus.register(this);
    server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
    server.createContext("/", exchange -> {
      final byte[] out = body.getBytes(StandardCharsets.UTF_8);
      exchange.sendResponseHeaders(status, out.length == 0 ? -1 : out.length);
      exchange.getResponseBody().write(out);
      exchange.close();
    });
    server.start();
  }

  @After
  public void tearDown() {
    server.stop(0);
    Bus.unregister(this);
  }

  /**
   * Loading ProcessManager registers its singleton on the bus; take it off again so a later test's
   * kill-all message does not reach it.
   */
  @AfterClass
  public static void unregisterProcessManager() {
    Bus.unregister(ProcessManager.get());
    Bus.removeStickyEvent(ProcessManager.class);
  }

  /** A reply from the loopback server; only an edition with remote services gets one. */
  private Optional<Network.Reply> reply() throws IOException {
    final Optional<Network.Reply> reply = Network.get(
        "http://127.0.0.1:" + server.getAddress().getPort() + "/predict/cancel/42",
        Collections.emptyMap(), TIMEOUT_MS);
    assumeTrue("this edition sends no cancel request", reply.isPresent());
    return reply;
  }

  @Test
  public void nothingSentIsSaidPlainly() throws IOException {
    ProcessManager.printCancelReply("Prediction", Optional.empty(), null);

    assertEquals(Collections.singletonList("Prediction job cancellation not sent: "
        + Edition.CURRENT.programTitle() + " runs without remote services."), consoleLines);
  }

  @Test
  public void aReplyIsPrintedAsItsStatusAndEachLineOfItsBody() throws IOException {
    body = "cancelled\r\njob 42\n";

    ProcessManager.printCancelReply("Prediction", reply(), null);

    assertEquals(Arrays.asList(
        "Prediction job cancelled successfully (response code: 200)",
        "  Prediction cancel response: cancelled",
        "  Prediction cancel response: job 42"), consoleLines);
  }

  @Test
  public void anEmptyBodyPrintsNoResponseLines() throws IOException {
    status = 404;

    ProcessManager.printCancelReply("Training", reply(), null);

    assertEquals(
        Collections.singletonList("Training job cancellation returned code: 404"),
        consoleLines);
  }
}
