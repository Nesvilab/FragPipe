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
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.net.Proxy;
import java.net.ProxySelector;
import java.net.SocketAddress;
import java.net.URI;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Properties;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.params.ThisAppProps;
import org.nesvilab.fragpipe.tools.fragger.MsfraggerProps;

/**
 * Verifies that {@code NetworkFlags.ENABLE_NETWORK = false} actually prevents FragPipe from
 * attempting any outbound connection on the gated code paths.
 *
 * <p>Approach: install a {@link ProxySelector} that records every URI the JVM asks about
 * before opening a socket. All of FragPipe's gated paths go through {@link Network}, whose OkHttp
 * client asks {@code ProxySelector.select(URI)} for a route before any DNS lookup or socket
 * attempt, so the recorder observes the intent to connect regardless of whether the network is
 * reachable. {@link Network} re-reads the default {@code ProxySelector} on every call, so the
 * recorder sees every would-be attempt even though the client outlives it; the positive control
 * below checks exactly that.
 */
public class NetworkFlagsTest {

  /**
   * A reserved name (RFC 2606) that never resolves, so no real host is ever contacted and the
   * attempt ends before any socket exists. An address would not do: the JDK's socket layer asks
   * the current default selector too, which would hide whether OkHttp's own lookup saw the recorder.
   */
  private static final String PROBE_HOST = "nowhere.invalid";
  private static final String PROBE_URL = "http://" + PROBE_HOST + "/probe";

  private static final class RecordingProxySelector extends ProxySelector {
    private final List<URI> selected = Collections.synchronizedList(new ArrayList<>());

    @Override
    public List<Proxy> select(URI uri) {
      selected.add(uri);
      return Collections.singletonList(Proxy.NO_PROXY);
    }

    @Override
    public void connectFailed(URI uri, SocketAddress sa, IOException ioe) {
      // no-op
    }

    List<URI> snapshot() {
      synchronized (selected) {
        return new ArrayList<>(selected);
      }
    }

    void clear() {
      selected.clear();
    }
  }

  private ProxySelector originalSelector;
  private RecordingProxySelector recorder;
  private boolean originalEnableNetwork;

  @Before
  public void install() {
    originalSelector = ProxySelector.getDefault();
    recorder = new RecordingProxySelector();
    ProxySelector.setDefault(recorder);
    originalEnableNetwork = NetworkFlags.ENABLE_NETWORK;
  }

  @After
  public void restore() {
    NetworkFlags.ENABLE_NETWORK = originalEnableNetwork;
    ProxySelector.setDefault(originalSelector);
  }

  /**
   * Sanity check: confirms the recorder observes an attempt made through {@link Network}, the
   * transport every gated path uses, and does so even when Network's client was built before the
   * recorder was installed. OkHttp asks the selector for a route before resolving the host, so the
   * URI is captured even though the name never resolves.
   */
  @Test
  public void recordingProxySelectorObservesAttemptsMadeThroughNetwork() {
    // build Network's client while the JVM's own selector is in place
    ProxySelector.setDefault(originalSelector);
    probeThroughNetwork();
    ProxySelector.setDefault(recorder);
    recorder.clear();

    probeThroughNetwork();

    List<URI> attempts = recorder.snapshot();
    assertFalse("positive control: recorder should have seen the outbound URI",
        attempts.isEmpty());
    assertEquals(PROBE_HOST, attempts.get(0).getHost());
  }

  /** One GET to {@link #PROBE_URL} through Network; it fails, which is all that is expected. */
  private static void probeThroughNetwork() {
    try {
      Network.get(Edition.FRAGPIPE, PROBE_URL, Collections.emptyMap(), 250) // keep the fail-fast path short
          .ifPresent(Network.Reply::close);
    } catch (IOException expected) {
      // the name does not resolve; only the attempt matters
    }
  }

  @Test
  public void flagDefaultsToEditionRemoteServices() {
    assertEquals("ENABLE_NETWORK should default to whether the edition allows remote services",
        Edition.CURRENT.allowsRemoteServices(), originalEnableNetwork);
  }

  @Test
  public void flagIsRuntimeMutable() {
    NetworkFlags.ENABLE_NETWORK = false;
    assertFalse(NetworkFlags.ENABLE_NETWORK);
    NetworkFlags.ENABLE_NETWORK = true;
    assertTrue(NetworkFlags.ENABLE_NETWORK);
  }

  /**
   * Covers the startup remote-properties fetch (fragpipe.info) and, transitively, the
   * {@code TabConfig.createPanelBottomLink} and {@code Fragpipe.createAboutBody} call sites,
   * since both reach {@link ThisAppProps#getRemoteProperties()}.
   */
  @Test
  public void thisAppPropsRemoteDoesNotAttemptConnection() {
    NetworkFlags.ENABLE_NETWORK = false;
    recorder.clear();

    Properties p = ThisAppProps.getRemoteProperties();

    assertNull("getRemoteProperties() must return null when network is disabled", p);
    assertNoOutbound();
  }

  @Test
  public void thisAppPropsMergedDoesNotAttemptConnection() {
    NetworkFlags.ENABLE_NETWORK = false;
    recorder.clear();

    Properties merged = ThisAppProps.getRemotePropertiesWithLocalDefaults();

    assertNotNull(merged);
    assertNotNull("local Bundle.properties should still be merged in",
        merged.getProperty("msfragger.gui.version"));
    assertNoOutbound();
  }

  @Test
  public void msfraggerPropsRemoteDoesNotAttemptConnection() {
    NetworkFlags.ENABLE_NETWORK = false;
    recorder.clear();

    assertNull(MsfraggerProps.getRemoteProperties());
    assertNoOutbound();
  }

  private void assertNoOutbound() {
    List<URI> attempts = recorder.snapshot();
    assertTrue("Expected zero outbound network attempts, but recorded: " + attempts,
        attempts.isEmpty());
  }
}
