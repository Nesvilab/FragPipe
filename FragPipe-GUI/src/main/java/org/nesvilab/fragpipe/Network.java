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

import java.io.Closeable;
import java.io.IOException;
import java.net.ProxySelector;
import java.util.Collections;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.TimeUnit;
import okhttp3.OkHttpClient;
import okhttp3.Request;
import okhttp3.Response;
import okhttp3.ResponseBody;
import okio.Source;

/**
 * The one place FragPipe's own JVM talks HTTP: the startup properties fetch, FragPipe's update
 * packages, and cancelling a prediction-server job. Every public method asks the edition first. Without
 * remote services it returns an empty result, opens no connection and throws nothing, so a caller
 * that got past its own {@link NetworkFlags} gate still sends nothing. NetworkCallSitesTest keeps
 * the HTTP APIs out of every other class.
 *
 * <p>The package-private overloads take the edition so both editions are testable; the public
 * methods pass {@link Edition#CURRENT}. The OkHttp client is created on first use, so an edition
 * without remote services never allocates it.
 */
public final class Network {

  /** OkHttp's own default, used when the caller has no opinion. */
  private static final int DEFAULT_TIMEOUT_MS = 10_000;

  private Network() {
  }

  /** Holder idiom: the client exists only once a request is actually made. */
  private static final class Client {
    static final OkHttpClient INSTANCE = new OkHttpClient();
  }

  /** The answer to a request. Close it when done; whatever of the body was not read is discarded. */
  public static final class Reply implements Closeable {

    private final Response response;
    private final ResponseBody body;

    private Reply(Response response, ResponseBody body) {
      this.response = response;
      this.body = body;
    }

    public int code() {
      return response.code();
    }

    /** Whether the status is 2xx. */
    public boolean isSuccessful() {
      return response.isSuccessful();
    }

    /** Bytes in the body, or -1 when the server did not say. */
    public long contentLength() {
      return body.contentLength();
    }

    /** The body as a stream, for a caller that writes it to a file as it arrives. */
    public Source body() {
      return body.source();
    }

    /** The whole body as text, decoded as the response declares (UTF-8 when it does not). */
    public String bodyText() throws IOException {
      return body.string();
    }

    @Override
    public void close() {
      response.close();
    }
  }

  /** GET {@code url} with the default timeout. */
  public static Optional<Reply> get(String url) throws IOException {
    return get(Edition.CURRENT, url, Collections.emptyMap(), DEFAULT_TIMEOUT_MS);
  }

  /** GET {@code url} with the given request headers, waiting {@code timeoutMs} to connect and to read. */
  public static Optional<Reply> get(String url, Map<String, String> headers, int timeoutMs)
      throws IOException {
    return get(Edition.CURRENT, url, headers, timeoutMs);
  }

  static Optional<Reply> get(Edition edition, String url, Map<String, String> headers,
      int timeoutMs) throws IOException {
    if (!edition.allowsRemoteServices()) {
      return Optional.empty();
    }
    final Request.Builder request = new Request.Builder().url(url);
    headers.forEach(request::header);
    return Optional.of(execute(request.build(), timeoutMs));
  }

  /** GET {@code url} and return its body as text; a status other than 2xx is an {@link IOException}. */
  public static Optional<String> getText(String url) throws IOException {
    return getText(Edition.CURRENT, url, DEFAULT_TIMEOUT_MS);
  }

  public static Optional<String> getText(String url, int timeoutMs) throws IOException {
    return getText(Edition.CURRENT, url, timeoutMs);
  }

  static Optional<String> getText(Edition edition, String url, int timeoutMs) throws IOException {
    final Optional<Reply> maybeReply = get(edition, url, Collections.emptyMap(), timeoutMs);
    if (!maybeReply.isPresent()) {
      return Optional.empty();
    }
    try (Reply reply = maybeReply.get()) {
      if (!reply.isSuccessful()) {
        throw new IOException("HTTP " + reply.code() + " from " + url);
      }
      return Optional.of(reply.bodyText());
    }
  }

  private static Reply execute(Request request, int timeoutMs) throws IOException {
    final Response response = client(timeoutMs).newCall(request).execute();
    final ResponseBody body = response.body();
    if (body == null) {
      // OkHttp promises a body on every executed call; checked here once so callers need not.
      response.close();
      throw new IllegalStateException("Null response body from " + request.url());
    }
    return new Reply(response, body);
  }

  /**
   * A per-call view of the shared client. The proxy selector is re-read each time, as a fresh
   * client would, so a selector installed afterwards (NetworkFlagsTest records attempts with one)
   * still sees every attempt.
   */
  private static OkHttpClient client(int timeoutMs) {
    final OkHttpClient.Builder builder = Client.INSTANCE.newBuilder()
        .connectTimeout(timeoutMs, TimeUnit.MILLISECONDS)
        .readTimeout(timeoutMs, TimeUnit.MILLISECONDS);
    final ProxySelector proxySelector = ProxySelector.getDefault();
    if (proxySelector != null) {
      builder.proxySelector(proxySelector);
    }
    return builder.build();
  }
}
