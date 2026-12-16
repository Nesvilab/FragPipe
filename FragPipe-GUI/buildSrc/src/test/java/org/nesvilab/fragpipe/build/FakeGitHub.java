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

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.OutputStream;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * The parts of the GitHub REST and GraphQL APIs that fetchTools and checkToolUpdates use, served on localhost, with
 * GitHub's rules for a private repository: without the bearer token a release is "Not Found", and GraphQL cannot
 * resolve the repository, as GitHub answers a token that cannot read it; an asset's URL returns its metadata unless
 * asked for {@code application/octet-stream}, and the bytes come from a redirect to another host that rejects an
 * Authorization header, as GitHub's signed object storage URLs do. Both release lists give the newest first: the REST
 * one by page number, in GitHub's default order, and the GraphQL one by a cursor, in the order its query asks for.
 */
final class FakeGitHub implements AutoCloseable {

  static final String REPO = "Nesvilab/FragPipe-tools";

  private final String token;
  private final HttpServer api;
  private final HttpServer objects;
  private final Map<String, List<Integer>> releases = new ConcurrentHashMap<>();
  private final Map<Integer, String> assetNames = new ConcurrentHashMap<>();
  private final Map<Integer, byte[]> assetBytes = new ConcurrentHashMap<>();
  private final List<String> downloads = Collections.synchronizedList(new ArrayList<>());
  /** Every release as the release list gives it, oldest first: tag, prerelease, draft. */
  private final List<Object[]> listed = Collections.synchronizedList(new ArrayList<>());
  private final List<String> cursors = Collections.synchronizedList(new ArrayList<>());
  private final List<String> graphqlPaths = Collections.synchronizedList(new ArrayList<>());
  private final Set<String> leftOutOfDefaultOrder = ConcurrentHashMap.newKeySet();
  private volatile int shortPages;
  private volatile int graphqlStatus;
  private volatile String graphqlBody;
  private int nextId = 1000;
  private volatile boolean redirectWithoutLocation;

  FakeGitHub(String token) throws IOException {
    this.token = token;
    InetSocketAddress localhost = new InetSocketAddress(InetAddress.getLoopbackAddress(), 0);
    api = HttpServer.create(localhost, 0);
    objects = HttpServer.create(localhost, 0);
    api.createContext("/", this::handleApi);
    objects.createContext("/", this::handleObject);
    api.start();
    objects.start();
  }

  URI apiUrl() {
    return URI.create("http://127.0.0.1:" + api.getAddress().getPort());
  }

  /** Publishes release {@code tag} with one asset; returns the asset's sha256. */
  synchronized String release(String tag, String assetName, byte[] bytes) {
    int id = nextId++;
    releases.computeIfAbsent(tag, t -> Collections.synchronizedList(new ArrayList<>())).add(id);
    assetNames.put(id, assetName);
    assetBytes.put(id, bytes);
    return sha256(bytes);
  }

  /** Adds a release without assets to the release list, which gives the newest first. */
  void listRelease(String tag, boolean prerelease, boolean draft) {
    listed.add(new Object[] {tag, prerelease, draft});
  }

  /** The cursor of each GraphQL release-list request, in order: "null" for the first page. */
  List<String> cursors() {
    return List.copyOf(cursors);
  }

  /** The path of each GraphQL request, in order. */
  List<String> graphqlPaths() {
    return List.copyOf(graphqlPaths);
  }

  /**
   * GitHub's default order leaves release {@code tag} out, as it left msbooster-1.13.1 out for minutes after it was
   * published: the REST list and a GraphQL list without orderBy CREATED_AT. The REST page still counts it, and so holds
   * one release fewer than asked for.
   */
  void leaveOutOfDefaultOrder(String tag) {
    leftOutOfDefaultOrder.add(tag);
  }

  /** Each page of either list but the last holds {@code size} releases, fewer than asked for, with more to come. */
  void shortPages(int size) {
    shortPages = size;
  }

  /** From now on GraphQL answers every request with HTTP {@code status} and {@code body}. */
  void answerGraphql(int status, String body) {
    graphqlBody = body;
    graphqlStatus = status;
  }

  /** From now on an asset's redirect to object storage comes without its Location header. */
  void redirectWithoutLocation() {
    redirectWithoutLocation = true;
  }

  /** The names of the assets whose bytes were downloaded, in order. */
  List<String> downloads() {
    return List.copyOf(downloads);
  }

  private void handleApi(HttpExchange ex) throws IOException {
    try (ex) {
      String path = ex.getRequestURI().getPath();
      if (path.equals("/graphql") || path.equals("/api/graphql")) {
        handleGraphql(ex);
        return;
      }
      if (!("Bearer " + token).equals(ex.getRequestHeaders().getFirst("Authorization"))) {
        send(ex, 404, "{\"message\": \"Not Found\"}");
        return;
      }
      String prefix = "/repos/" + REPO + "/releases/";
      if (path.equals("/repos/" + REPO + "/releases")) {
        String query = ex.getRequestURI().getQuery();
        Map<String, Integer> params = new LinkedHashMap<>();
        for (String p : query.split("&")) {
          String[] kv = p.split("=", 2);
          params.put(kv[0], Integer.parseInt(kv[1]));
        }
        int perPage = shortPages > 0 ? shortPages : params.get("per_page");
        int from = (params.get("page") - 1) * perPage;
        List<Object[]> newestFirst = new ArrayList<>(listed);
        Collections.reverse(newestFirst);
        JsonArray page = new JsonArray();
        for (Object[] r : newestFirst.subList(Math.min(from, newestFirst.size()), Math.min(from + perPage, newestFirst.size()))) {
          if (leftOutOfDefaultOrder.contains((String) r[0])) {
            continue;
          }
          JsonObject release = new JsonObject();
          release.addProperty("tag_name", (String) r[0]);
          release.addProperty("prerelease", (Boolean) r[1]);
          release.addProperty("draft", (Boolean) r[2]);
          page.add(release);
        }
        send(ex, 200, page.toString());
      } else if (path.startsWith(prefix + "tags/")) {
        List<Integer> ids = releases.get(path.substring((prefix + "tags/").length()));
        if (ids == null) {
          send(ex, 404, "{\"message\": \"Not Found\"}");
          return;
        }
        JsonArray assets = new JsonArray();
        for (int id : ids) {
          JsonObject a = new JsonObject();
          a.addProperty("id", id);
          a.addProperty("name", assetNames.get(id));
          a.addProperty("url", apiUrl() + prefix + "assets/" + id);
          assets.add(a);
        }
        JsonObject release = new JsonObject();
        release.addProperty("tag_name", path.substring((prefix + "tags/").length()));
        release.add("assets", assets);
        send(ex, 200, release.toString());
      } else if (path.startsWith(prefix + "assets/")) {
        int id = Integer.parseInt(path.substring((prefix + "assets/").length()));
        if (!"application/octet-stream".equals(ex.getRequestHeaders().getFirst("Accept"))) {
          send(ex, 200, "{\"id\": " + id + ", \"name\": \"" + assetNames.get(id) + "\"}");
          return;
        }
        if (!redirectWithoutLocation) {
          ex.getResponseHeaders().add("Location",
              "http://127.0.0.1:" + objects.getAddress().getPort() + "/object/" + id + "?X-Amz-Signature=fake");
        }
        ex.sendResponseHeaders(302, -1);
      } else {
        send(ex, 404, "{\"message\": \"Not Found\"}");
      }
    }
  }

  private static final Pattern FIRST = Pattern.compile("releases\\(first: (\\d+)");

  /** The release list, as releases(first:, after:, orderBy:) with nodes and pageInfo; the cursor is an offset. */
  private void handleGraphql(HttpExchange ex) throws IOException {
    if (!"POST".equals(ex.getRequestMethod())) {
      send(ex, 404, "{\"message\": \"Not Found\"}");
      return;
    }
    graphqlPaths.add(ex.getRequestURI().getPath());
    if (graphqlBody != null) {
      send(ex, graphqlStatus, graphqlBody);
      return;
    }
    JsonObject request = JsonParser.parseString(new String(ex.getRequestBody().readAllBytes(), StandardCharsets.UTF_8))
        .getAsJsonObject();
    String query = request.get("query").getAsString().replaceAll("\\s+", " ");
    JsonObject variables = request.getAsJsonObject("variables");
    JsonElement after = variables.get("endCursor");
    cursors.add(after == null || after.isJsonNull() ? "null" : after.getAsString());
    String repo = variables.get("owner").getAsString() + "/" + variables.get("name").getAsString();
    if (!("Bearer " + token).equals(ex.getRequestHeaders().getFirst("Authorization")) || !repo.equals(REPO)) {
      send(ex, 200, "{\"data\": {\"repository\": null}, \"errors\": [{\"type\": \"NOT_FOUND\", \"path\": [\"repository\"],"
          + " \"message\": \"Could not resolve to a Repository with the name '" + repo + "'.\"}]}");
      return;
    }
    boolean byCreatedAt = query.contains("orderBy: {field: CREATED_AT, direction: DESC}");
    List<Object[]> newestFirst = new ArrayList<>();
    for (Object[] r : new ArrayList<>(listed)) {
      if (byCreatedAt || !leftOutOfDefaultOrder.contains((String) r[0])) {
        newestFirst.add(0, r);
      }
    }
    Matcher first = FIRST.matcher(query);
    int size = shortPages > 0 ? shortPages : first.find() ? Integer.parseInt(first.group(1)) : 10;
    int from = after == null || after.isJsonNull() ? 0 : Integer.parseInt(after.getAsString().substring("cursor:".length()));
    int to = Math.min(from + size, newestFirst.size());
    JsonArray nodes = new JsonArray();
    for (Object[] r : newestFirst.subList(Math.min(from, to), to)) {
      JsonObject node = new JsonObject();
      node.addProperty("tagName", (String) r[0]);
      node.addProperty("isPrerelease", (Boolean) r[1]);
      node.addProperty("isDraft", (Boolean) r[2]);
      nodes.add(node);
    }
    JsonObject pageInfo = new JsonObject();
    pageInfo.addProperty("hasNextPage", to < newestFirst.size());
    pageInfo.addProperty("endCursor", "cursor:" + to);
    JsonObject list = new JsonObject();
    list.add("nodes", nodes);
    list.add("pageInfo", pageInfo);
    JsonObject repository = new JsonObject();
    repository.add("releases", list);
    JsonObject data = new JsonObject();
    data.add("repository", repository);
    JsonObject answer = new JsonObject();
    answer.add("data", data);
    send(ex, 200, answer.toString());
  }

  private void handleObject(HttpExchange ex) throws IOException {
    try (ex) {
      if (ex.getRequestHeaders().containsKey("Authorization")) {
        send(ex, 400, "<Error><Code>InvalidArgument</Code><Message>Only one auth mechanism allowed</Message></Error>");
        return;
      }
      int id = Integer.parseInt(ex.getRequestURI().getPath().substring("/object/".length()));
      downloads.add(assetNames.get(id));
      byte[] bytes = assetBytes.get(id);
      ex.sendResponseHeaders(200, bytes.length);
      try (OutputStream out = ex.getResponseBody()) {
        out.write(bytes);
      }
    }
  }

  private static void send(HttpExchange ex, int status, String body) throws IOException {
    byte[] bytes = body.getBytes(StandardCharsets.UTF_8);
    ex.sendResponseHeaders(status, bytes.length);
    try (OutputStream out = ex.getResponseBody()) {
      out.write(bytes);
    }
  }

  @Override
  public void close() {
    api.stop(0);
    objects.stop(0);
  }

  static String sha256(byte[] bytes) {
    try {
      return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException(e);
    }
  }

  /** A zip holding {@code pathsAndContents}: path, content, path, content, ... */
  static byte[] zip(String... pathsAndContents) {
    Map<String, String> entries = new LinkedHashMap<>();
    for (int i = 0; i < pathsAndContents.length; i += 2) {
      entries.put(pathsAndContents[i], pathsAndContents[i + 1]);
    }
    ByteArrayOutputStream bytes = new ByteArrayOutputStream();
    try (ZipOutputStream zip = new ZipOutputStream(bytes)) {
      for (Map.Entry<String, String> e : entries.entrySet()) {
        zip.putNextEntry(new ZipEntry(e.getKey()));
        zip.write(e.getValue().getBytes(StandardCharsets.UTF_8));
        zip.closeEntry();
      }
    } catch (IOException e) {
      throw new IllegalStateException(e);
    }
    return bytes.toByteArray();
  }
}
