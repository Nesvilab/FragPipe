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

import com.google.gson.JsonElement;
import com.google.gson.JsonNull;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.io.IOException;
import java.io.InputStream;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.function.Supplier;

/**
 * Lists the releases of a GitHub repository through the GraphQL API, downloads their assets through the REST API, and
 * reads other REST resources as JSON (checkToolCommits compares commits with it). A private repository's
 * {@code browser_download_url} returns 404, so an asset is fetched by its id with
 * {@code Accept: application/octet-stream}. GitHub answers that with a redirect to signed object
 * storage, which rejects a second credential, so the token goes only to the API's own host.
 */
final class GitHubReleases {

  private static final int MAX_REDIRECTS = 5;

  /** The most releases GitHub returns in one page. */
  static final int PAGE_SIZE = 100;

  /**
   * The release list ordered by CREATED_AT, newest first, as gh release list reads it. GitHub's default order, which
   * GET /releases and a GraphQL list without orderBy share, left msbooster-1.13.1 out for 85 min after it was
   * published, and Tool updates run 46928448247 missed it; the list ordered by CREATED_AT showed it. A page of
   * GET /releases can also hold fewer releases than asked for with more to come (98 of 100, then 45), which ended the
   * old read after its first page, so the pages are followed by their cursor until GitHub says there are no more.
   */
  static final String RELEASES_QUERY = """
      query($owner: String!, $name: String!, $endCursor: String) {
        repository(owner: $owner, name: $name) {
          releases(first: %d, after: $endCursor, orderBy: {field: CREATED_AT, direction: DESC}) {
            nodes { tagName isPrerelease isDraft }
            pageInfo { hasNextPage endCursor }
          }
        }
      }
      """.formatted(PAGE_SIZE);

  /** A published release: its tag, and whether GitHub marks it a prerelease. */
  record Release(String tag, boolean prerelease) {
  }

  /** The release exists, but has no asset of the name asked for. */
  static final class NoSuchAssetException extends ToolFetchException {

    NoSuchAssetException(String message) {
      super(message);
    }
  }

  private final String api;
  private final Supplier<String> token;
  private final HttpClient http = HttpClient.newBuilder()
      .followRedirects(HttpClient.Redirect.NEVER)
      .connectTimeout(Duration.ofSeconds(30))
      .build();

  GitHubReleases(URI api, Supplier<String> token) {
    this.api = api.toString().replaceAll("/+$", "");
    this.token = token;
  }

  /**
   * Saves asset {@code assetName} of release {@code tag} in {@code repo} (owner/name) to {@code target}.
   *
   * @throws NoSuchAssetException when the release has no such asset
   */
  void download(String repo, String tag, String assetName, Path target) throws IOException {
    HttpResponse<InputStream> lookup = get(api + "/repos/" + repo + "/releases/tags/" + tag, "application/vnd.github+json");
    if (lookup.statusCode() == 404) {
      lookup.body().close();
      throw new ToolFetchException("Release " + tag + " is not in " + repo + ", or the token cannot read it (HTTP 404)");
    }
    JsonObject release;
    try (InputStream in = ok(lookup)) {
      release = JsonParser.parseString(new String(in.readAllBytes(), StandardCharsets.UTF_8)).getAsJsonObject();
    }
    long id = -1;
    List<String> names = new ArrayList<>();
    for (JsonElement a : release.getAsJsonArray("assets")) {
      String name = a.getAsJsonObject().get("name").getAsString();
      names.add(name);
      if (assetName.equals(name)) {
        id = a.getAsJsonObject().get("id").getAsLong();
      }
    }
    if (id < 0) {
      throw new NoSuchAssetException("Release " + tag + " in " + repo + " has no asset " + assetName + "; it has "
          + (names.isEmpty() ? "none" : String.join(", ", names)));
    }
    try (InputStream in = ok(get(api + "/repos/" + repo + "/releases/assets/" + id, "application/octet-stream"))) {
      Files.copy(in, target, StandardCopyOption.REPLACE_EXISTING);
    }
  }

  /**
   * Every published release of {@code repo} (owner/name), page by page. Drafts, which only those who can push to the
   * repository see, are left out: they are uploads that publish-payload.yml has not made into releases yet.
   */
  List<Release> releases(String repo) throws IOException {
    String[] ownerName = repo.split("/", 2);
    List<Release> releases = new ArrayList<>();
    JsonElement cursor = JsonNull.INSTANCE;
    while (true) {
      JsonObject variables = new JsonObject();
      variables.addProperty("owner", ownerName[0]);
      variables.addProperty("name", ownerName.length > 1 ? ownerName[1] : "");
      variables.add("endCursor", cursor);
      JsonObject request = new JsonObject();
      request.addProperty("query", RELEASES_QUERY);
      request.add("variables", variables);
      JsonObject answer;
      try (InputStream in = ok(post(graphql(), request.toString()))) {
        answer = JsonParser.parseString(new String(in.readAllBytes(), StandardCharsets.UTF_8)).getAsJsonObject();
      }
      JsonObject list = object(object(object(answer, "data"), "repository"), "releases");
      if (list == null || answer.has("errors")) {
        String errors = graphqlErrors(answer);
        throw new ToolFetchException("Cannot list the releases of " + repo
            + (errors.isEmpty() ? ": GitHub's answer has no release list" : errors)
            + (deniedOrMissing(answer) ? " (it does not exist, or the token cannot read it)" : ""));
      }
      for (JsonElement e : list.getAsJsonArray("nodes")) {
        JsonObject r = e.getAsJsonObject();
        if (!flag(r, "isDraft")) {
          releases.add(new Release(r.get("tagName").getAsString(), flag(r, "isPrerelease")));
        }
      }
      JsonObject pageInfo = list.getAsJsonObject("pageInfo");
      if (!flag(pageInfo, "hasNextPage")) {
        return releases;
      }
      cursor = pageInfo.get("endCursor");
    }
  }

  /** The GraphQL API beside the REST one: /graphql on api.github.com, /api/graphql on GitHub Enterprise Server. */
  private String graphql() {
    return api.endsWith("/api/v3") ? api.substring(0, api.length() - "v3".length()) + "graphql" : api + "/graphql";
  }

  /** Member {@code name} of {@code o} when both are JSON objects, else null. */
  private static JsonObject object(JsonObject o, String name) {
    return o != null && o.has(name) && o.get(name).isJsonObject() ? o.getAsJsonObject(name) : null;
  }

  /** The errors of a GraphQL answer, empty when it has none. */
  private static List<JsonObject> errors(JsonObject answer) {
    List<JsonObject> errors = new ArrayList<>();
    if (answer.has("errors") && answer.get("errors").isJsonArray()) {
      for (JsonElement e : answer.getAsJsonArray("errors")) {
        if (e.isJsonObject()) {
          errors.add(e.getAsJsonObject());
        }
      }
    }
    return errors;
  }

  /** The messages of a GraphQL answer's errors as ": ...", or empty when it has none. */
  private static String graphqlErrors(JsonObject answer) {
    List<String> messages = new ArrayList<>();
    for (JsonObject e : errors(answer)) {
      if (e.has("message")) {
        messages.add(e.get("message").getAsString());
      }
    }
    return messages.isEmpty() ? "" : ": " + String.join("; ", messages);
  }

  /**
   * Whether GitHub turned the read down as a missing repository or one the token cannot read (NOT_FOUND, FORBIDDEN).
   * GitHub answers other errors, such as RATE_LIMITED or a timeout, with HTTP 200 too.
   */
  private static boolean deniedOrMissing(JsonObject answer) {
    for (JsonObject e : errors(answer)) {
      if (e.has("type") && e.get("type").isJsonPrimitive()
          && List.of("NOT_FOUND", "FORBIDDEN").contains(e.get("type").getAsString())) {
        return true;
      }
    }
    return false;
  }

  /**
   * The JSON GitHub answers for {@code path} under the API, such as /repos/owner/name/compare/a...b?page=2. Any status
   * but 2xx fails with the status and GitHub's message.
   */
  JsonElement getJson(String path) throws IOException {
    HttpResponse<InputStream> response = get(api + path, "application/vnd.github+json");
    if (response.statusCode() / 100 != 2) {
      String body;
      try (InputStream in = response.body()) {
        body = new String(in.readNBytes(2000), StandardCharsets.UTF_8).trim();
      }
      throw new ToolFetchException("GET " + path.replaceAll("\\?.*", "") + " returned HTTP " + response.statusCode()
          + message(body) + (response.statusCode() == 404 ? " (it does not exist, or the token cannot read it)" : ""));
    }
    try (InputStream in = response.body()) {
      return JsonParser.parseString(new String(in.readAllBytes(), StandardCharsets.UTF_8));
    }
  }

  /** GitHub's "message" in an error body, else the start of the body, as ": ..."; empty for an empty body. */
  private static String message(String body) {
    if (body.isEmpty()) {
      return "";
    }
    try {
      JsonElement json = JsonParser.parseString(body);
      if (json.isJsonObject() && json.getAsJsonObject().has("message")) {
        return ": " + json.getAsJsonObject().get("message").getAsString();
      }
    } catch (RuntimeException e) {
      // not JSON: give the body itself
    }
    return ": " + (body.length() > 200 ? body.substring(0, 200) + "..." : body);
  }

  private static boolean flag(JsonObject o, String name) {
    return o.has(name) && !o.get(name).isJsonNull() && o.get(name).getAsBoolean();
  }

  /** The body of a successful response; otherwise fails with the status and the start of the body. */
  private static InputStream ok(HttpResponse<InputStream> response) throws IOException {
    if (response.statusCode() / 100 == 2) {
      return response.body();
    }
    String body;
    try (InputStream in = response.body()) {
      body = new String(in.readNBytes(500), StandardCharsets.UTF_8).trim();
    }
    throw new ToolFetchException(response.request().method() + " " + withoutQuery(response.uri()) + " returned HTTP "
        + response.statusCode() + (body.isEmpty() ? "" : ": " + body));
  }

  /** A redirect target is a signed URL; its query is a credential, so messages leave it out. */
  private static String withoutQuery(URI uri) {
    return uri.getScheme() + "://" + uri.getAuthority() + uri.getPath();
  }

  /** A GET that follows redirects, with the token only on the API's own origin. */
  private HttpResponse<InputStream> get(String url, String accept) throws IOException {
    URI uri = URI.create(url);
    for (int hop = 0; hop <= MAX_REDIRECTS; hop++) {
      HttpRequest.Builder request = HttpRequest.newBuilder(uri)
          .header("Accept", accept)
          .header("User-Agent", "FragPipe-fetchTools")
          .header("X-GitHub-Api-Version", "2022-11-28");
      if (sameOrigin(uri, URI.create(api))) {
        request.header("Authorization", "Bearer " + token.get());
      }
      HttpResponse<InputStream> response = send(request.build());
      int status = response.statusCode();
      if (status / 100 == 3) {
        response.body().close();
        URI from = uri;
        uri = uri.resolve(response.headers().firstValue("Location").orElseThrow(() -> new ToolFetchException(
            "GET " + withoutQuery(from) + " returned HTTP " + status + " without a Location header")));
        continue;
      }
      return response;
    }
    throw new IOException("Too many redirects for " + url);
  }

  /** A POST of {@code json} to the API's own origin, with the token. */
  private HttpResponse<InputStream> post(String url, String json) throws IOException {
    return send(HttpRequest.newBuilder(URI.create(url))
        .header("Accept", "application/json")
        .header("Content-Type", "application/json")
        .header("User-Agent", "FragPipe-fetchTools")
        .header("Authorization", "Bearer " + token.get())
        .POST(HttpRequest.BodyPublishers.ofString(json, StandardCharsets.UTF_8))
        .build());
  }

  private HttpResponse<InputStream> send(HttpRequest request) throws IOException {
    try {
      return http.send(request, HttpResponse.BodyHandlers.ofInputStream());
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IOException("Interrupted while downloading " + request.uri(), e);
    }
  }

  private static boolean sameOrigin(URI a, URI b) {
    return Objects.equals(a.getScheme(), b.getScheme()) && Objects.equals(a.getHost(), b.getHost())
        && a.getPort() == b.getPort();
  }
}
