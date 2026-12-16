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
import java.net.URI;
import java.nio.file.Path;
import java.util.Set;
import java.util.stream.Collectors;
import org.gradle.api.file.DirectoryProperty;
import org.gradle.api.provider.Property;
import org.gradle.api.provider.SetProperty;
import org.gradle.api.tasks.Input;
import org.gradle.api.tasks.Internal;
import org.gradle.api.tasks.TaskAction;
import org.gradle.api.tasks.UntrackedTask;

/**
 * Downloads the tools pinned in components.json from their FragPipe-tools releases, checks each sha256,
 * and unpacks them into the repository's tools/ folder (see {@link ToolFetcher}).
 */
@UntrackedTask(because = "every run checks the cached assets, and each tool's folder against them")
public abstract class FetchToolsTask extends ComponentsTask {

  /**
   * The start of the warning for each asset skipped as not released yet ({@link #getSkipUnreleased}), which Verify
   * components looks for in the output.
   */
  public static final String UNRELEASED = "Not released yet, so not fetched (components.json pins no sha256):";

  /** The repository root, where each component's dest is resolved. */
  @Internal
  public abstract DirectoryProperty getRoot();

  /** .tools-cache: downloaded assets, named by sha256. */
  @Internal
  public abstract DirectoryProperty getCacheDir();

  /** The components to fetch; empty fetches all of them. */
  @Input
  public abstract SetProperty<String> getComponents();

  /** The GitHub REST API. */
  @Input
  public abstract Property<String> getApiUrl();

  /**
   * Whether root holds the fetched tools and nothing else, as a package's build/fetched/&lt;platform&gt; does: the
   * fetch then also deletes everything else in it ({@link ToolFetcher#fetchExactly}). Never the repository root,
   * which holds the checkout.
   */
  @Input
  public abstract Property<Boolean> getExactly();

  /**
   * Whether an asset not released yet is skipped with a warning instead of failing the fetch: one with no sha256 in
   * components.json, such as the placeholder of a commercial build FragPipe-tools does not publish yet, that its
   * release does not have ({@link ToolFetcher#ToolFetcher(URI, java.util.function.Supplier, Path, boolean)}). For
   * Verify components, which checks what is released; a package, which would lack the tool, never skips one.
   */
  @Input
  public abstract Property<Boolean> getSkipUnreleased();

  public FetchToolsTask() {
    getComponents().convention(Set.of());
    getApiUrl().convention("https://api.github.com");
    getExactly().convention(false);
    getSkipUnreleased().convention(false);
  }

  @TaskAction
  public void fetch() throws IOException {
    Components.Resolved resolved = resolved();
    ToolFetcher fetcher = new ToolFetcher(URI.create(getApiUrl().get()), GitHubToken.fromEnvironment(),
        getCacheDir().get().getAsFile().toPath(), getSkipUnreleased().get());
    Set<String> names = getComponents().get();
    if (getExactly().get()) {
      Path root = getRoot().get().getAsFile().toPath().toAbsolutePath().normalize();
      Path manifestFolder = getManifest().get().getAsFile().toPath().toAbsolutePath().normalize().getParent();
      if (!names.isEmpty() || manifestFolder.startsWith(root)) {
        throw new IllegalStateException(getPath() + ": exactly fetches every component into a folder of its own, not "
            + (names.isEmpty() ? root + ", which holds components.json" : "only " + names));
      }
      fetcher.fetchExactly(resolved, root);
    } else if (names.isEmpty()) {
      fetcher.fetch(resolved, getRoot().get().getAsFile().toPath());
    } else {
      fetcher.fetch(resolved, getRoot().get().getAsFile().toPath(), names);
    }
    String fetched = resolved.components().stream().map(Components.ResolvedComponent::name)
        .filter(n -> names.isEmpty() || names.contains(n)).collect(Collectors.joining(", "));
    getLogger().lifecycle("components.json ({} {}): {}", getPlatform().get(), getEdition().get(),
        fetched.isEmpty() ? "no tools to fetch" : "fetched " + fetched);
    for (String asset : fetcher.unreleased()) {
      getLogger().warn("{} {}", UNRELEASED, asset);
    }
  }
}
