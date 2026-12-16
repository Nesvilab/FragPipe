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

package org.nesvilab.fragpipe.tools.denovo;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.PlatformBinary;
import org.nesvilab.fragpipe.FragpipeLocations.VersionedTool;
import org.nesvilab.fragpipe.tools.fragger.Msfragger.Version;
import org.nesvilab.fragpipe.tools.probe.RustProbe;
import org.nesvilab.utils.OsUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * Locates the bundled FragNovo binary and its models in the FragPipe {@code tools/} directory. The
 * binary runs every step of a local run; with "Remote server" it still selects the training run,
 * augments the FASTA and merges the predictions into psm.tsv on this computer.
 *
 * <p>Resolved quietly (no error dialog on construction); missing-asset errors are surfaced at
 * run-configuration time in {@code CmdDeNovo} and {@code CmdDeNovoMerge}. All returned paths are
 * absolute and normalized.
 *
 * <p>Expected layout under {@code tools/}:
 * <pre>
 *   tools/engines/fragnovo/windows/fragnovo.exe
 *   tools/engines/fragnovo/linux/fragnovo
 *   tools/engines/fragnovo/models/&lt;model&gt;/theta.bin
 *   tools/engines/fragnovo/models/&lt;model&gt;/theta_manifest.json
 * </pre>
 * The folder name has to match {@code CmdDeNovo.JAR_FRAGNOVO_CLIENT} exactly, case included:
 * Windows finds a mismatched name anyway, Linux does not.
 *
 * <p>Every model's trained RT branch is part of its {@code theta.bin}, so the weights and the
 * manifest make a complete model. The binary still loads an {@code irt_branch/} folder over the
 * weights when a model has one, but no model needs it.
 *
 * @see org.nesvilab.fragpipe.tools.fragdia.FragDia
 */
public class FragNovoLocal {

  private static final Logger log = LoggerFactory.getLogger(FragNovoLocal.class);

  public static final PlatformBinary BIN = new PlatformBinary("tools/engines/fragnovo/windows/fragnovo.exe",
      "tools/engines/fragnovo/linux/fragnovo");
  /** The name FragPipe shows. */
  public static final String NAME = "FragNovo";
  /**
   * What {@code fragnovo -V} prints: "fragnovo 0.3.0", with "-Commercial" after the version in the
   * commercial build. Group 1 is the version, group 2 the suffix ({@link RustProbe}).
   */
  public static final Pattern VERSION_LINE = Pattern.compile("^fragnovo (\\S+?)(-Commercial)?$");
  /** Holds one folder per model, named as the model. */
  public static final String MODELS_DIR_REL = "tools/engines/fragnovo/models";
  /** First line of a Git LFS pointer file. Real pointers are about 130 bytes. */
  private static final String LFS_POINTER_HEADER = "version https://git-lfs.github.com/spec/v1";
  private static final long LFS_POINTER_MAX_BYTES = 1024;

  private FragNovoLocal() {}

  /** FragNovo comes as a native build for Windows and Linux; there is none for macOS. */
  public static boolean isPlatformSupported() {
    return OsUtils.isWindows() || OsUtils.isUnix();
  }

  /** The version and license of the FragNovo binary {@code bin} ({@link RustProbe}). */
  public static Version getVersion(Path bin) throws Exception {
    return RustProbe.probe(bin, VERSION_LINE, FragpipeLocations::locateLicense);
  }

  public static Path getDirTools() {
    return FragpipeLocations.get().getDirTools();
  }

  /** {@code tools/engines/fragnovo/models}. */
  public static Path getModelsDir() {
    return modelsDir(getDirTools());
  }

  /** The binary for this platform ({@link #BIN}). */
  public static Path binPath(Path dirTools) {
    return norm(dirTools).resolve(FragpipeLocations.inTools(BIN.forThisPlatform()));
  }

  /** What the binary's {@code --models} reads: one folder per model. */
  public static Path modelsDir(Path dirTools) {
    return norm(dirTools).resolve(FragpipeLocations.inTools(MODELS_DIR_REL));
  }

  /** Models whose weights and manifest are both usable in {@code dirTools}, sorted. */
  public static List<String> availableModelIds(Path dirTools) {
    Path dir = modelsDir(dirTools);
    if (!Files.isDirectory(dir)) {
      return Collections.emptyList();
    }
    try (Stream<Path> s = Files.list(dir)) {
      return s.filter(Files::isDirectory)
          .map(p -> p.getFileName().toString())
          .filter(id -> modelFiles(dirTools, id).stream().allMatch(FragNovoLocal::isUsable))
          .sorted()
          .collect(Collectors.toList());
    } catch (IOException e) {
      log.warn("Could not list FragNovo models dir {}", dir, e);
      return Collections.emptyList();
    }
  }

  /** True when the installed tools folder has the binary and at least one complete model. */
  public static boolean isLocalExecutionAvailable() {
    return isLocalExecutionAvailable(getDirTools());
  }

  public static boolean isLocalExecutionAvailable(Path dirTools) {
    return isUsable(binPath(dirTools)) && !availableModelIds(dirTools).isEmpty();
  }

  /** Files a local run of {@code modelId} needs that are absent: the binary, then the model's files. */
  public static List<Path> missingAssets(Path dirTools, String modelId) {
    return Stream.concat(Stream.of(binPath(dirTools)), modelFiles(dirTools, modelId).stream())
        .filter(p -> !isUsable(p))
        .collect(Collectors.toList());
  }

  /**
   * Why a local run of {@code modelId} cannot start, naming only the files that are absent, or
   * {@code null} when nothing is. The FragNovo server is offered as the way out only in an edition
   * that has one.
   */
  public static String missingAssetsMessage(Path dirTools, String modelId, Edition edition) {
    List<Path> missing = missingAssets(dirTools, modelId);
    if (missing.isEmpty()) {
      return null;
    }
    boolean binMissing = missing.contains(binPath(dirTools));
    boolean modelMissing = missing.size() > (binMissing ? 1 : 0);
    List<String> available = availableModelIds(dirTools);

    String hint;
    if (available.isEmpty()) {
      hint = "No complete FragNovo model is installed in " + modelsDir(dirTools) + ".";
    } else if (modelMissing) {
      hint = "Models installed for local execution: " + String.join(", ", available) + ".";
    } else {
      hint = "The FragNovo binary is not installed.";
    }

    return "Local FragNovo cannot run model '" + modelId + "' because these files are not installed:\n"
        + listing(missing) + "\n\n"
        + hint + "\n"
        + "Install the missing files"
        + edition.onlyWithRemoteServices(", or select \"Remote server\" on the FragNovo tab") + ".";
  }

  /**
   * The FragNovo-client jar in {@code dirTools}, found by a version pattern in tools/ such as
   * {@code tools/engines/fragnovo/FragNovo-client-*.jar}, or {@code null} when there is none.
   */
  public static Path clientJar(Path dirTools, String clientJarPattern) {
    VersionedTool jar = FragpipeLocations.locateVersioned(norm(dirTools), FragpipeLocations.inTools(clientJarPattern));
    return jar == null ? null : jar.path;
  }

  /**
   * Why a run on the FragNovo server cannot start, naming the files that are absent, or {@code null}
   * when nothing is: the FragNovo-client jar ({@link #clientJar}, named by its pattern when there is
   * none), and the binary when {@code needsBinary}, since it selects the training run and augments
   * the FASTA on this computer.
   */
  public static String missingRemoteAssetsMessage(Path dirTools, String clientJarPattern, boolean needsBinary) {
    List<String> missing = new ArrayList<>();
    Path client = clientJar(dirTools, clientJarPattern);
    if (client == null) {
      missing.add("  " + norm(dirTools) + File.separator + FragpipeLocations.inTools(clientJarPattern).replace('/', File.separatorChar));
    } else if (!isUsable(client)) {
      missing.add(listing(List.of(client)));
    }
    if (needsBinary && !isUsable(binPath(dirTools))) {
      missing.add(listing(List.of(binPath(dirTools))));
    }
    if (missing.isEmpty()) {
      return null;
    }
    return "FragNovo cannot run on the server because these files are not installed:\n"
        + String.join("\n", missing) + "\n\n"
        + (needsBinary ? "The FragNovo binary selects the training run and augments the FASTA on this computer.\n" : "")
        + "Install the missing files.";
  }

  /**
   * Why the predictions cannot be merged into psm.tsv, naming the binary, or {@code null} when it is
   * installed. The merge runs on this computer whichever execution mode predicted, so it needs the
   * binary in both; it needs no model. With a FASTA, the merge also augments it, and unchecking the
   * merge would only move FASTA augmentation, and the need for the binary, to FragNovo itself, so the
   * message then offers no such way out.
   *
   * @param augmentsFasta the run has a FASTA, which the merge augments after merging
   */
  public static String missingMergeAssetsMessage(Path dirTools, boolean augmentsFasta) {
    Path bin = binPath(dirTools);
    if (isUsable(bin)) {
      return null;
    }
    return "FragNovo cannot merge its predictions into psm.tsv because this file is not installed:\n"
        + listing(List.of(bin)) + "\n\n"
        + (augmentsFasta
            ? "The FragNovo binary merges the predictions into psm.tsv and then adds the de novo peptides that "
                + "differ from the database search to the FASTA, on this computer.\nInstall the missing file."
            : "The FragNovo binary merges the predictions into psm.tsv on this computer.\n"
                + "Install the missing file, or uncheck \"Merge de novo results into psm.tsv\" on the FragNovo tab.");
  }

  private static String listing(List<Path> files) {
    return files.stream()
        .map(p -> "  " + p + (isLfsPointer(p) ? "  (a Git LFS pointer, not the file; run 'gradlew fetchTools')" : ""))
        .collect(Collectors.joining("\n"));
  }

  private static List<Path> modelFiles(Path dirTools, String modelId) {
    Path dir = modelDir(dirTools, modelId);
    return List.of(dir.resolve("theta.bin"), dir.resolve("theta_manifest.json"));
  }

  /**
   * A regular file with real content, not a Git LFS pointer, which a checkout from before tools/ left git can
   * still hold in tools/ until fetchTools replaces it.
   */
  private static boolean isUsable(Path p) {
    return Files.isRegularFile(p) && !isLfsPointer(p);
  }

  private static boolean isLfsPointer(Path p) {
    try {
      if (!Files.isRegularFile(p) || Files.size(p) > LFS_POINTER_MAX_BYTES) {
        return false;
      }
      return new String(Files.readAllBytes(p), StandardCharsets.US_ASCII).startsWith(LFS_POINTER_HEADER);
    } catch (IOException e) {
      log.warn("Could not read {}", p, e);
      return false;
    }
  }

  private static Path modelDir(Path dirTools, String modelId) {
    return modelsDir(dirTools).resolve(modelId);
  }

  private static Path norm(Path p) {
    return p.toAbsolutePath().normalize();
  }
}
