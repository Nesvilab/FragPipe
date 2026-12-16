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

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;
import static org.nesvilab.fragpipe.EditionTextAssert.assertMentionsNoServer;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.cmd.CmdDeNovo;
import org.nesvilab.utils.OsUtils;

/**
 * Local FragNovo needs the binary and, per model, its weights ({@code theta.bin}), which hold the
 * model's RT branch, and its manifest; no model needs an {@code irt_branch/} folder. The weights are
 * a large file, so the usual broken install has everything except a real {@code theta.bin}. The
 * error has to name that file, and the tab must not offer Local when no model can run.
 */
public class FragNovoLocalTest {

  private static final String MODEL = "DDA";
  private static final String THETA = "DDA/theta.bin";
  private static final String MANIFEST = "DDA/theta_manifest.json";

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void engineAndModelsLiveInTheClientJarsFolder() {
    // tools/engines/fragnovo is lowercase on disk, as fetchTools names it. Windows hides a case mismatch, Linux
    // does not.
    String clientFolder = toolFolder(CmdDeNovo.JAR_FRAGNOVO_CLIENT);
    assertEquals("engines/fragnovo", clientFolder);
    assertEquals(clientFolder, toolFolder(FragNovoLocal.BIN.windows()));
    assertEquals(clientFolder, toolFolder(FragNovoLocal.BIN.linux()));
    assertEquals(clientFolder, toolFolder(FragNovoLocal.MODELS_DIR_REL));
  }

  @Test
  public void theBinaryIsTheOneForThisPlatform() {
    Path tools = tmp.getRoot().toPath();
    assertEquals(norm(tools.resolve(OsUtils.isWindows() ? "engines/fragnovo/windows/fragnovo.exe" : "engines/fragnovo/linux/fragnovo")),
        FragNovoLocal.binPath(tools));
  }

  @Test
  public void onlyTheMissingWeightsAreReported() throws IOException {
    Path tools = toolsWith(true, MANIFEST);
    assertEquals(Collections.singletonList(norm(models(tools).resolve(THETA))),
        FragNovoLocal.missingAssets(tools, "DDA"));
  }

  @Test
  public void aMissingBinaryIsReported() throws IOException {
    Path tools = toolsWith(false, complete(MODEL));
    assertEquals(Collections.singletonList(FragNovoLocal.binPath(tools)),
        FragNovoLocal.missingAssets(tools, "DDA"));
  }

  @Test
  public void aModelNeedsItsWeightsAndManifestToBeAvailable() throws IOException {
    List<String> files = new ArrayList<>(complete("diaPASEF"));
    files.addAll(without(complete(MODEL), THETA));
    files.addAll(without(complete("Nonspecific_ddaPASEF"), "Nonspecific_ddaPASEF/theta_manifest.json"));
    assertEquals(Collections.singletonList("diaPASEF"), FragNovoLocal.availableModelIds(toolsWith(true, files)));
  }

  @Test
  public void localExecutionNeedsTheEngineAndAtLeastOneModel() throws IOException {
    assertFalse("weights missing",
        FragNovoLocal.isLocalExecutionAvailable(toolsWith(true, without(complete(MODEL), THETA))));
    assertFalse("binary missing",
        FragNovoLocal.isLocalExecutionAvailable(toolsWith(false, complete(MODEL))));
    assertTrue(
        FragNovoLocal.isLocalExecutionAvailable(toolsWith(true, complete(MODEL))));
  }

  @Test
  public void aModelWithoutAnIrtBranchFolderIsCompleteAndListed() throws IOException {
    // the RT branch is part of theta.bin, so the weights and the manifest are the whole model
    Path tools = toolsWith(true, THETA, MANIFEST);
    assertFalse(Files.exists(models(tools).resolve(MODEL).resolve("irt_branch")));
    assertEquals(Collections.singletonList(MODEL), FragNovoLocal.availableModelIds(tools));
    assertTrue(FragNovoLocal.isLocalExecutionAvailable(tools));
    assertEquals(Collections.emptyList(), FragNovoLocal.missingAssets(tools, MODEL));
    assertNull(FragNovoLocal.missingAssetsMessage(tools, MODEL, Edition.FRAGPIPE));
  }

  @Test
  public void aModelWithoutItsManifestIsNotAvailableAndTheManifestIsReported() throws IOException {
    Path tools = toolsWith(true, THETA);
    assertEquals(Collections.emptyList(), FragNovoLocal.availableModelIds(tools));
    assertFalse(FragNovoLocal.isLocalExecutionAvailable(tools));
    assertEquals(Collections.singletonList(norm(models(tools).resolve(MANIFEST))),
        FragNovoLocal.missingAssets(tools, MODEL));
    String msg = FragNovoLocal.missingAssetsMessage(tools, MODEL, Edition.FRAGPIPE);
    assertTrue(msg, msg.contains(norm(models(tools).resolve(MANIFEST)).toString()));
    assertFalse("the weights are present and must not be listed: " + msg, msg.contains("theta.bin"));
    // the weights are installed, so the hint must not say that they are not
    assertTrue(msg, msg.contains("No complete FragNovo model is installed in " + norm(models(tools)) + "."));
  }

  @Test
  public void nothingMissingMeansNoMessage() throws IOException {
    Path tools = toolsWith(true, complete(MODEL));
    assertNull(FragNovoLocal.missingAssetsMessage(tools, "DDA", Edition.FRAGPIPE));
  }

  @Test
  public void messageNamesTheMissingWeightsAndTheModelsThatCanRun() throws IOException {
    List<String> files = new ArrayList<>(without(complete(MODEL), THETA));
    files.addAll(complete("diaPASEF"));
    Path tools = toolsWith(true, files);
    String msg = FragNovoLocal.missingAssetsMessage(tools, "DDA", Edition.FRAGPIPE);
    assertTrue(msg, msg.contains(norm(models(tools).resolve(THETA)).toString()));
    assertFalse("the manifest is present and must not be listed: " + msg, msg.contains("theta_manifest.json"));
    assertFalse("no model needs an irt_branch/ folder: " + msg, msg.contains("irt_branch"));
    assertFalse("the binary is present and must not be listed: " + msg, msg.contains(FragNovoLocal.binPath(tools).toString()));
    assertTrue(msg, msg.contains("diaPASEF"));
    assertFalse(msg, msg.toLowerCase().contains("onnx"));
    assertFalse(msg, msg.contains(".jar"));
  }

  @Test
  public void messageSaysNoCompleteModelIsInstalledWhenNoModelCanRun() throws IOException {
    Path tools = toolsWith(true, MANIFEST);
    String msg = FragNovoLocal.missingAssetsMessage(tools, "DDA", Edition.FRAGPIPE);
    assertTrue(msg, msg.contains("No complete FragNovo model is installed"));
    assertTrue(msg, msg.contains("Remote server"));
  }

  @Test
  public void messageNamesTheMissingBinary() throws IOException {
    Path tools = toolsWith(false, complete(MODEL));
    String msg = FragNovoLocal.missingAssetsMessage(tools, "DDA", Edition.FRAGPIPE);
    assertTrue(msg, msg.contains(FragNovoLocal.binPath(tools).toString()));
    assertTrue(msg, msg.contains("The FragNovo binary is not installed."));
  }

  @Test
  public void withoutAServerTheMessageOnlyAsksForTheMissingFiles() throws IOException {
    // FragPipePlus has no "Remote server" to fall back on
    Path tools = toolsWith(true, MANIFEST);
    String msg = FragNovoLocal.missingAssetsMessage(tools, "DDA", Edition.FRAGPIPEPLUS);
    assertTrue(msg, msg.contains(norm(models(tools).resolve(THETA)).toString()));
    assertTrue(msg, msg.contains("No complete FragNovo model is installed"));
    assertTrue(msg, msg.contains("Install the missing files"));
    assertMentionsNoServer(msg.replace(norm(tools).toString(), "<tools>"));
  }

  @Test
  public void messagePathsAreNormalized() throws IOException {
    // An installed FragPipe finds tools/ as <install>/lib/../tools.
    Path tools = toolsWith(true, MANIFEST);
    Files.createDirectories(tools.resolveSibling("lib"));
    Path viaLib = tools.resolveSibling("lib").resolve("..").resolve(tools.getFileName());
    String msg = FragNovoLocal.missingAssetsMessage(viaLib, "DDA", Edition.FRAGPIPE);
    assertFalse(msg, msg.contains("lib" + File.separator + ".."));
  }

  @Test
  public void aGitLfsPointerIsNotAModel() throws IOException {
    // A checkout from before tools/ left git, cloned without git-lfs, holds a ~130-byte pointer file in place of
    // the weights until fetchTools replaces it.
    Path tools = toolsWith(true, complete(MODEL));
    Path theta = models(tools).resolve(THETA);
    Files.write(theta, ("version https://git-lfs.github.com/spec/v1\n"
        + "oid sha256:0000000000000000000000000000000000000000000000000000000000000000\n"
        + "size 129022099\n").getBytes(StandardCharsets.US_ASCII));

    assertEquals(Collections.emptyList(), FragNovoLocal.availableModelIds(tools));
    assertFalse(FragNovoLocal.isLocalExecutionAvailable(tools));
    assertEquals(Collections.singletonList(norm(theta)), FragNovoLocal.missingAssets(tools, MODEL));
    String msg = FragNovoLocal.missingAssetsMessage(tools, "DDA", Edition.FRAGPIPE);
    assertTrue(msg, msg.contains("gradlew fetchTools"));
  }

  @Test
  public void aServerRunNeedsTheClientJarAndTheBinaryOnlyWhenItRunsHere() throws IOException {
    Path tools = toolsWith(false);
    // the client is found by its version, so a missing one is named by its pattern
    String pattern = String.join(File.separator, norm(tools).toString(), "engines", "fragnovo", "FragNovo-client-*.jar");

    String msg = FragNovoLocal.missingRemoteAssetsMessage(tools, CmdDeNovo.JAR_FRAGNOVO_CLIENT, false);
    assertTrue(msg, msg.contains(pattern));
    assertFalse(msg, msg.contains(FragNovoLocal.binPath(tools).toString()));

    write(tools.resolve("engines/fragnovo/FragNovo-client-2.1.0.jar"));
    assertNull(FragNovoLocal.missingRemoteAssetsMessage(tools, CmdDeNovo.JAR_FRAGNOVO_CLIENT, false));
    msg = FragNovoLocal.missingRemoteAssetsMessage(tools, CmdDeNovo.JAR_FRAGNOVO_CLIENT, true);
    assertTrue(msg, msg.contains(FragNovoLocal.binPath(tools).toString()));
    assertFalse(msg, msg.contains("FragNovo-client"));
  }

  /** Every file a local run of {@code model} needs, relative to {@code fragnovo/models}. */
  private static List<String> complete(String model) {
    return Arrays.asList(model + "/theta.bin", model + "/theta_manifest.json");
  }

  private static List<String> without(List<String> files, String... absent) {
    List<String> kept = new ArrayList<>(files);
    kept.removeAll(Arrays.asList(absent));
    return kept;
  }

  private Path toolsWith(boolean binary, List<String> modelFiles) throws IOException {
    return toolsWith(binary, modelFiles.toArray(new String[0]));
  }

  /** A tools folder with the binary if {@code binary}, and these files under {@code fragnovo/models}. */
  private Path toolsWith(boolean binary, String... modelFiles) throws IOException {
    Path tools = tmp.newFolder().toPath();
    Files.createDirectories(models(tools));
    if (binary) {
      write(FragNovoLocal.binPath(tools));
    }
    for (String f : modelFiles) {
      write(models(tools).resolve(f));
    }
    return tools;
  }

  private static Path models(Path tools) {
    return tools.resolve(FragpipeLocations.inTools(FragNovoLocal.MODELS_DIR_REL));
  }

  private static void write(Path file) throws IOException {
    Files.createDirectories(file.getParent());
    Files.write(file, new byte[] {1, 2, 3});
  }

  /** The tool's folder in tools/ of a path in the installation, such as {@code engines/fragnovo}. */
  private static String toolFolder(String path) {
    String relPath = FragpipeLocations.inTools(path);
    return relPath.substring(0, relPath.indexOf('/', relPath.indexOf('/') + 1));
  }

  private static Path norm(Path p) {
    return p.toAbsolutePath().normalize();
  }
}
