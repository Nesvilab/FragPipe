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
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.io.File;
import java.io.IOException;
import java.io.Writer;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Properties;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.nesvilab.fragpipe.FragpipeLocations.VersionedTool;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.messages.MissingAssetsException;
import org.nesvilab.fragpipe.messages.NoteFragpipeCache;

/**
 * The tools folder is found as {@code <jar dir>/../tools}. Every tool path is built from it and ends
 * up in error dialogs, so leaving the ".." in makes them read as
 * {@code C:\FragPipe\FragPipe-24.1\lib\..\tools\...}.
 *
 * <p>Bundled tools are found by a version pattern such as {@code MSBooster-*.jar}, so that upgrading
 * one takes only swapping its jar. The version comes from the file found, because it is what the log
 * and saved workflows report. Only the pattern's own folder counts.
 */
public class FragpipeLocationsTest {

  @Rule
  public TemporaryFolder tmp = new TemporaryFolder();

  @Test
  public void toolsFolderIsAbsoluteAndNormalized() {
    Path tools = FragpipeLocations.get().getDirTools();
    assertEquals(tools.toAbsolutePath().normalize(), tools);
  }

  @Test
  public void installRootsSitBesideLib() throws IOException {
    Path install = tmp.newFolder("fragpipe-25.0").toPath().toAbsolutePath().normalize();

    FragpipeLocations locations = FragpipeLocations.forJar(install.resolve("lib/fragpipe-25.0.jar"), false,
        Collections.emptyList());

    assertEquals(install.resolve("tools"), locations.getDirTools());
    assertEquals(install.resolve("resources"), locations.getDirResources());
    assertEquals(install.resolve("lib"), locations.getDirLib());
    assertEquals(install.resolve("resources/glycan-databases"), locations.getDirGlycanDatabases());
  }

  /** In the IDE and in Gradle tests the GUI runs from its classes folder and uses the repository's folders. */
  @Test
  public void ideRootsAreTheRepositorysFolders() throws IOException {
    Path repo = tmp.newFolder("FragPipe").toPath().toAbsolutePath().normalize();
    Path classes = Files.createDirectories(repo.resolve("FragPipe-GUI/build/classes/java/main"));

    FragpipeLocations locations = FragpipeLocations.forJar(classes, true, Collections.emptyList());

    assertEquals(repo.resolve("tools"), locations.getDirTools());
    assertEquals(repo.resolve("resources"), locations.getDirResources());
    assertEquals(classes, locations.getDirLib());
  }

  /** Gradle runs the tests from the classes folder, with the shared jars on the class path only. */
  @Test
  public void runningGuiFindsSharedJarsOnItsClassPath() {
    List<Path> found = FragpipeLocations.checkMissing(Stream.of("lib/batmass-io-*.jar", "lib/commons-math3-*.jar"));

    assertEquals(2, found.size());
    assertTrue(found.get(0) + " is not batmass-io", found.get(0).getFileName().toString().startsWith("batmass-io-"));
    assertTrue(found.get(1) + " is not commons-math3",
        found.get(1).getFileName().toString().startsWith("commons-math3-"));
    for (Path jar : found) {
      assertTrue(jar + " is not a file", Files.isRegularFile(jar));
    }
  }

  /**
   * The GUI depends on every jar the tools share, so Gradle puts them on the test class path and the packages put
   * them in lib/. batmass-io comes from tools/lib, where fetchTools puts it; the others from Maven Central.
   */
  @Test
  public void everySharedJarIsADependencyOfTheGui() throws MissingAssetsException {
    List<Path> found = FragpipeLocations.get().tryLocate(Stream.of(ToolingUtils.BATMASS_IO_JAR,
        ToolingUtils.JFREECHART_JAR, ToolingUtils.COMMONS_MATH3_JAR, ToolingUtils.HIPPARCHUS_CORE_JAR,
        ToolingUtils.HIPPARCHUS_STAT_JAR));

    assertEquals(FragpipeLocations.get().getDirTools().resolve("lib"), found.get(0).getParent());
    assertEquals(Arrays.asList("jfreechart-1.5.3.jar", "commons-math3-3.6.1.jar", "hipparchus-core-1.8.jar",
            "hipparchus-stat-1.8.jar"),
        found.subList(1, found.size()).stream().map(p -> p.getFileName().toString()).collect(Collectors.toList()));
  }

  /**
   * IonQuant reads philosopher filter's peptide_target_decoy.parquet with the Parquet and Hadoop jars of the GUI. Each
   * pattern fits exactly one jar of the GUI's class path: the jars Gradle puts on the test class path, where the IDE
   * finds them too, are the ones a package puts in lib/, and a pattern that fit two of them could pick the wrong one.
   */
  @Test
  public void eachParquetReaderJarIsOneJarOfTheGui() throws IOException, MissingAssetsException {
    final Path emptyLib = tmp.newFolder("lib").toPath();
    final List<Path> jars = Arrays.stream(System.getProperty("java.class.path").split(File.pathSeparator))
        .filter(e -> e.endsWith(".jar")).map(e -> new File(e).toPath()).collect(Collectors.toList());
    for (String pattern : ToolingUtils.PARQUET_READER_JARS) {
      assertTrue(pattern, pattern.startsWith("lib/"));
      final String fn = pattern.substring("lib/".length());
      final List<Path> fits = jars.stream()
          .filter(jar -> FragpipeLocations.locateLib(emptyLib, Collections.singletonList(jar), fn) != null)
          .collect(Collectors.toList());
      assertEquals(pattern + " fits " + fits, 1, fits.size());
    }
    assertEquals(ToolingUtils.PARQUET_READER_JARS.length,
        FragpipeLocations.get().tryLocate(Stream.of(ToolingUtils.PARQUET_READER_JARS)).size());
  }

  @Test
  public void runningRootsAreAbsoluteAndNormalized() {
    FragpipeLocations locations = FragpipeLocations.get();
    for (Path root : Arrays.asList(locations.getDirTools(), locations.getDirResources(), locations.getDirLib())) {
      assertEquals(root.toAbsolutePath().normalize(), root);
    }
    assertEquals(locations.getDirTools().resolveSibling("resources"), locations.getDirResources());
  }

  /** A file is named by its path in the installation, so one lookup serves every root. */
  @Test
  public void filesAreLocatedByTheirPathInTheInstall() throws IOException, MissingAssetsException {
    Path install = folder("fragpipe-25.0", "lib/fragpipe-25.0.jar", "lib/batmass-io-1.38.0.jar",
        "tools/supporting/msbooster/MSBooster-1.7.1.jar", "tools/philosopher/philosopher-v5.1.2.exe",
        "tools/third-party/percolator/windows/percolator.exe", "tools/third-party/sample/SampleTool-6.3.2.exe",
        "resources/unimod/unimod.obo", "resources/glycan-databases/glycan_mods.txt");
    FragpipeLocations locations = FragpipeLocations.forJar(install.resolve("lib/fragpipe-25.0.jar"), false,
        Collections.emptyList());

    List<Path> found = locations.tryLocate(Stream.of("lib/batmass-io-*.jar",
        "tools/supporting/msbooster/MSBooster-*.jar", "tools/philosopher/philosopher-v5.1.2.exe",
        "tools/third-party/percolator/windows/percolator.exe", "tools/third-party/sample/SampleTool-*.exe",
        "resources/unimod/unimod.obo", "resources/glycan-databases"));

    assertEquals(Arrays.asList(install.resolve("lib/batmass-io-1.38.0.jar"),
        install.resolve("tools/supporting/msbooster/MSBooster-1.7.1.jar"),
        install.resolve("tools/philosopher/philosopher-v5.1.2.exe"),
        install.resolve("tools/third-party/percolator/windows/percolator.exe"),
        install.resolve("tools/third-party/sample/SampleTool-6.3.2.exe"),
        install.resolve("resources/unimod/unimod.obo"),
        install.resolve("resources/glycan-databases")), found);
  }

  /** A path in the installation names its root, whether or not its file is there yet. */
  @Test
  public void pathInTheInstallIsResolvedInItsRoot() throws IOException {
    FragpipeLocations locations = install("fragpipe-25.0");
    Path install = locations.getDirTools().getParent();

    assertEquals(install.resolve("tools/supporting/fragspeclib/data"), locations.path("tools/supporting/fragspeclib/data"));
    assertEquals(install.resolve("tools/third-party/percolator/windows/percolator.exe"),
        locations.path("tools/third-party/percolator/windows/percolator.exe"));
    assertEquals(install.resolve("resources/unimod"), locations.path("resources/unimod"));
    assertThrows(IllegalArgumentException.class, () -> locations.path("databases/db.fas"));
    // third-party/ beside tools/ held the tools built by others in the repository only; no package had it
    assertThrows(IllegalArgumentException.class, () -> locations.path("third-party/percolator/windows/percolator.exe"));
  }

  /** A bundled tool's version is looked up by its pattern in the installation, in whichever root it names. */
  @Test
  public void versionedToolIsFoundByItsPatternInTheInstall() throws IOException {
    Path install = folder("fragpipe-25.0", "lib/fragpipe-25.0.jar", "lib/batmass-io-1.38.0.jar",
        "tools/supporting/msbooster/MSBooster-1.7.1.jar", "tools/third-party/sample/SampleTool-6.3.2.exe");
    FragpipeLocations locations = FragpipeLocations.forJar(install.resolve("lib/fragpipe-25.0.jar"), false,
        Collections.emptyList());

    assertEquals("1.7.1", locations.versioned("tools/supporting/msbooster/MSBooster-*.jar").version);
    assertEquals("6.3.2", locations.versioned("tools/third-party/sample/SampleTool-*.exe").version);
    assertEquals("1.38.0", locations.versioned("lib/batmass-io-*.jar").version);
    assertNull(locations.versioned("tools/supporting/tmt-integrator/TMT-Integrator-*.jar"));
  }

  /** Code that takes the tools folder as a parameter, such as FragNovo's, resolves a tools/ path in it. */
  @Test
  public void toolsPathIsMadeRelativeToTools() {
    assertEquals("engines/fragnovo/models", FragpipeLocations.inTools("tools/engines/fragnovo/models"));
    assertEquals("third-party/percolator/windows/percolator.exe",
        FragpipeLocations.inTools("tools/third-party/percolator/windows/percolator.exe"));
    assertThrows(IllegalArgumentException.class,
        () -> FragpipeLocations.inTools("third-party/percolator/windows/percolator.exe"));
    assertThrows(IllegalArgumentException.class, () -> FragpipeLocations.inTools("engines/fragnovo/models"));
  }

  /** The "Missing assets" dialog lists these, so the user sees where each file was expected. */
  @Test
  public void everyMissingFileIsReportedByItsFullPath() throws IOException {
    Path install = folder("fragpipe-25.0", "lib/fragpipe-25.0.jar", "tools/MSBooster-1.7.1.jar",
        "resources/unimod/unimod.obo");
    FragpipeLocations locations = FragpipeLocations.forJar(install.resolve("lib/fragpipe-25.0.jar"), false,
        Collections.emptyList());

    MissingAssetsException e = assertThrows(MissingAssetsException.class, () -> locations.tryLocate(Stream.of(
        "lib/jfreechart-*.jar", "tools/MSBooster-*.jar", "tools/sample-tool-0.3.23.jar",
        "tools/third-party/percolator/windows/percolator.exe", "tools/third-party/sample/SampleTool-*.exe",
        "resources/unimod/unimod.obo", "resources/unimod/UniModData.tsv")));

    assertEquals(withBackslashes(Arrays.asList(
            install + "\\lib\\jfreechart-*.jar",
            install + "\\tools\\sample-tool-0.3.23.jar",
            install + "\\tools\\third-party\\percolator\\windows\\percolator.exe",
            install + "\\tools\\third-party\\sample\\SampleTool-*.exe",
            install + "\\resources\\unimod\\UniModData.tsv")),
        withBackslashes(e.getNotExisting()));
  }

  /**
   * A file the user names, such as a custom SkylineRunner.exe, is checked at its own path. A missing one is
   * reported as a missing asset (only logged when headless) and gives null.
   */
  @Test
  public void fileTheUserNamesIsCheckedAtItsOwnPath() throws IOException {
    Path runner = folder("Skyline", "SkylineRunner.exe").resolve("SkylineRunner.exe");
    boolean wasHeadless = Fragpipe.headless;
    Fragpipe.headless = true;
    try {
      assertEquals(runner, FragpipeLocations.checkMissing(runner));
      assertNull(FragpipeLocations.checkMissing(runner.resolveSibling("SkylineDailyRunner.exe")));
    } finally {
      Fragpipe.headless = wasHeadless;
    }
  }

  /** Each asset has to name its root; lib/ holds only jars found by a version pattern. */
  @Test
  public void assetOutsideTheRootsIsRefused() throws IOException {
    Path install = folder("fragpipe-25.0", "lib/batmass-io-1.38.0.jar", "databases/db.fas", "unimod.obo");
    FragpipeLocations locations = FragpipeLocations.forJar(install.resolve("lib/fragpipe-25.0.jar"), false,
        Collections.emptyList());

    for (String asset : Arrays.asList("unimod.obo", "databases/db.fas", "../unimod.obo", "lib/batmass-io-1.38.0.jar")) {
      assertThrows(asset, IllegalArgumentException.class, () -> locations.tryLocate(Stream.of(asset)));
    }
  }

  /** The class path in an install is lib/* itself; a jar found in lib/ wins over any other copy. */
  @Test
  public void sharedJarIsFoundInLibByItsPattern() throws IOException {
    Path lib = folder("lib", "fragpipe-25.0.jar", "batmass-io-1.38.0.jar", "batmass-io-1.37.0.jar",
        "hipparchus-core-1.8.jar", "hipparchus-stat-1.8.jar");
    List<Path> classpath = Arrays.asList(lib.resolve("fragpipe-25.0.jar"),
        folder("gradle-cache", "batmass-io-1.40.0.jar").resolve("batmass-io-1.40.0.jar"));

    VersionedTool batmass = FragpipeLocations.locateLib(lib, classpath, "batmass-io-*.jar");

    assertEquals(lib.resolve("batmass-io-1.38.0.jar"), batmass.path);
    assertEquals("1.38.0", batmass.version);
    assertEquals(Collections.singletonList(lib.resolve("batmass-io-1.37.0.jar")), batmass.unused);
    assertEquals(lib.resolve("hipparchus-core-1.8.jar"),
        FragpipeLocations.locateLib(lib, classpath, "hipparchus-core-*.jar").path);
  }

  /** In the IDE and in Gradle tests lib/ is the classes folder, so the jars come from the class path. */
  @Test
  public void sharedJarNotInLibIsTakenFromTheClassPath() throws IOException {
    Path classes = folder("main");
    Path cache = folder("gradle-cache", "org.jfree/jfreechart/1.5.3/a1/jfreechart-1.5.3.jar",
        "org.jfree/jfreechart/1.5.4/b2/JFreeChart-1.5.4.JAR", "jfreechart-sources/jfreechart-src.jar",
        "jfreechart-9.0.jar/README");
    List<Path> classpath = Arrays.asList(classes, cache.resolve("org.jfree/jfreechart/1.5.3/a1/jfreechart-1.5.3.jar"),
        cache.resolve("jfreechart-sources/jfreechart-src.jar"), cache.resolve("jfreechart-9.0.jar"),
        cache.resolve("gone/jfreechart-9.1.jar"), cache.resolve("org.jfree/jfreechart/1.5.4/b2/JFreeChart-1.5.4.JAR"));

    VersionedTool jfree = FragpipeLocations.locateLib(classes, classpath, "jfreechart-*.jar");

    assertEquals(cache.resolve("org.jfree/jfreechart/1.5.4/b2/JFreeChart-1.5.4.JAR"), jfree.path);
    assertEquals("1.5.4", jfree.version);
    assertEquals(Collections.singletonList(cache.resolve("org.jfree/jfreechart/1.5.3/a1/jfreechart-1.5.3.jar")),
        jfree.unused);
    assertNull(FragpipeLocations.locateLib(classes, classpath, "commons-math3-*.jar"));
  }

  /** The data files FragPipe owns live in resources/, and nothing is left at their old place in tools/. */
  @Test
  public void fragpipesOwnDataIsInResources() throws MissingAssetsException {
    FragpipeLocations locations = FragpipeLocations.get();

    List<Path> found = locations.tryLocate(Stream.of(
        "resources/glycan-databases/glycan_residues.txt", "resources/glycan-databases/glycan_mods.txt",
        "resources/glycan-databases/oxonium_ion_list.txt", "resources/glycan-databases/default.glycolib",
        "resources/glycan-databases/Human_N-glycans-Reference-144.glyc",
        "resources/glycan-databases/default_file_backups/backup_glycan_residues.txt",
        "resources/glycan-databases/default_file_backups/backup_glycan_mods.txt",
        "resources/glycan-databases/default_file_backups/backup_oxonium_ion_list.txt",
        "resources/glycan-databases/default_file_backups/backup_default.glycolib",
        "resources/unimod/unimod.obo", "resources/unimod/UniModData.tsv",
        "resources/unimod/unimod_20191002_RNAadducts.txt", "resources/mass_offsets_example.tsv"));

    assertEquals(13, found.size());
    for (String old : Arrays.asList("glycan_databases", "unimod.obo", "UniModData.tsv",
        "unimod_20191002_RNAadducts.txt", "mass_offsets_example.tsv")) {
      assertFalse(old + " is still in tools/", Files.exists(locations.getDirTools().resolve(old)));
    }
  }

  /**
   * A setting saved before the move, such as the glycan database a file chooser last opened, names a file in an
   * old tools/ folder. Once that path is gone it is read as the same file in this installation's resources/.
   */
  @Test
  public void goneOldGlycanDatabasePathIsReadFromResources() throws IOException {
    FragpipeLocations locations = install("fragpipe-25.0");
    Path old = tmp.getRoot().toPath().resolve("FragPipe-24.1/tools/glycan_databases");

    assertEquals(locations.getDirResources().resolve("glycan-databases/Human_O-glycans-12.glyc").toString(),
        locations.mapOldResourcePath(old.resolve("Human_O-glycans-12.glyc").toString()));
    assertEquals(locations.getDirResources().resolve("glycan-databases/default_file_backups/backup_glycan_mods.txt")
        .toString(), locations.mapOldResourcePath(old.resolve("default_file_backups/backup_glycan_mods.txt").toString()));
    assertEquals(locations.getDirResources().resolve("glycan-databases").toString(),
        locations.mapOldResourcePath(old.toString()));
  }

  /** The UniMod tables and the mass offsets example moved as well, and a path saved on Windows reads the same on Linux. */
  @Test
  public void goneOldUnimodAndExamplePathsAreReadFromResources() throws IOException {
    FragpipeLocations locations = install("fragpipe-25.0");
    Path resources = locations.getDirResources();

    assertEquals(resources.resolve("unimod/unimod.obo").toString(),
        locations.mapOldResourcePath("Z:\\FragPipe\\FragPipe-24.1\\tools\\unimod.obo"));
    assertEquals(resources.resolve("unimod/UniModData.tsv").toString(),
        locations.mapOldResourcePath("/opt/fragpipe-24.1/tools/UniModData.tsv"));
    assertEquals(resources.resolve("unimod/unimod_20191002_RNAadducts.txt").toString(),
        locations.mapOldResourcePath("/opt/fragpipe-24.1/tools/unimod_20191002_RNAadducts.txt"));
    assertEquals(resources.resolve("mass_offsets_example.tsv").toString(),
        locations.mapOldResourcePath("Z:/FragPipe-24.1/lib/../tools/mass_offsets_example.tsv"));
  }

  /** Only a gone path to moved data is changed: an old installation still on disk keeps working as it is. */
  @Test
  public void otherValuesAreKept() throws IOException {
    FragpipeLocations locations = install("fragpipe-25.0");
    Path oldInstall = folder("FragPipe-24.1", "tools/unimod.obo", "tools/glycan_databases/my.glyc");

    for (String value : Arrays.asList(oldInstall.resolve("tools/unimod.obo").toString(),
        oldInstall.resolve("tools/glycan_databases/my.glyc").toString(),
        "/opt/fragpipe-24.1/tools/MSBooster-1.7.1.jar", "/home/me/glycan_databases/my.glyc", "/home/me/unimod.obo",
        "tools/unimod.obo", "--unimod /opt/fragpipe-24.1/tools/unimod.obo", "--mod UniMod:2062,-4.986324,H", "true",
        "")) {
      assertEquals(value, locations.mapOldResourcePath(value));
    }
  }

  /** The file choosers remember the last file they opened in the runtime cache, which may be in an old tools/. */
  @Test
  public void runtimeCacheIsLoadedWithMovedDataInResources() throws IOException {
    FragpipeLocations locations = install("fragpipe-25.0");
    Path caches = folder("caches");
    Properties saved = new Properties();
    saved.setProperty("glycoloader.filechooser.path",
        tmp.getRoot().toPath().resolve("FragPipe-24.1/tools/glycan_databases/Human_O-glycans-12.glyc").toString());
    saved.setProperty("batch.filechooser.path", caches.toString());
    try (Writer w = Files.newBufferedWriter(caches.resolve("runtime.cache"))) {
      saved.store(w, null);
    }

    NoteFragpipeCache cache = locations.loadCache(caches.resolve("ui.cache"), caches.resolve("runtime.cache"));

    assertEquals(locations.getDirResources().resolve("glycan-databases/Human_O-glycans-12.glyc").toString(),
        cache.propsRuntime.getProperty("glycoloader.filechooser.path"));
    assertEquals(caches.toString(), cache.propsRuntime.getProperty("batch.filechooser.path"));
  }

  /** Catches a pattern pointing at the wrong folder, and an old jar left behind when vending a new one. */
  @Test
  public void everyBundledToolIsInToolsExactlyOnce() {
    Path tools = FragpipeLocations.get().getDirTools();
    assertEquals(11, FragpipeRun.VERSIONED_TOOLS.size());
    for (String pattern : FragpipeRun.VERSIONED_TOOLS) {
      VersionedTool tool = FragpipeLocations.get().versioned(pattern);
      assertTrue(pattern + " is not in " + tools, tool != null);
      assertEquals(pattern + " has other versions", Collections.emptyList(), tool.unused);
    }
    assertEquals("", FragpipeLocations.severalVersionsWarning(tools, FragpipeRun.VERSIONED_TOOLS));
  }

  @Test
  public void oneVersionIsFoundWithItsVersion() throws IOException {
    Path tools = tools("MSBooster-1.7.1.jar");

    VersionedTool tool = FragpipeLocations.locateVersioned(tools, "MSBooster-*.jar");

    assertEquals(tools.resolve("MSBooster-1.7.1.jar"), tool.path);
    assertEquals("1.7.1", tool.version);
    assertEquals(Collections.emptyList(), tool.unused);
    assertEquals("", FragpipeLocations.severalVersionsWarning(tools, Collections.singletonList("tools/MSBooster-*.jar")));
  }

  @Test
  public void highestOfSeveralVersionsIsUsedAndWarnedAbout() throws IOException {
    Path tools = tools("MSBooster-1.7.1.jar", "MSBooster-1.10.0.jar", "MSBooster-1.7.2.jar");

    VersionedTool tool = FragpipeLocations.locateVersioned(tools, "MSBooster-*.jar");

    assertEquals("1.10.0", tool.version);
    assertEquals(Arrays.asList(tools.resolve("MSBooster-1.7.2.jar"), tools.resolve("MSBooster-1.7.1.jar")), tool.unused);
    assertEquals("WARNING: " + tools + " has more than one MSBooster-*.jar. Using MSBooster-1.10.0.jar, "
            + "ignoring MSBooster-1.7.2.jar, MSBooster-1.7.1.jar.",
        FragpipeLocations.severalVersionsWarning(tools, Arrays.asList("tools/MSBooster-*.jar", "tools/ptmshepherd-*.jar")));
  }

  @Test
  public void releaseBeatsItsReleaseCandidate() throws IOException {
    Path tools = tools("ptmshepherd-3.1.2-rc1.jar", "ptmshepherd-3.1.2.jar", "ptmshepherd-3.1.1.jar");

    assertEquals("3.1.2", FragpipeLocations.locateVersioned(tools, "ptmshepherd-*.jar").version);
  }

  @Test
  public void onlyThePatternsOwnFolderIsSearched() throws IOException {
    Path tools = tools("MSBooster-1.7.1.jar", "old/MSBooster-9.0.jar");

    assertEquals("1.7.1", FragpipeLocations.locateVersioned(tools, "MSBooster-*.jar").version);
  }

  @Test
  public void nameHasToFitThePatternWithADigitFirst() throws IOException {
    Path tools = tools("MSBooster-sources.jar", "MSBooster-1.8.0.jar.bak", "MSBoosterX-2.0.jar", "MSBooster-.jar",
        "msbooster-1.7.1.JAR");
    Files.createDirectories(tools.resolve("MSBooster-3.0.jar"));

    VersionedTool tool = FragpipeLocations.locateVersioned(tools, "MSBooster-*.jar");

    assertEquals(tools.resolve("msbooster-1.7.1.JAR"), tool.path);
    assertEquals(Collections.emptyList(), tool.unused);
  }

  @Test
  public void missingToolIsReportedByItsPattern() throws IOException {
    Path tools = tools("MSBooster-1.7.1.jar");

    assertNull(FragpipeLocations.locateVersioned(tools, "ptmshepherd-*.jar"));
    MissingAssetsException e = assertThrows(MissingAssetsException.class,
        () -> FragpipeLocations.tryLocateTools(tools, Stream.of("MSBooster-*.jar", "ptmshepherd-*.jar")));
    assertEquals(Collections.singletonList(tools + File.separator + "ptmshepherd-*.jar"), e.getNotExisting());
    assertEquals("N/A", FragpipeLocations.versionOf("tools/NoSuchTool-*.jar"));
  }

  @Test
  public void patternsAndExactNamesResolveTogether() throws IOException, MissingAssetsException {
    Path tools = tools("MSBooster-1.7.2.jar", "batmass-io-1.38.0.jar");

    List<Path> found = FragpipeLocations.tryLocateTools(tools, Stream.of("MSBooster-*.jar", "batmass-io-1.38.0.jar"));

    assertEquals(Arrays.asList(tools.resolve("MSBooster-1.7.2.jar"), tools.resolve("batmass-io-1.38.0.jar")), found);
  }

  /**
   * A name without a '*' is found at its own path only. Another version of the file, elsewhere in tools/ or in
   * its own folder, is not taken for it, since every tool is found by its exact path or a pattern in its folder.
   */
  @Test
  public void anExactNameIsFoundOnlyAtItsOwnPath() throws IOException, MissingAssetsException {
    Path tools = tools("supporting/fragviz/linux/fragviz-linux-x86_64", "old/fragviz-linux-x86_65",
        "supporting/sample-tool/sample-tool-0.3.24.jar", "sample-tool-0.3.25.jar");

    assertEquals(Collections.singletonList(tools.resolve("supporting/fragviz/linux/fragviz-linux-x86_64")),
        FragpipeLocations.tryLocateTools(tools, Stream.of("supporting/fragviz/linux/fragviz-linux-x86_64")));
    MissingAssetsException e = assertThrows(MissingAssetsException.class,
        () -> FragpipeLocations.tryLocateTools(tools, Stream.of("supporting/sample-tool/sample-tool-0.3.23.jar")));
    assertEquals(Collections.singletonList(tools.resolve("supporting/sample-tool/sample-tool-0.3.23.jar").toString()), e.getNotExisting());
  }

  /**
   * PTMProphet-rs, FragMeta and Percolator carry no version in their file names; the version a run logs for them is
   * the one the components.json of the installation, beside tools/, names.
   */
  @Test
  public void aComponentsVersionIsTheOneComponentsJsonNames() throws IOException {
    Path install = folder("fragpipe-25.0", "lib/fragpipe-25.0.jar");
    Files.writeString(install.resolve("components.json"), "{\n  \"schema\": 1,\n  \"components\": [\n"
        + "    {\"name\": \"ptmprophet-rs\", \"category\": \"supporting\", \"version\": \"0.1.0\"},\n"
        + "    {\"name\": \"fragmeta\", \"category\": \"supporting\", \"version\": \"1.1.1\"},\n"
        + "    {\"name\": \"percolator\", \"category\": \"third-party\", \"version\": \"3.7.1\"}\n"
        + "  ]\n}\n");
    FragpipeLocations locations = FragpipeLocations.forJar(install.resolve("lib/fragpipe-25.0.jar"), false,
        Collections.emptyList());

    assertEquals(install.resolve("components.json"), locations.getPathComponents());
    assertEquals("0.1.0", locations.componentVersion("ptmprophet-rs"));
    assertEquals("1.1.1", locations.componentVersion("fragmeta"));
    assertEquals("3.7.1", locations.componentVersion("percolator"));
    assertEquals("N/A", locations.componentVersion("skyline"));
  }

  @Test
  public void withoutAReadableComponentsJsonEveryVersionIsNotAvailable() throws IOException {
    FragpipeLocations empty = install("fragpipe-25.0");
    assertEquals("N/A", empty.componentVersion("ptmprophet-rs"));

    Path install = folder("fragpipe-25.1", "lib/fragpipe-25.1.jar");
    Files.writeString(install.resolve("components.json"), "{ not json");
    FragpipeLocations broken = FragpipeLocations.forJar(install.resolve("lib/fragpipe-25.1.jar"), false,
        Collections.emptyList());
    assertEquals("N/A", broken.componentVersion("ptmprophet-rs"));
  }

  /** In the IDE and in Gradle tests, the components.json at the repository root. */
  @Test
  public void theRunningFragpipeReadsItsComponentsJson() {
    FragpipeLocations locations = FragpipeLocations.get();
    assertEquals(locations.getDirTools().resolve("..").resolve("components.json").normalize(), locations.getPathComponents());
    assertTrue(Files.isRegularFile(locations.getPathComponents()));
    assertFalse("N/A".equals(locations.componentVersion("ptmprophet-rs")));
    assertFalse("N/A".equals(locations.componentVersion("fragmeta")));
    assertFalse("N/A".equals(locations.componentVersion("percolator")));
  }

  @Test
  public void patternNeedsExactlyOneStar() throws IOException {
    Path tools = tools("MSBooster-1.7.1.jar");

    assertThrows(IllegalArgumentException.class, () -> FragpipeLocations.locateVersioned(tools, "MSBooster-1.7.1.jar"));
    assertThrows(IllegalArgumentException.class, () -> FragpipeLocations.locateVersioned(tools, "MSBooster-*-*.jar"));
  }

  /** Lets one expected list serve both platforms: the paths with this platform's separator turned into '\'. */
  private static List<String> withBackslashes(List<String> paths) {
    return paths.stream().map(p -> p.replace(File.separatorChar, '\\')).collect(Collectors.toList());
  }

  /** The locations of a new, empty installation in a folder of this name. */
  private FragpipeLocations install(String name) throws IOException {
    Path install = folder(name, "lib/" + name + ".jar");
    return FragpipeLocations.forJar(install.resolve("lib/" + name + ".jar"), false, Collections.emptyList());
  }

  /** A tools folder holding empty files at these paths. */
  private Path tools(String... files) throws IOException {
    return folder("tools", files);
  }

  /** A new folder of this name holding empty files at these paths. */
  private Path folder(String name, String... files) throws IOException {
    Path folder = tmp.newFolder(name).toPath().toAbsolutePath().normalize();
    for (String f : files) {
      Path p = folder.resolve(f);
      Files.createDirectories(p.getParent());
      Files.createFile(p);
    }
    return folder;
  }
}
