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
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Predicate;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.junit.Test;
import org.nesvilab.fragpipe.FragpipeLocations.VersionedTool;
import org.nesvilab.fragpipe.cmd.CmdDeNovo;
import org.nesvilab.fragpipe.cmd.CmdFpopReporter;
import org.nesvilab.fragpipe.cmd.CmdPtmProphetRs;
import org.nesvilab.fragpipe.cmd.CmdFragMeta;
import org.nesvilab.fragpipe.cmd.CmdFragReporter;
import org.nesvilab.fragpipe.cmd.CmdGlycoReporter;
import org.nesvilab.fragpipe.cmd.CmdGlycoShepherd;
import org.nesvilab.fragpipe.cmd.CmdMBGMatch;
import org.nesvilab.fragpipe.cmd.CmdMSBooster;
import org.nesvilab.fragpipe.cmd.CmdOPair;
import org.nesvilab.fragpipe.cmd.CmdPtmshepherd;
import org.nesvilab.fragpipe.cmd.CmdTmtIntegrator;
import org.nesvilab.fragpipe.tabs.TabRun;
import org.nesvilab.fragpipe.tools.dbsplit.DbSplit2;
import org.nesvilab.fragpipe.tools.denovo.FragNovoLocal;
import org.nesvilab.fragpipe.tools.fragcast.FragCast;
import org.nesvilab.fragpipe.tools.fragdia.FragDia;
import org.nesvilab.fragpipe.tools.fragspeclib.FragSpecLib;
import org.nesvilab.fragpipe.tools.umpire.UmpireParams;
import org.nesvilab.utils.OsUtils;

/**
 * The repository's tools/ has the layout of an installation: each tool in its own folder without a version,
 * {@code tools/engines/<name>}, {@code tools/supporting/<name>} or {@code tools/third-party/<name>}, as the tools
 * reorganization spec lists them.
 * The expected folders below come from that spec, not from the code. tools/ is not in git: it holds what
 * {@code gradlew fetchTools} puts there, each tool components.json pins, for this computer's platform only.
 */
public class ToolsLayoutTest {

  private final Path tools = FragpipeLocations.get().getDirTools();

  /**
   * tools/ holds engines/, supporting/, third-party/ (the tools built by others) and lib/ (the jars tools share,
   * fetched there before packaging puts them in the installation's lib/). MSFragger, IonQuant and diaTracer are in
   * engines/ as well: nothing downloads them into tools/ itself any more. Older FragPipe started from an IDE did, and
   * git, which ignores tools/, does not list what it left there, so the failure names it.
   */
  @Test
  public void toolsHoldsOnlyEnginesSupportingThirdPartyAndLib() throws IOException {
    Set<String> fetched = new TreeSet<>(Arrays.asList("engines", "lib", "supporting", "third-party"));
    Set<String> others = entries(tools, name -> !fetched.contains(name));
    assertTrue(tools + " holds " + others + ", which gradlew fetchTools does not put there. MSFragger-*, IonQuant-*"
        + " and diaTracer-* are what the Config tab of an older FragPipe downloaded. Delete the tools folder and run"
        + " gradlew fetchTools, which fills it again.", others.isEmpty());
    assertEquals(fetched, entries(tools, name -> true));
  }

  /**
   * Every tool folder is one the spec names, without a version. fetchTools replaces only the folders of the tools
   * components.json pins, so the folder of a tool removed from FragPipe stays in an existing checkout, and the
   * failure says to delete it.
   */
  @Test
  public void everyToolFolderIsOneOfTheSpec() throws IOException {
    Set<String> engines = new TreeSet<>(Arrays.asList("msfragger", "ionquant", "diatracer", "fragcast", "fragnovo",
        "fragdia"));
    Set<String> supporting = new TreeSet<>(Arrays.asList("fragviz", "ptmprophet-rs", "fragspeclib", "glyco-shepherd",
        "tmt-integrator", "ptm-shepherd", "dia-umpire", "msbooster", "philosopher", "opair",
        "fragmeta", "fragreporter", "fragdbsplitter", "fpop-reporter",
        "glyco-reporter", "mbg"));
    Set<String> thirdParty = new TreeSet<>(Arrays.asList("percolator", "saintexpress", "skyline"));

    for (String folder : entries(tools.resolve("engines"), name -> true)) {
      assertTrue("engines/" + folder + " is not an engine of the spec." + deleteHint("engines/" + folder),
          engines.contains(folder));
    }
    for (String folder : entries(tools.resolve("third-party"), name -> true)) {
      assertTrue("third-party/" + folder + " is not a third-party tool of the spec."
          + deleteHint("third-party/" + folder), thirdParty.contains(folder));
    }
    for (String folder : entries(tools.resolve("supporting"), name -> true)) {
      assertTrue("supporting/" + folder + " is not a supporting tool of the spec."
          + deleteHint("supporting/" + folder), supporting.contains(folder));
    }
  }

  /** What to do about a tool folder the spec does not name, most often one of a tool FragPipe no longer has. */
  private String deleteHint(String folder) {
    return " If FragPipe no longer has that tool, delete " + tools.resolve(folder) + ": gradlew fetchTools does not"
        + " remove the folder of a tool that components.json no longer pins. Or delete the tools folder and run"
        + " gradlew fetchTools, which fills it again.";
  }

  /** A version pattern searches only its own folder, so each one has to name the folder its tool moved to. */
  @Test
  public void everyVersionPatternLooksInItsToolsFolder() {
    Map<String, String> folders = new LinkedHashMap<>();
    folders.put(CmdMSBooster.JAR_MSBOOSTER_NAME, "tools/supporting/msbooster");
    folders.put(UmpireParams.JAR_UMPIRESE_NAME, "tools/supporting/dia-umpire");
    folders.put(CmdPtmshepherd.JAR_SHEPHERD_NAME, "tools/supporting/ptm-shepherd");
    folders.put(CmdTmtIntegrator.JAR_NAME, "tools/supporting/tmt-integrator");
    folders.put(CmdGlycoShepherd.JAR_GLYCOSHEPHERD_NAME, "tools/supporting/glyco-shepherd");
    folders.put(CmdGlycoReporter.JAR_NAME, "tools/supporting/glyco-reporter");
    folders.put(CmdFpopReporter.JAR_NAME, "tools/supporting/fpop-reporter");
    folders.put(CmdFragReporter.JAR, "tools/supporting/fragreporter");
    folders.put(DbSplit2.DBSPLIT_JAR_NAME, "tools/supporting/fragdbsplitter");
    folders.put(CmdMBGMatch.JAR_MBG_NAME, "tools/supporting/mbg");
    folders.put(CmdDeNovo.JAR_FRAGNOVO_CLIENT, "tools/engines/fragnovo");

    assertEquals(folders.keySet(), new HashSet<>(FragpipeRun.VERSIONED_TOOLS));
    for (Map.Entry<String, String> e : folders.entrySet()) {
      String pattern = e.getKey();
      assertEquals(pattern, e.getValue(), pattern.substring(0, Math.max(0, pattern.lastIndexOf('/'))));
      VersionedTool tool = FragpipeLocations.get().versioned(pattern);
      assertNotNull(pattern + " is not in " + FragpipeLocations.get().path(e.getValue()), tool);
    }
  }

  /**
   * Native tools and data files are named by their exact path in tools/. Each has to be at that path, not just
   * somewhere in tools/: a lookup by name would still find a file left at its old place. The one exception is a
   * binary of the other platform for a tool components.json pins, when that platform's folder is not there:
   * fetchTools unpacks the tool for this computer's platform only.
   */
  @Test
  public void everyExactPathIsInItsToolsFolder() throws IOException {
    Map<String, String> paths = new LinkedHashMap<>();
    paths.put(FragNovoLocal.BIN.windows(), "tools/engines/fragnovo");
    paths.put(FragNovoLocal.BIN.linux(), "tools/engines/fragnovo");
    paths.put(FragNovoLocal.MODELS_DIR_REL, "tools/engines/fragnovo");
    paths.put(FragCast.BIN.windows(), "tools/engines/fragcast");
    paths.put(FragCast.BIN.linux(), "tools/engines/fragcast");
    paths.put(FragDia.BIN.windows(), "tools/engines/fragdia");
    paths.put(FragDia.BIN.linux(), "tools/engines/fragdia");
    paths.put(FragSpecLib.BIN.windows(), "tools/supporting/fragspeclib");
    paths.put(FragSpecLib.BIN.linux(), "tools/supporting/fragspeclib");
    paths.put(CmdPtmProphetRs.BIN.windows(), "tools/supporting/ptmprophet-rs");
    paths.put(CmdPtmProphetRs.BIN.linux(), "tools/supporting/ptmprophet-rs");
    paths.put(CmdFragMeta.BIN.windows(), "tools/supporting/fragmeta");
    paths.put(CmdFragMeta.BIN.linux(), "tools/supporting/fragmeta");
    paths.put(TabRun.FRAGVIZ.windows(), "tools/supporting/fragviz");
    paths.put(TabRun.FRAGVIZ.linux(), "tools/supporting/fragviz");
    paths.put(FragPipeMain.PHILOSOPHER_FOLDER, "tools/supporting/philosopher");
    paths.put(CmdOPair.BIN.windows(), "tools/supporting/opair");
    paths.put(CmdOPair.BIN.linux(), "tools/supporting/opair");
    paths.put(CmdOPair.OPAIR_FOLDER + "/" + CmdOPair.OPAIR_MODS_FOLDER + "/" + CmdOPair.DEFAULT_OXO_FILE,
        "tools/supporting/opair");
    paths.put(CmdFragMeta.NAMES_DMP, "tools/supporting/fragmeta");
    paths.put(CmdFragMeta.NODES_DMP, "tools/supporting/fragmeta");

    List<String> pinned = pinnedToolFolders();
    String otherPlatform = OsUtils.isWindows() ? "linux" : "windows";
    for (Map.Entry<String, String> e : paths.entrySet()) {
      String path = e.getKey();
      String folder = e.getValue();
      assertTrue(path + " is not in " + folder, (path + "/").startsWith(folder + "/"));
      Path file = FragpipeLocations.get().path(path);
      Path otherPlatformFolder = FragpipeLocations.get().path(folder + "/" + otherPlatform);
      if (pinned.contains(folder) && file.startsWith(otherPlatformFolder) && !Files.isDirectory(otherPlatformFolder)) {
        continue;
      }
      assertTrue(file + " does not exist", Files.exists(file));
    }
  }

  /**
   * The tool folders, relative to the repository, of the components components.json pins: each one's dest,
   * else tools/&lt;category&gt;/&lt;name&gt;, as fetchTools unpacks them.
   */
  static List<String> pinnedToolFolders() throws IOException {
    JsonObject json = JsonParser.parseString(Files.readString(FragpipeLocations.get().getPathComponents()))
        .getAsJsonObject();
    List<String> folders = new ArrayList<>();
    for (JsonElement e : json.getAsJsonArray("components")) {
      JsonObject c = e.getAsJsonObject();
      folders.add(c.has("dest") ? c.get("dest").getAsString()
          : "tools/" + c.get("category").getAsString() + "/" + c.get("name").getAsString());
    }
    return folders;
  }

  /** FragSpecLib ships its data beside its windows/ and linux/ folders. */
  @Test
  public void fragSpecLibFindsItsData() {
    assertEquals(tools.resolve("supporting/fragspeclib/data"), FragSpecLib.getDataDir());
    assertTrue(Files.isRegularFile(FragSpecLib.getDataDir().resolve("unimod.xml")));
  }

  /** The installer registers FragViz for .fragviz files by the path of its Windows binary in the installation. */
  @Test
  public void installerOpensFragVizProjectsWithTheBundledBinary() throws IOException {
    String iss = new String(Files.readAllBytes(Paths.get("fragpipe-installer.iss")), StandardCharsets.UTF_8);
    Matcher m = Pattern.compile("(?m)^#define FragVizExe \"([^\"]+)\"").matcher(iss);

    assertTrue("fragpipe-installer.iss defines no FragVizExe", m.find());
    assertEquals("tools\\supporting\\fragviz\\windows\\fragviz-windows-x86_64.exe", m.group(1));
    assertEquals(m.group(1), TabRun.FRAGVIZ.windows().replace('/', '\\'));
  }

  /**
   * The installer's license pages show files of the package, which Inno Setup reads when it compiles the installer
   * ([Files] entries with Flags: dontcopy) and fails without. Those in tools/ come with a tool's zip, MSFragger's
   * texts of the Thermo and Bruker licenses, so a pin of a release without them fails here, and not only the release
   * build. Both zips of MSFragger, Windows and Linux, ship them.
   */
  @Test
  public void installerLicensePagesFindTheirTextsInTools() throws IOException {
    String iss = new String(Files.readAllBytes(Paths.get("fragpipe-installer.iss")), StandardCharsets.UTF_8);
    Map<String, String> defines = new LinkedHashMap<>();
    Matcher d = Pattern.compile("(?m)^#define (\\w+) \"([^\"]*)\"$").matcher(iss);
    while (d.find()) {
      defines.put(d.group(1), d.group(2));
    }
    List<String> inTools = new ArrayList<>();
    Matcher m = Pattern.compile("(?m)^Source: \"\\{#PackageDir\\}\\\\\\{#(\\w+)\\}\"; Flags: dontcopy$").matcher(iss);
    while (m.find()) {
      String path = defines.get(m.group(1));
      assertNotNull("fragpipe-installer.iss defines no " + m.group(1), path);
      if (path.startsWith("tools\\")) {
        inTools.add(path);
      }
    }

    assertEquals(Arrays.asList("tools\\engines\\msfragger\\ext\\thermo\\RawFileReader-License.txt",
        "tools\\engines\\msfragger\\ext\\bruker\\EULA TDF-SDK.txt"), inTools);
    for (String path : inTools) {
      Path file = FragpipeLocations.get().path(path.replace('\\', '/'));
      assertTrue(file + " does not exist. The installer shows it as a license page; the msfragger release that"
          + " components.json pins has to ship it.", Files.isRegularFile(file));
    }
  }

  /** The names in a folder that pass the filter, hidden ones left out. */
  private static Set<String> entries(Path dir, Predicate<String> filter) throws IOException {
    try (Stream<Path> s = Files.list(dir)) {
      return s.map(p -> p.getFileName().toString())
          .filter(name -> !name.startsWith(".") && filter.test(name))
          .collect(Collectors.toCollection(TreeSet::new));
    }
  }
}
