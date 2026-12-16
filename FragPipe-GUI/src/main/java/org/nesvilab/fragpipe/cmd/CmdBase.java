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

package org.nesvilab.fragpipe.cmd;

import java.awt.Component;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedList;
import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;
import org.jgrapht.Graph;
import org.jgrapht.graph.DefaultEdge;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.api.IConfig;
import org.nesvilab.fragpipe.api.InputLcmsFile;
import org.nesvilab.fragpipe.api.LcmsFileGroup;
import org.nesvilab.utils.OsUtils;
import org.nesvilab.utils.StringUtils;
import org.nesvilab.utils.SwingUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

public abstract class CmdBase {
  private static final Logger log = LoggerFactory.getLogger(CmdBase.class);

  protected boolean isRun;
  protected String title = null;
  final Path wd;
  final LinkedList<ProcessBuilderInfo> pbis;
  final String fileCaptureStdout;
  final String fileCaptureStderr;
  IConfig config = () -> {
    log.warn("No config set for command [{}]", getCmdName());
    return true;
  };
  boolean isConfigured;

  public CmdBase(boolean isRun, String title, Path workDir, String fileCaptureStdout, String fileCaptureStderr) {
    this.isRun = isRun;
    this.title = title;
    this.wd = workDir;
    this.pbis = new LinkedList<>();
    this.fileCaptureStdout = fileCaptureStdout;
    this.fileCaptureStderr = fileCaptureStderr;
  }

  public CmdBase(boolean isRun, Path workDir) {
    this(isRun, null, workDir, "", "");
  }

  public CmdBase(boolean isRun, String title, Path workDir) {
    this(isRun, title, workDir, "", "");
  }

  protected void initPreConfig() {
    pbis.clear();
    isConfigured = false;
  }

  public String getTitle() {
    return StringUtils.isBlank(title) ? getCmdName() : title;
  }

  public void setTitle(String title) {
    this.title = title;
  }

  @Override
  public String toString() {
    return getCmdName();
//    return new StringJoiner(", ", CmdBase.class.getSimpleName() + "[", "]")
//        .add("name=" + getCmdName())
//        .add("isRun=" + isRun)
//        .add("wd=" + wd)
//        .toString();
  }

  public IConfig getConfig() {
    return config;
  }

  public void setConfig(IConfig config) {
    this.config = config;
  }

  public boolean usesPhi() {
    return false;
  }

  /**
   * Why a run stops when a tab explicitly asks for a remote service in an edition without them:
   * which edition this is, that it runs without remote services, and each setting that asked, by
   * its workflow key. The controls are hidden in that edition, so the value came from a workflow
   * file or this computer's UI cache, and that is where it is cleared.
   */
  public static String remoteRequestsMessage(Edition edition, List<String> settings) {
    return edition.programTitle() + " runs without remote services, but this run asks for one:\n"
        + settings.stream().map(s -> "- " + s).collect(Collectors.joining("\n"))
        + "\nRemove the setting from the workflow file, or from " + FragpipeLocations.FN_CACHE_UI
        + " if it was loaded from there, and run again.";
  }

  /**
   * The request a credential file for {@code service} makes, as {@link #remoteRequestsMessage}
   * lists it: named by its workflow key. None when {@code credentialPath} is blank.
   */
  public static List<String> credentialRequest(String service, String workflowKey, String credentialPath) {
    if (credentialPath == null || credentialPath.trim().isEmpty()) {
      return Collections.emptyList();
    }
    return Collections.singletonList(service + " credential file (" + workflowKey + ")");
  }

  /**
   * Stops a run that explicitly asks for a remote service in an edition without them
   * ({@link Edition#allowsRemoteServices()}): shows {@link #remoteRequestsMessage}, or logs it in a
   * headless run, and returns true. Returns false when nothing asked.
   */
  protected boolean refuseRemoteRequests(Component comp, List<String> remoteRequests) {
    return refuseRemoteRequests(comp, remoteRequests, getCmdName() + " error");
  }

  /** {@link #refuseRemoteRequests(Component, List)} under a dialog title of the caller's choosing. */
  protected boolean refuseRemoteRequests(Component comp, List<String> remoteRequests, String title) {
    if (remoteRequests.isEmpty()) {
      return false;
    }
    SwingUtils.showErrorDialog(comp, remoteRequestsMessage(Edition.CURRENT, remoteRequests), title);
    return true;
  }

  public static String constructClasspathString(List<Path> jarDepsPaths, Path ... additionalJars) {
    List<String> toJoin = new ArrayList<>();
    final Function<Path, String> pathMapping = (Path p) -> p.toAbsolutePath().normalize().toString();
    toJoin.addAll(jarDepsPaths.stream().map(pathMapping).collect(Collectors.toList()));
    toJoin.addAll(Arrays.stream(additionalJars).map(pathMapping).collect(Collectors.toList()));
    final String sep = System.getProperties().getProperty("path.separator");
    final String classpath = String.join(sep, toJoin);
    return OsUtils.asSingleArgument(classpath);
  }

  /**
   * {@code --license <file>}, absolute and normalized, for a tool that checks FragPipe's license
   * file itself; nothing for null, when FragPipe found none ({@link FragpipeLocations#locateLicense})
   * or the tool is an academic build, which checks none.
   */
  static List<String> licenseArgs(Path license) {
    if (license == null) {
      return Collections.emptyList();
    }
    return Arrays.asList("--license", license.toAbsolutePath().normalize().toString());
  }

  public static List<String> getNotSupportedExts(Map<LcmsFileGroup, Path> mapGroupsToProtxml, List<String> supportedExts) {
    List<String> supportedLoCase = supportedExts.stream().map(String::toLowerCase)
        .collect(Collectors.toList());
    List<String> exts = mapGroupsToProtxml.keySet().stream().flatMap(g -> g.lcmsFiles.stream())
        .map(f -> StringUtils.afterLastDot(f.getPath().getFileName().toString().toLowerCase()))
        .distinct()
        .filter(ext -> !supportedLoCase.contains(ext)).collect(Collectors.toList());
    return exts;
  }

  public static List<String> getNotSupportedExts1(Map<InputLcmsFile, List<Path>> pepxmlFiles, List<String> supportedExts) {
    List<String> supportedLoCase = supportedExts.stream().map(String::toLowerCase)
        .collect(Collectors.toList());
    List<String> exts = pepxmlFiles.keySet().stream()
        .map(f -> StringUtils.afterLastDot(f.getPath().getFileName().toString().toLowerCase()))
        .distinct()
        .filter(ext -> !supportedLoCase.contains(ext)).collect(Collectors.toList());
    return exts;
  }

  public static List<String> getNotSupportedExts(List<InputLcmsFile> lcmsFiles, List<String> supportedExts) {
    List<String> supportedLoCase = supportedExts.stream().map(String::toLowerCase)
        .collect(Collectors.toList());
    List<String> exts = lcmsFiles.stream()
        .map(f -> StringUtils.afterLastDot(f.getPath().getFileName().toString().toLowerCase()))
        .distinct()
        .filter(ext -> !supportedLoCase.contains(ext)).collect(Collectors.toList());
    return exts;
  }

  public static List<String> asParts(String cmdString) {
    return StringUtils.splitCommandLine(cmdString);
  }

  public boolean isRun() {
    return isRun;
  }

  public void setRun(boolean doRun) {
    isRun = doRun;
  }

  public Path getWd() {
    return wd;
  }

  /**
   * Why this step runs again in a run that resumes an earlier one in which it finished, or "" if it
   * may be skipped: output of it that this run reads is not there, or, as {@link CmdFragSpecLib}
   * checks for its library, was made with other settings. Every step after it runs again
   * too ({@link org.nesvilab.fragpipe.process.RunProgress#toSkip(List, List, java.util.Collection)}).
   */
  public String runAgainReason() {
    return "";
  }

  /**
   * @param graph Graph to which a node should be added and wired to other nodes.
   * @param startNode The start-of-processing graph node name.
   */
  public void configureDependencies(Graph<String, DefaultEdge> graph, String startNode) {
    configureDependencies0(graph, startNode);
  }

  /**
   * Convenience method, almost all commands should call that first in their impl of {@link #configureDependencies}.
   */
  protected void configureDependencies0(Graph<String, DefaultEdge> graph, String startNode) {
    graph.addVertex(getCmdName());
    graph.addEdge(startNode, getCmdName());
  }

  public abstract String getCmdName();

  public ProcessBuildersDescriptor getBuilderDescriptor() {
    if (!isConfigured)
      throw new IllegalStateException("Call to #getBuilderDescriptor() before calling #configure(). From command [" + getCmdName() + "]");
    return new ProcessBuildersDescriptor(getCmdName(), fileCaptureStdout,
        fileCaptureStderr).addAll(pbis);
  }

  public static String createJavaDParamString(String name, String value) {
    return "-D" + name + "=" + OsUtils.asSingleArgument(value);
  }
}
