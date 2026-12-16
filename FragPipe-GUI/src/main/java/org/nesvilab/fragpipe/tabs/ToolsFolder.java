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

package org.nesvilab.fragpipe.tabs;

import java.nio.file.InvalidPathException;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Properties;
import org.nesvilab.fragpipe.Edition;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.utils.StringUtils;

/**
 * The folder MSFragger, IonQuant and diaTracer are looked up in, the one on the Config tab, as
 * {@link #choose} picks it, with what a headless run says about the pick. The tools come with the
 * installation, in its tools folder ({@link #installation()}), and an edition that locks the folder
 * ({@link Edition#locksToolsFolder()}, every edition) takes them from there whatever a workflow or
 * the UI cache names, and whatever a headless run is given with --config-tools-folder. Every load
 * into the Config tab's field goes through {@link #choose}; the UI cache, the run queue and the error
 * messages ask the methods below. Every method whose answer depends on the edition takes it as an
 * argument, so both editions are testable whichever one {@link Edition#CURRENT} selects; the
 * no-argument {@link #reinstallAdvice()} and the one-argument {@link #withReinstallAdvice(String)}
 * pass {@link Edition#CURRENT} for the checks a run makes on MSFragger's libraries.
 */
public final class ToolsFolder {

  /** The name of the Config tab's field, which {@link #KEY} prefixes with the tab's. */
  static final String FIELD_NAME = "tools-folder";
  /** The key the folder is saved under in a run's fragpipe.workflow, and was saved under in workflows and the UI cache. */
  public static final String KEY = TabConfig.TAB_PREFIX + FIELD_NAME;

  /** The folder to look the tools up in. */
  public final String folder;
  /** A workflow or the UI cache named another folder, and the edition ignored it. */
  public final boolean loadedIgnored;
  /** A headless run was given --config-tools-folder, and the edition ignored it. */
  public final boolean flagIgnored;

  private final String programTitle;
  private final String flag;
  private final String loaded;
  private final String installation;

  private ToolsFolder(String folder, boolean loadedIgnored, boolean flagIgnored, String programTitle, String flag,
      String loaded, String installation) {
    this.folder = folder;
    this.loadedIgnored = loadedIgnored;
    this.flagIgnored = flagIgnored;
    this.programTitle = programTitle;
    this.flag = flag;
    this.loaded = loaded;
    this.installation = installation;
  }

  /** The tools folder in this installation, absolute and normalized: the Config tab's default. */
  public static String installation() {
    return FragpipeLocations.get().getDirTools().toAbsolutePath().normalize().toString();
  }

  /**
   * The tools folder to use. {@code flag} is the folder a headless run was given with
   * {@code --config-tools-folder}, null without one; the GUI ignores it, as it always has.
   * {@code loaded} is the folder a workflow or the UI cache loads, null when it names none, and
   * {@code installation} is {@link #installation()}.
   *
   * <p>An edition that locks the folder: the installation's, whatever the flag or the loaded folder
   * says. One that does not: the flag, else the loaded folder, blank or not, else the installation's.
   */
  public static ToolsFolder choose(Edition edition, boolean headless, String flag, String loaded, String installation) {
    final boolean locked = edition.locksToolsFolder();
    final boolean flagged = headless && flag != null;
    final String folder = locked ? installation : flagged ? flag : loaded != null ? loaded : installation;
    return new ToolsFolder(folder,
        locked && StringUtils.isNotBlank(loaded) && !samePath(loaded, folder),
        locked && flagged,
        edition.programTitle(), flag, loaded, installation);
  }

  /**
   * The folder a headless run loads: the workflow's, which is loaded after the UI cache's and
   * replaces it, else the UI cache's ({@code cache} may be null); null when neither names one.
   */
  public static String loaded(Properties workflow, Properties cache) {
    final String fromWorkflow = workflow.getProperty(KEY);
    return fromWorkflow != null || cache == null ? fromWorkflow : cache.getProperty(KEY);
  }

  /**
   * What a headless run says about the pick, one line each: a warning that it ignored
   * {@code --config-tools-folder}, and a note that it ignored the folder a workflow or the UI cache
   * named. Empty when neither happened.
   */
  public List<String> notes() {
    final List<String> notes = new ArrayList<>(2);
    if (flagIgnored) {
      notes.add("WARNING: " + programTitle + " ignores --config-tools-folder " + flag
          + "; it always uses the tools folder in its installation, " + installation + ".");
    }
    if (loadedIgnored) {
      notes.add(programTitle + " ignores the tools folder " + loaded.trim()
          + " that the workflow or the UI cache names, and uses " + folder + ".");
    }
    return Collections.unmodifiableList(notes);
  }

  /**
   * What the run queue says about {@code job} when an edition that locks the folder ignores the
   * folder its Tools folder column names ({@code column}) and runs it with the installation's. ""
   * when there is nothing to say: for a blank column or one naming the installation's folder, and in
   * an edition that runs the job with its column's folder.
   */
  public static String ignoredJobFolderNote(Edition edition, String job, String column, String installation) {
    return choose(edition, false, null, column, installation).loadedIgnored
        ? edition.programTitle() + " ignores the tools folder " + column.trim() + " of job " + job
            + ", and uses the one in its installation, " + installation + "."
        : "";
  }

  /**
   * What to do about a missing, invalid, too old or refused MSFragger, IonQuant, diaTracer, FragDIA,
   * FragNovo or FragCast, or a missing library that comes with MSFragger. The tools come with the
   * installation and nothing downloads them, so the advice names the installation's tools folder and
   * says to reinstall.
   */
  public static String reinstallAdvice(Edition edition, String installation) {
    final String title = edition.programTitle();
    return "The tools folder of this " + title + " installation is " + installation + ". Reinstall " + title + ".";
  }

  /** {@link #reinstallAdvice(Edition, String)} for this run: {@link Edition#CURRENT} and {@link #installation()}. */
  public static String reinstallAdvice() {
    return reinstallAdvice(Edition.CURRENT, installation());
  }

  /** {@code message} followed by the {@link #reinstallAdvice(Edition, String)}. */
  public static String withReinstallAdvice(Edition edition, String message, String installation) {
    return message + " " + reinstallAdvice(edition, installation);
  }

  /** {@code message} followed by the {@link #reinstallAdvice()} for this run. */
  public static String withReinstallAdvice(String message) {
    return withReinstallAdvice(Edition.CURRENT, message, installation());
  }

  /**
   * The Config tab's properties as the UI cache saves them. An edition that locks the folder leaves
   * it out, since no load would take it: every installation of the same version shares the cache,
   * and an edition that does not lock it would read the folder as the one its user picked. The cache
   * is merged with what is saved, so a folder an older FragPipe saved there stays, ignored. An
   * edition that does not lock the folder gets {@code props} itself; one that does, a copy.
   */
  public static Properties forUiCache(Edition edition, Properties props) {
    if (!edition.locksToolsFolder()) {
      return props;
    }
    final Properties cached = new Properties();
    cached.putAll(props);
    cached.remove(KEY);
    return cached;
  }

  /** Whether {@code a} and {@code b} name the same folder, compared as absolute, normalized paths. */
  static boolean samePath(String a, String b) {
    try {
      return Paths.get(a.trim()).toAbsolutePath().normalize().equals(Paths.get(b.trim()).toAbsolutePath().normalize());
    } catch (InvalidPathException e) {
      return a.trim().equals(b.trim());
    }
  }
}
