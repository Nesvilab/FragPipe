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

/**
 * Which product this build is: FragPipe or the commercially licensed FragPipePlus. {@link #CURRENT}
 * is the only switch. Code that behaves differently between them asks {@code CURRENT} for a
 * capability rather than comparing editions.
 *
 * <p>FragPipePlus makes no automatic or background network traffic from FragPipe's own JVM and uses
 * no remote prediction service; {@link #allowsRemoteServices()} lists what that blocks, what it
 * deliberately keeps, and what lies outside FragPipe's control. FragPipePlus uses MSFragger,
 * IonQuant, diaTracer, FragDIA, FragNovo and FragCast only with a commercial license
 * ({@link #acceptsLicense}). Both editions use them only from their installation: MSFragger, IonQuant
 * and diaTracer from its tools folder ({@link #locksToolsFolder()}), FragDIA, FragNovo and FragCast
 * from its tools/engines. In both editions
 * FragPipe switches off the usage reporting of the tools it starts, where they offer it:
 * Percolator's analytics ({@code --no-analytics},
 * {@link org.nesvilab.fragpipe.cmd.CmdPercolator CmdPercolator}) and the .NET CLI's telemetry
 * ({@link org.nesvilab.fragpipe.api.DotnetInfo#TELEMETRY_OPT_OUT DotnetInfo.TELEMETRY_OPT_OUT}).
 *
 * <p>build.gradle reads this file (ProgramEdition in buildSrc): the constant assigned to {@code CURRENT}, its first
 * constructor argument, the title it names the application after, and its third, which makes the packages carry the
 * commercial MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast. Keep the title a string literal and the
 * third a literal boolean.
 */
public enum Edition {

  FRAGPIPE("FragPipe", true, false, true),
  FRAGPIPEPLUS("FragPipePlus", false, true, true);

  public static final Edition CURRENT = FRAGPIPE;

  /**
   * The license MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast report when they carry
   * a commercial one.
   */
  public static final String COMMERCIAL_LICENSE = "Commercial";
  /** The license they report for a free academic build. */
  public static final String ACADEMIC_LICENSE = "Academic";
  /** What they report when they carry no license. */
  public static final String NO_LICENSE = "N/A";

  private final String programTitle;
  private final boolean allowsRemoteServices;
  private final boolean requiresCommercialLicense;
  private final boolean locksToolsFolder;

  Edition(String programTitle, boolean allowsRemoteServices, boolean requiresCommercialLicense, boolean locksToolsFolder) {
    this.programTitle = programTitle;
    this.allowsRemoteServices = allowsRemoteServices;
    this.requiresCommercialLicense = requiresCommercialLicense;
    this.locksToolsFolder = locksToolsFolder;
  }

  public String programTitle() {
    return programTitle;
  }

  /**
   * Whether FragPipe may use remote services. An edition without them makes no automatic or
   * background network traffic from FragPipe's own JVM and uses no remote prediction service.
   *
   * <p>Blocked: the startup properties fetch, FragPipe's own update check and download, the AlphaPeptDeep
   * prediction server behind transfer learning and spectral library prediction, FragNovo's server
   * mode, and every call through {@link Network}, which then answers empty without
   * connecting.
   *
   * <p>The controls for the prediction server and FragNovo's server are hidden, but a
   * workflow file or this computer's UI cache can still load a setting into them. An explicit
   * request for a remote service (the prediction server's checkbox checked with a credential file, or
   * a FragNovo credential file, not the execution mode) stops the run before it starts, in the GUI
   * and headless alike, with an error naming the credential file by its workflow key
   * ({@link org.nesvilab.fragpipe.cmd.CmdBase#remoteRequestsMessage CmdBase.remoteRequestsMessage}).
   * The second line of defense is the getters a run reads such settings through, which drop them or
   * force the local alternative ({@link #onlyWithRemoteServices(String)},
   * {@link #forcedWithoutRemoteServices}): a reader that
   * skips that check, such as the job tracking that cancels a server job, still finds no server.
   * FragNovo's "Remote server" setting alone is no request, nor is the prediction server's checkbox
   * without a credential file; either runs locally without a word.
   *
   * <p>Deliberately kept: Philosopher's UniProt database download button, the DIA-NN and .NET
   * download buttons, Skyline's startup probe and run step, and every link that opens in the
   * browser.
   *
   * <p>Outside FragPipe's control: FragViz's WebView2 runtime on Windows; and DIA-NN, which FragPipe
   * does not include: the user supplies it, and it is closed source and was not audited. The
   * FragPipePlus Dockerfile downloads the release when the image is built, not when it runs.
   *
   * <p>The license checks make no network traffic. The commercial MSFragger, IonQuant, diaTracer,
   * FragDIA, FragNovo and FragCast check the license file FragPipe gives them with {@code --license}
   * offline, against the public key they carry: the version probe at startup and every run. None of
   * them calls license3j's hardware binding ({@code HardwareBinder}), which can query cloud metadata
   * addresses. Only MSFragger's {@code --key}, which registers a license key and which FragPipe never
   * passes, posts to fragpipe.info.
   */
  public boolean allowsRemoteServices() {
    return allowsRemoteServices;
  }

  /**
   * {@code value} where there are remote services, empty where there are none: a setting only a
   * remote service reads, such as a credential file, or the words that name one in a tooltip.
   * Without a server the run must not see the one, and the user must not read the other.
   */
  public String onlyWithRemoteServices(String value) {
    return allowsRemoteServices ? value : "";
  }

  /**
   * {@code selected} where there are remote services, true where there are none: the local
   * alternative to a remote option, such as FragNovo's Local execution.
   * Without a server it is the only choice left, whatever a workflow or the UI cache selected.
   */
  public boolean forcedWithoutRemoteServices(boolean selected) {
    return selected || !allowsRemoteServices;
  }

  /**
   * Whether MSFragger, IonQuant and diaTracer come only from the tools folder in this installation
   * ({@link FragpipeLocations#getDirTools()}). Every edition locks it: the tools come with the
   * installation, so that one installation runs the tools it was installed with. FragDIA, FragNovo
   * and FragCast are not looked up in this folder at all: they come from the installation's
   * tools/engines.
   *
   * <p>Locked: the Config tab shows the installation's folder as read-only text, without Browse, and
   * says why in its tooltip. A folder that a workflow or this computer's UI cache names is ignored,
   * and the UI cache does not save the folder either: every installation of the same version shares
   * the cache, and would load it. A headless run given {@code --config-tools-folder} warns that it
   * ignores the flag; its output and its log say so in one line, and in another when a workflow or
   * the UI cache named a folder that was ignored. {@code --help} says the flag is ignored. The Run
   * tab's queue runs every job with the installation's folder whatever the Tools folder column of
   * its job file says, and does not pass the flag to the job's headless run. A job keeps the column
   * as its job file has it, and the console notes, as the job starts, a column that named another
   * folder. The run's own {@code fragpipe.workflow} and {@code fragpipe.job} still record the
   * folder used. The decisions are made in {@link org.nesvilab.fragpipe.tabs.ToolsFolder ToolsFolder}.
   *
   * <p>The messages about a missing, invalid, too old or refused MSFragger, IonQuant, diaTracer,
   * FragDIA, FragNovo or FragCast, and the checks a run makes on the libraries that come with
   * MSFragger, end with the installation's folder and "Reinstall" and the edition's title in every
   * edition, since nothing downloads the tools
   * ({@link org.nesvilab.fragpipe.tabs.ToolsFolder#reinstallAdvice ToolsFolder.reinstallAdvice}).
   * An unexpected exception while probing a tool is still shown as it is, with its stack trace.
   */
  public boolean locksToolsFolder() {
    return locksToolsFolder;
  }

  /**
   * Whether MSFragger, IonQuant, diaTracer, FragDIA, FragNovo or FragCast reporting {@code license}
   * may be used in this edition: with any license in FragPipe, and only with
   * {@link #COMMERCIAL_LICENSE} in FragPipePlus. That takes a genuine commercial license, not merely a
   * valid binary: a free academic jar renamed to the "-Commercial-" name reports
   * {@link #ACADEMIC_LICENSE} or {@link #NO_LICENSE} and is otherwise valid, and an academic FragDIA,
   * FragNovo or FragCast says so in its {@code -V}. In either edition a commercial build is used only
   * with a license it accepts.
   */
  public boolean acceptsLicense(String license) {
    return !requiresCommercialLicense || COMMERCIAL_LICENSE.equals(license);
  }

  /**
   * Why a tool reporting {@code license} cannot be used in this edition, or empty when it can
   * ({@link #acceptsLicense}). The Config tab shows it beside the tool's version and a headless run
   * logs it: without it the tab names the version as if the tool were configured while its own
   * controls are greyed out and a run goes without it, or, for FragDIA, FragNovo and FragCast, is
   * refused.
   */
  public String licenseRejection(String toolName, String license) {
    if (acceptsLicense(license)) {
      return "";
    }
    final String reported = license == null || NO_LICENSE.equals(license) ? "no license" : "the " + license + " license";
    return programTitle + " requires a " + COMMERCIAL_LICENSE + " " + toolName + " license; this " + toolName
        + " reports " + reported + ".";
  }
}
