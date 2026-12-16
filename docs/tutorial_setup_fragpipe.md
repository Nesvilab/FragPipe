# Setting up FragPipe

FragPipe comes as a single package that includes all the tools it runs, such as MSFragger, IonQuant, diaTracer, Philosopher, Percolator, PTM-Shepherd, TMT-Integrator, and the FragViz results viewer, along with the libraries that read Thermo .raw and Bruker .d files.
For most analyses, installing FragPipe is all that is needed: there are no tools to download or configure separately.

| Platform | Download | Also needed |
|---|---|---|
| Windows (64-bit) | `FragPipe-25.0-installer.exe` | Nothing else: the installer includes Java. Bruker timsTOF (.d) data needs the [Microsoft Visual C++ Redistributable](https://aka.ms/vs/16/release/VC_redist.x64.exe). |
| Linux (64-bit) | `FragPipe-25.0-linux.zip` | Java 17 or newer, and glibc 2.28 or newer |

Both are on the [FragPipe download page](https://fragpipe.info/fragpipe/): see [Download FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#download-fragpipe).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **A new download page.** FragPipe is now downloaded from [fragpipe.info](https://fragpipe.info/fragpipe/), where academic users register once for FragPipe and all its tools. See [Download FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#download-fragpipe).
> * **All tools are included.** MSFragger, IonQuant, and diaTracer come with FragPipe, so they no longer have to be downloaded, registered, or updated separately. The Config tab now only shows which versions are in use. See [Check the Config tab](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#check-the-config-tab).
> * **No Python or EasyPQP.** FragPipe now splits databases and builds spectral libraries without Python, so the Python settings and the *Install/Upgrade EasyPQP* button are gone from the Config tab.
> * **No Mono on Linux.** FragPipe now reads Thermo .raw files on Linux without Mono.
> * **FragViz**, the new viewer for FragPipe results, is installed with FragPipe. On Windows it gets its own Start menu and desktop shortcuts.

## System requirements

FragPipe runs on 64-bit Windows and Linux. Linux needs glibc 2.28 or newer, which `ldd --version` shows: distributions from before about 2019, such as CentOS 7, are too old.

**Memory**: very simple analyses may only need 8 GB of RAM, but large or complex analyses, and timsTOF data, will likely need 24 GB or more. The amount of memory FragPipe may use is set with the *RAM* setting on the Workflow tab.

**Disk space**: FragPipe writes its results and intermediate files to the output folder you choose. Plan for about 20-50% of the size of the spectral files for data without ion mobility. Quantification of timsTOF data needs more: about 60% of the size of the .d files if they are uncompressed, and up to 250% if Bruker's compression was used.

A few tools need software that FragPipe does not include:
* Bruker timsTOF (.d) data on Windows needs the [Microsoft Visual C++ Redistributable](https://aka.ms/vs/16/release/VC_redist.x64.exe). It is already installed on many computers.
* O-Pair, which localizes O-glycans in the [glyco workflows](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#o-glycan-localization-with-o-pair), needs [.NET 6](https://dotnet.microsoft.com/en-us/download).

## Download FragPipe

FragPipe and its proprietary tools (such as MSFragger, IonQuant, diaTracer, and FragDIA) are free for academic research and education at non-profit universities and research institutes.

1. Open the [FragPipe download page](https://fragpipe.info/fragpipe/), and select the version and your operating system.
2. Enter your name, institution, and **institutional email address**. Personal email addresses are not accepted.
3. Read and accept the license agreements: the University of Michigan Academic License Agreement, and those of the Thermo RawFileReader and Bruker TDF-SDK libraries, which FragPipe uses to read Thermo .raw and Bruker .d files.
4. Click **Continue to email verification**, and enter the code sent to your email address to get the download.

Use by or for a commercial organization requires a license from Fragmatics (info@fragmatics.com). For questions about academic access, write to info@fragpipe.info.

## Install FragPipe on Windows

1. Download `FragPipe-25.0-installer.exe` (see [Download FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#download-fragpipe)).
2. Double-click the installer. You do not need administrator rights: FragPipe installs for your own user account.
3. Read the license pages:
   * **FragPipe Components and Licenses** says where the licenses of the parts of FragPipe are listed, and **Academic Use Reminder** who can use the proprietary tools without charge.
   * The **Thermo Fisher Scientific RawFileReader License** and the **Bruker TDF-SDK License** cover the libraries that FragPipe uses to read Thermo .raw and Bruker .d files. Select **I accept the agreement** on each page to continue.
4. Choose the installation folder. The default is `C:\FragPipe\FragPipe-25.0`. Install each version into its own folder, as the default does.
5. Choose the shortcuts to create: Start menu and desktop shortcuts for FragPipe and for FragViz, and whether to open `.fragviz` files (saved FragViz projects) in FragViz.
6. Click **Install**. When the installation finishes, leave **Launch FragPipe** checked and click **Finish**.

FragPipe now appears in the Start menu as **FragPipe 25.0**, and FragViz as **FragViz (FragPipe 25.0)**. The program itself is `bin\fragpipe.exe` in the installation folder.

## Install FragPipe on Linux

1. FragPipe needs Java 17 or newer. Check the installed version with `java -version`, and install a Java 17 (or newer) runtime with your distribution's package manager if needed. FragPipe uses the Java in `JAVA_HOME` if that is set, otherwise the `java` command on the `PATH`.
2. Download `FragPipe-25.0-linux.zip` (see [Download FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#download-fragpipe)) and unzip it. It contains a folder named `fragpipe-25.0`:
   ```
   unzip FragPipe-25.0-linux.zip
   ```
3. Start FragPipe:
   ```
   fragpipe-25.0/bin/fragpipe
   ```

The licenses of the FragPipe components are listed in `FRAGPIPE-COMPONENTS-AND-LICENSES.md` in the `fragpipe-25.0` folder, with the license texts in `license-texts`. The same academic license terms as on Windows apply.

To run FragPipe on a remote Linux server, either show its window on your own computer with [X forwarding](https://fragpipe.nesvilab.org/docs/tutorial_setup_x_forwarding.html), or set up the analysis on a desktop computer and run it on the server [from the command line](https://fragpipe.nesvilab.org/docs/tutorial_headless.html).

## Check the Config tab

When FragPipe opens, the **Config** tab shows how it is set up:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-config-tab.png)

* The **Engines** card shows the `tools` folder of the FragPipe installation, which FragPipe always uses, and the version of MSFragger, IonQuant, diaTracer, FragDIA, FragCast, and FragNovo. A green check means that the engine is ready. If one of them cannot be found or used, its tile says why. The top right of the card shows how many engines were found, and their license.
* The **Supporting tools** card names the other tools that FragPipe runs, with links to their websites.
* **Use an AlphaPeptDeep prediction server** is optional and not needed for most analyses: it connects FragPipe to a server that predicts spectra and retention times with AlphaPeptDeep.
* The **System information and cache** card shows the operating system, the Java version, the number of logical processors, the .NET version (if .NET is installed), and the FragPipe version. FragPipe remembers the settings of your last session: **Clear cache and close** resets all settings to their defaults and closes FragPipe; open it again to start over. **Open cache location** opens the folder that holds the saved settings.
* **Credits** shows the people behind FragPipe and its tools. At the bottom of the tab are links to the documentation and to support.

Nothing on the Config tab needs to be set before running an analysis. Go to the **Workflow** tab to load a workflow and add your files: the [FragPipe tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html) walks through a complete analysis.

## Update FragPipe

To update FragPipe, download and install the new version as described above. Each version installs into its own folder, so the previous version stays installed until you remove it, and you can compare the two.

A new version starts with the default settings: it does not take the settings of your last session from the previous version. To carry your settings over:
* Before updating, save your settings as a workflow on the Workflow tab, and load that workflow in the new version.
* Workflows that you saved with **Save to built-in folder** are in the `workflows` folder of the previous installation (**Open built-in folder** opens it). Copy them to the `workflows` folder of the new installation to see them in its list, or load them with **Custom** from the workflow list. Workflows saved with **Save to custom folder** stay where you saved them.

To remove a version on Windows, uninstall it in **Settings > Apps > Installed apps**. Uninstalling deletes the whole installation folder, including the workflows you saved to its built-in folder, so copy anything you want to keep first. On Linux, delete the `fragpipe-25.0` folder.

## Troubleshooting

* **Errors about the Bruker native library or timsTOF data on Windows**: install the [Microsoft Visual C++ Redistributable](https://aka.ms/vs/16/release/VC_redist.x64.exe), then restart FragPipe.
* **"JAVA_HOME is not set and no 'java' command could be found in your PATH" on Linux**: install Java 17 or newer, or set `JAVA_HOME` to an existing Java 17 (or newer) installation.
* **O-Pair stops with ".NET Core 6.0 was not found"**: install [.NET 6](https://dotnet.microsoft.com/en-us/download), then restart FragPipe.
* **FragPipe runs out of memory**: increase the *RAM* setting on the Workflow tab, up to a few GB less than the computer has. For large databases or many variable modifications, also set *Split database* on the MSFragger tab to 2 or more, which searches the database in that many parts.
* **Strange behavior after changing many settings**: click **Clear cache and close** on the Config tab and open FragPipe again, which restores the default settings.

To report a problem, click **Report errors** on the Run tab, which opens the [FragPipe issue tracker](https://github.com/Nesvilab/FragPipe/issues). Please include the log of the run, which **Export log** on the Run tab saves, or the `log_*.txt` file in the output folder.

#### Next: see the [FragPipe tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html).
