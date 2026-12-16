# Running FragPipe on Linux

FragPipe runs on 64-bit Linux in two ways: with its window, on a Linux desktop or on a remote server through X forwarding, or without a window, from the command line (headless mode), for example on a server or a computing cluster.
This page covers what is specific to Linux. The installation itself is described in [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#install-fragpipe-on-linux).

This page used to show shell scripts that ran MSFragger, Philosopher, and IonQuant one after another. FragPipe's headless mode has replaced them: it runs any workflow, with all its steps, from the command line (see [Run FragPipe from the command line](https://fragpipe.nesvilab.org/docs/tutorial_linux.html#run-fragpipe-from-the-command-line)).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **All tools are included.** `FragPipe-25.0-linux.zip` includes MSFragger, IonQuant, diaTracer, Philosopher, Percolator, and the other tools, built for Linux, so nothing has to be downloaded or configured on the Config tab.
> * **No Python and no Mono.** FragPipe builds spectral libraries without Python, and reads Thermo .raw files without Mono.
> * **FragViz**, the new viewer for FragPipe results, comes with FragPipe for Linux too. Its window needs the WebKitGTK 4.1 libraries (see [Requirements](https://fragpipe.nesvilab.org/docs/tutorial_linux.html#requirements)).
> * **Headless mode**: `--resume` resumes a run that failed or was stopped. `--config-tools-folder` is ignored, and `--config-python` and `--config-diann` no longer exist.

## Requirements
FragPipe needs 64-bit (x86-64) Linux, with the memory and disk space described in [System requirements](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#system-requirements), and the following software:

| Software | Needed for |
|---|---|
| glibc 2.28 or newer, as in RHEL or Rocky Linux 8 and newer distributions. Check the version with `ldd --version` | FragPipe's native Linux programs, such as FragViz, FragDIA, and PTMProphet-rs |
| Java 17 or newer | FragPipe itself |
| WebKitGTK 4.1 and GTK 3 libraries | The FragViz window. FragPipe writes the PDF summary of each run without them |
| .NET 6 (the `dotnet` command) | O-Pair, which localizes O-glycans in the [glyco workflows](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#o-glycan-localization-with-o-pair) |

* **Java**: FragPipe uses the Java in `JAVA_HOME` if that is set, otherwise the `java` command on the `PATH`. Check the version with `java -version`. To use FragPipe's window, install a full Java runtime: "headless" Java packages, such as `openjdk-17-jre-headless` on Debian and Ubuntu, lack the libraries that windows need.
* **FragViz**: some distributions, such as RHEL and Rocky Linux 8 and 9, do not provide WebKitGTK 4.1, so the FragViz window cannot open there. Open the results on another computer instead: check **Save FragViz project** on the Run tab before the run, and FragPipe writes a `.fragviz` project file to the output folder. Check **Include raw data** too, to see the spectra without the original files.
* **Skyline** runs only on Windows, so the steps on the Skyline tab cannot run on Linux.

Thermo .raw files and timsTOF .d folders need nothing else: the libraries that read them come with FragPipe, for Linux too.

## Install and start FragPipe
1. Download `FragPipe-25.0-linux.zip` from the [FragPipe download page](https://fragpipe.info/fragpipe/) (see [Download FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#download-fragpipe)).
2. Unzip it into a folder you can write to, such as your home folder. FragPipe keeps the run queue, and the workflows you save with **Save to built-in folder**, inside its own folder.
   ```
   unzip FragPipe-25.0-linux.zip
   ```
3. Start FragPipe:
   ```
   fragpipe-25.0/bin/fragpipe
   ```

FragPipe saves your settings in a folder under `~/.config/FragPipe` (or under `$XDG_CONFIG_HOME/FragPipe`, if that variable is set). **Open cache location** on the Config tab opens this folder, and **Clear cache and close** resets the settings.
To install a newer version, see [Update FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#update-fragpipe).

## Run FragPipe on a remote server
There are two ways to run FragPipe on a remote Linux server:
* Show FragPipe's window on your own computer with [X forwarding](https://fragpipe.nesvilab.org/docs/tutorial_setup_x_forwarding.html), and use FragPipe as on a desktop computer.
* Run FragPipe without a window, from the command line, as described [below](https://fragpipe.nesvilab.org/docs/tutorial_linux.html#run-fragpipe-from-the-command-line). This also works on the nodes of a computing cluster.

FragPipe, like other programs started in an SSH session, stops when the session ends, for example when the connection is lost. To keep a long analysis running after you log out, run it in headless mode inside `screen` or `tmux`, or with `nohup`.

FragPipe can also run in a container: see [Pulling and running FragPipe using Docker or Singularity](https://fragpipe.nesvilab.org/docs/tutorial_docker.html).

## Run FragPipe from the command line
In headless mode, FragPipe runs a saved workflow on a list of files, without opening a window:

```
fragpipe-25.0/bin/fragpipe --headless --workflow <workflow file> --manifest <manifest file> --workdir <output folder>
```

1. Set up the analysis in the FragPipe window, on the server or on another computer. On the Workflow tab, save the settings with **Save to custom folder** (a `.workflow` file), and the list of files, with their experiments, bioreplicates, and data types, with **Save as manifest** (a `.fp-manifest` file).
2. Both are text files. The manifest holds the paths of the spectral files, and the workflow holds the path of the FASTA file (`database.db-path`). If you saved them on another computer, change these paths to where the files are on the Linux machine (see [Edit the workflow file](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#edit-the-workflow-file)).
3. Run the command above. `--ram` sets the memory FragPipe may use, in GB (0 lets FragPipe decide), and `--threads` the number of threads. Without them, FragPipe uses the memory and threads saved in the workflow file, or if it has none, 0 and the number of cores minus 1. `--dry-run` shows the commands without running them.

Run `fragpipe-25.0/bin/fragpipe --help` for the list of options, and see [Running FragPipe from the command line (headless mode)](https://fragpipe.nesvilab.org/docs/tutorial_headless.html) for details.

* **Resume a run**: if a run fails or is stopped, run the same command again with `--resume`. FragPipe then skips the steps that `fragpipe-progress.tsv` in the output folder records as finished (see [Resume a failed or stopped run](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#resume-a-failed-or-stopped-run)). A run started in the FragPipe window can be resumed the same way, with the workflow and manifest that it saved in its output folder:
  ```
  fragpipe-25.0/bin/fragpipe --headless --resume --workflow <output folder>/fragpipe.workflow --manifest <output folder>/fragpipe-files.fp-manifest --workdir <output folder>
  ```
  In the FragPipe window, right-click the failed or stopped run in the Run tab's queue and choose **Resume**.
* **Options of earlier versions**: FragPipe 25.0 ignores `--config-tools-folder`, as the tools come with FragPipe. It stops with *Cannot recognize the argument* when given `--config-python` or `--config-diann`, which no longer exist: remove them from older scripts.

## Troubleshooting
* **"JAVA_HOME is not set and no 'java' command could be found in your PATH"**: install Java 17 or newer, or set `JAVA_HOME` to an existing Java 17 (or newer) installation.
* **"JAVA_HOME is set to an invalid directory"**: `JAVA_HOME` must be the folder of a Java installation, the one that holds `bin/java`.
* **The FragPipe window does not open over SSH**: check the [X forwarding setup](https://fragpipe.nesvilab.org/docs/tutorial_setup_x_forwarding.html), and that the Java on the server is not a "headless" package.
* **The FragViz window does not open**: the WebKitGTK 4.1 or GTK 3 libraries are missing. This command lists the libraries that cannot be found:
  ```
  ldd fragpipe-25.0/tools/supporting/fragviz/linux/fragviz-gui-linux-x86_64 | grep "not found"
  ```
* **"Permission denied" when FragPipe starts or runs a tool**: the files lost their execute permission, for example because the zip was extracted on Windows and then copied to Linux. Extract `FragPipe-25.0-linux.zip` on Linux with `unzip`, which keeps the permissions.
* **O-Pair stops with ".NET Core 6.0 was not found"**: install .NET 6, so that the `dotnet` command is on the `PATH`.

For other problems, see the [troubleshooting section](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#troubleshooting) of Setting up FragPipe.
