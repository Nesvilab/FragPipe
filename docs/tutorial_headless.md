# Running FragPipe from the command line (headless mode)

FragPipe can run without its window, from a terminal or a script: for example on a Linux server or a computing cluster, where no display is needed. This is called *headless mode*. A headless run takes its settings from a workflow file and its spectral files from a manifest file. Both files are easiest to make in the FragPipe window, on any computer.

For most desktop users, we recommend running FragPipe in its window, as in the [FragPipe tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html). The window of FragPipe running on a remote server can also be shown on your own computer with [X forwarding](https://fragpipe.nesvilab.org/docs/tutorial_setup_x_forwarding.html). To run several analyses one after another, see [Running multiple FragPipe analyses](https://fragpipe.nesvilab.org/docs/tutorial_batch.html). To run FragPipe in a container, see [Running FragPipe with Docker or Singularity](https://fragpipe.nesvilab.org/docs/tutorial_docker.html).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **No tool options.** MSFragger, IonQuant, diaTracer, and the other tools come with FragPipe, so nothing has to be set up before the first headless run. `--config-tools-folder` is ignored, with a warning. `--config-diann` and `--config-python` are gone: a command that still has them stops with *Cannot recognize the argument*. FragPipe no longer uses Python.
> * **`--resume`** runs a failed or stopped run again from its first step that did not finish. See [Resume a failed or stopped run](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#resume-a-failed-or-stopped-run).
> * **The log is written as the run goes**, to `log_<date>_<time>.txt` in the output folder. It can be followed with `tail -f`, and what was written is kept if the run is killed.
> * **PDF summary**: every run writes `fragpipe-report.pdf` to the output folder, also on servers without a display.
> * **One quantification step per run**: a workflow file that turns on more than one of DDA MS1 (IonQuant), DDA isobaric (TMT-Integrator), and DIA quantification stops the run. See [Edit the workflow file](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#edit-the-workflow-file).

## Make the workflow and manifest files
A headless run needs two text files:
* The **workflow file** (`.workflow`) holds the settings of all the tabs: which tools run, their parameters, and the database.
* The **manifest file** (`.fp-manifest`) lists the spectral files, with their experiments, bioreplicates, and data types.

To make them in the FragPipe window:
1. Set up the analysis as for a run in the window (see the [FragPipe tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html)): choose a workflow on the **Workflow** tab, add the spectral files and set their experiments and data types, choose the database on the **Database** tab, and change any other settings.
2. On the **Workflow** tab, click **Save to custom folder** and choose where to save the workflow file. FragPipe then asks for a description of the workflow.
3. Click **Save as manifest** to save the list of files as a manifest file.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-workflow-tab.png)

A saved workflow does not hold the output folder or the *RAM* and *Parallelism* (threads) settings, which belong to the computer that runs the analysis. Give the output folder, memory, and threads on the command line (see [Options](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#options)).

The two files can also come from:
* **Save as job** on the **Run** tab, which saves the workflow and the manifest, with a job file, to the `jobs` folder of the FragPipe installation (see [Save and load jobs](https://fragpipe.nesvilab.org/docs/tutorial_batch.html#save-and-load-jobs)).
* An earlier run: every run saves its settings and its list of files to its output folder, as `fragpipe.workflow` and `fragpipe-files.fp-manifest`. Use them to run the same analysis again. `fragpipe.workflow` holds all the settings of the run, including the memory and threads it ran with.
* The built-in workflows, in the `workflows` folder of the FragPipe installation. They do not name a database, so add one first (see [Edit the workflow file](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#edit-the-workflow-file)).

If the analysis runs on another computer, change the paths in both files to where the files are on that computer: the spectral files in the manifest, and the database in the workflow.

## The manifest file
The manifest file has one line for each spectral file, with four columns separated by tabs:

| Column | Contents |
|---|---|
| 1. Path | The full path of the spectral file (.raw, .d, .mzML, ...). On Windows, write the path as it is, for example `D:\data\sample01.raw` |
| 2. Experiment | The experiment (sample) the file belongs to. Characters other than letters, digits, and underscores become underscores. Can be empty |
| 3. Bioreplicate | A whole number, or empty |
| 4. Data type | DDA, DDA+, DIA, DIA-Quant, DIA-Lib, or GPF-DIA (upper or lower case) |

For example:

```
/storage/b1906_293T_proteinID_01A_QE3_122212.mzML	exp_a	1	DDA
/storage/b1922_293T_proteinID_02A_QE3_122212.mzML	exp_a	2	DDA
/storage/b1923_293T_proteinID_03A_QE3_122212.mzML	exp_b	1	DDA
/storage/b1924_293T_proteinID_04A_QE3_122212.mzML	exp_b	2	DDA
/storage/b1925_293T_proteinID_05A_QE3_122212.mzML	exp_c	1	DDA
```

* Always give the data type. Without one, FragPipe guesses it from the path of the file (a Bruker .d folder, for example, is taken as DIA). A data type that is not in the list above is read as DDA.
* Experiments, bioreplicates, and data types mean the same as on the Workflow tab: see [Select workflow and add spectral files](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#select-workflow-and-add-spectral-files).
* Empty lines, and lines that start with `#` or `//`, are skipped.
* The run stops, and says why, if a file of the manifest does not exist, if a line cannot be read (for example, a bioreplicate that is not a whole number), or if a file or folder name has characters other than letters, digits, and `_ . - + ( ) [ ]`. Spaces are not allowed, and a file name can have only one dot.

## Edit the workflow file
A workflow file has one setting per line, written as `name=value`, and can be changed with any text editor. Lines that start with `#` are comments.

**The database.** `database.db-path` is the FASTA file to search. A workflow saved after choosing a database on the **Database** tab already has it. The built-in workflows do not, so add the line to a copy of a built-in workflow:

```
database.db-path=/storage/fasta/2025-07-08-decoys-reviewed-contam-UP000005640.fas
```

In a workflow file, each backslash must be written twice, so a Windows path is written like this:

```
database.db-path=D:\\fasta\\2025-07-08-decoys-reviewed-contam-UP000005640.fas
```

(Workflows saved by FragPipe also put a backslash before the colon, as in `D\:\\fasta\\...`. Both forms work.)

**DIA-NN.** FragPipe does not include DIA-NN. To run a workflow that quantifies with DIA-NN, download DIA-NN from its [GitHub releases page](https://github.com/vdemichev/DiaNN/releases), and add the path of its executable (`DiaNN.exe` on Windows, the `diann-linux` binary on Linux; not the installer) to the workflow file:

```
diann.executable-path=/storage/software/diann/diann-linux
```

If the workflow file does not set it, the run uses the DIA-NN executable that was set on the Quant tab in the last session of FragPipe on the same computer, if there is one.

**One quantification step.** At most one of these settings can be `true`: `quantitation.run-label-free-quant` (Quant tab, **DDA MS1**), `tmtintegrator.run-tmtintegrator` (**DDA Isobaric**), and `dia.run-dia-quant` (**DIA**). A workflow that turns on more than one stops the run.

**Settings that are not in the file.** A setting that the workflow file does not have keeps its value from the last session of the same FragPipe version on that computer, or its default value if FragPipe has never been opened there. So that every run uses the settings you expect, start from a complete workflow file saved by FragPipe, rather than writing one from scratch.

To check the files before running the analysis, run FragPipe with `--dry-run` (see [Options](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#options)): it loads the workflow and the manifest, and prints the commands it would run.

## Run FragPipe from the command line
The command is `fragpipe` on Linux and `fragpipe.bat` on Windows, in the `bin` folder of the FragPipe installation: for example `fragpipe-25.0/bin/fragpipe` in the folder where the Linux download was unzipped, or `C:\FragPipe\FragPipe-25.0\bin\fragpipe.bat` in the default Windows installation folder. `fragpipe --help` prints the usage.

### Java on Windows
`fragpipe.bat` runs the Java that `JAVA_HOME` names, or else the `java` command on the `PATH`. If there is neither, it stops with *ERROR: JAVA_HOME is not set and no 'java' command could be found in your PATH.* FragPipe comes with its own Java, in the `jre` folder of the installation. To use it, set `JAVA_HOME` in the Command Prompt before running FragPipe:

```
set JAVA_HOME=C:\FragPipe\FragPipe-25.0\jre
C:\FragPipe\FragPipe-25.0\bin\fragpipe.bat --help
```

(In PowerShell, use `$env:JAVA_HOME = "C:\FragPipe\FragPipe-25.0\jre"`.) On Linux, FragPipe needs Java 17 or newer, in `JAVA_HOME` or on the `PATH` (see [Install FragPipe on Linux](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#install-fragpipe-on-linux)).

### Options

| Option | Description |
|---|---|
| `--headless` | Run without the window. Required |
| `--workflow <file>` | The workflow file. Required |
| `--manifest <file>` | The manifest file. Required |
| `--workdir <folder>` | The output folder. Required. It is created if it does not exist. Its path must not contain spaces. If it holds the results of an earlier run, they may be overwritten |
| `--threads <number>` | The number of threads. Without it, the run uses the workflow's `workflow.threads` if it has one, or else one less than the number of logical processors. `0` uses all the logical processors |
| `--ram <number>` | The most memory, in GB, that FragPipe may use. Without it, the run uses the workflow's `workflow.ram` if it has one, or else 0, which lets FragPipe choose |
| `--dry-run` | Load the files and print the commands FragPipe would run, without running them or writing any results |
| `--resume` | Resume the failed or stopped run in the output folder (see [Resume a failed or stopped run](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#resume-a-failed-or-stopped-run)) |
| `-h`, `--help` | Print the usage and stop. Any other options are ignored |
| `--config-tools-folder <folder>` | Ignored, with a warning: FragPipe always uses the `tools` folder of its installation |

On a computing cluster, set `--threads` and `--ram` to the cores and memory that the job was given. On some clusters a RAM setting of 0 may be taken literally, so give the memory yourself.

### Examples
Analyze the files of a manifest with the settings of a workflow, with 32 threads and up to 120 GB of memory, and write the results to `/storage/project/results`:

```
fragpipe-25.0/bin/fragpipe --headless --workflow /storage/project/lfq.workflow --manifest /storage/project/lfq.fp-manifest --workdir /storage/project/results --threads 32 --ram 120
```

Check the files first, printing the commands without running them:

```
fragpipe-25.0/bin/fragpipe --headless --workflow /storage/project/lfq.workflow --manifest /storage/project/lfq.fp-manifest --workdir /storage/project/results --dry-run
```

The same analysis on Windows, in a Command Prompt:

```
set JAVA_HOME=C:\FragPipe\FragPipe-25.0\jre
C:\FragPipe\FragPipe-25.0\bin\fragpipe.bat --headless --workflow D:\project\lfq.workflow --manifest D:\project\lfq.fp-manifest --workdir D:\project\results --threads 32 --ram 120
```

FragPipe exits with code 0 when the run finished, and with another code when it failed, so scripts and cluster jobs can check the result. In a Windows batch file (.bat), start each FragPipe command with `call`, as in `call C:\FragPipe\FragPipe-25.0\bin\fragpipe.bat --headless ...`: without it, the batch file ends after the first run.

## Resume a failed or stopped run
FragPipe records the steps of a run, and which of them finished, in `fragpipe-progress.tsv` in the output folder. If a run fails or is stopped, for example because the cluster job ran out of time, fix the cause and run the same command again with `--resume`:

```
fragpipe-25.0/bin/fragpipe --headless --workflow /storage/project/lfq.workflow --manifest /storage/project/lfq.fp-manifest --workdir /storage/project/results --threads 32 --ram 120 --resume
```

The run skips the steps that finished, and starts from the first step that did not. It prints which steps it skips. If no earlier run in the folder recorded its steps, the run starts from the beginning.

Resume with the same workflow, manifest, and output folder. The finished steps are recognized by their names, so a step that finished is skipped even if its settings have changed since. To run the analysis again with other settings, leave out `--resume`, or use a new output folder.

In the FragPipe window, **Resume** in the run queue does the same (see [Resume, restart, or repeat a run](https://fragpipe.nesvilab.org/docs/tutorial_batch.html#resume-restart-or-repeat-a-run)).

## Output and logs
A headless run writes the same results as a run in the window. They are described in the [Guide to FragPipe results](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html). In particular:

* **The log.** What FragPipe prints in the terminal is also written to `log_<date>_<time>.txt` in the output folder, as the run goes. FragPipe prints the name of the file as the run starts (*Headless log is being written live to: ...*), so it can be followed from another terminal with `tail -f`. What was written stays in the file if the run is killed. If a check stops the run before its first step, the log says why.
* **The summary.** At the end of the run, FragViz writes `fragpipe-report.pdf`, a summary with the numbers of identifications, the settings, the time taken by each step, and quality plots. It needs no display.
* **The settings.** `fragpipe.workflow`, `fragpipe-files.fp-manifest`, and `fragpipe.job` hold the settings and files of the run, and `fragpipe-progress.tsv` the steps that finished (see [Summary, logs, and settings](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#summary-logs-and-settings)).
* **Viewing the results.** To browse the results in FragViz on your own computer, copy the output folder there, set it as the **Output dir** on the **Run** tab, and click **Open FragViz** on the **Downstream** tab. Or check **Save FragViz project** on the **Run** tab before saving the workflow (`tab-run.save_fragviz_project=true` in the workflow file): the run then packs its results into one file, `<output folder name>.fragviz`, in the output folder. Check **Include raw data** (`tab-run.fragviz_project_include_raw=true`) to pack the spectra as well, which makes the file much larger.

## TMT and iTRAQ annotation files
A headless run cannot ask for the sample of each channel, so it finds the annotation file of each plex next to its spectral files:
1. Put all the spectral files of each experiment (plex) in a folder of their own.
2. Put the annotation file of the plex in the same folder, with a name that ends in `annotation.txt`. There must be only one such file in each folder.

The FragPipe window saves the annotation files it makes as `..._annotation.txt` in the folder of the spectral files. The format of the file is described in [Sample and channel annotation](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#sample-and-channel-annotation).

## Troubleshooting

| Message | What to do |
|---|---|
| *Cannot recognize the argument ...* | Remove the option that FragPipe does not know, such as `--config-diann` or `--config-python` from an earlier version |
| *It looks like you want to run FragPipe in headless mode, but you did not add --headless flag* | Add `--headless` |
| *Please provide --workflow \<path to workflow file\> in the headless mode.* (or *--manifest*) | The option is missing, or its file does not exist or cannot be read. Check the path |
| *ERROR: JAVA_HOME is not set and no 'java' command could be found in your PATH.* | On Windows, set `JAVA_HOME` (see [Java on Windows](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#java-on-windows)). On Linux, install Java 17 or newer |
| *Output directory path contains whitespace characters* | Choose an output folder whose path has no spaces |
| *Some loaded files don't exist. Please double check.* | The paths in the manifest must be the paths of the files on the computer that runs the analysis |
| *The following files have disallowed characters in their file or directory names* | Rename the files or folders (see [The manifest file](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#the-manifest-file)) |
| *... could not be read (the path must name a file, the replicate must be a whole number)* | Fix the lines of the manifest that the message lists |
| *DIA-NN is selected in the Quant tab, but no DIA-NN executable is set.* | Set `diann.executable-path` in the workflow file (see [Edit the workflow file](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#edit-the-workflow-file)) |
| *The workflow turns on ..., but only one quantification step can run.* | Set only one of the quantification settings to `true` |
| *Cannot resume the run: could not read which steps finished from ...* | `fragpipe-progress.tsv` in the output folder cannot be read. Run without `--resume` to start from the beginning |

To report a problem, open an issue on the [FragPipe issue tracker](https://github.com/Nesvilab/FragPipe/issues), and include the `log_*.txt` file of the run.
