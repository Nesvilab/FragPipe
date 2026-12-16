# Running multiple FragPipe analyses (run queue and jobs)

FragPipe can run several analyses one after another, so that the next analysis can be set up while one runs. The **Run queue** on the **Run** tab holds the runs: each click of **RUN** during a run adds the next analysis to the queue. An analysis can also be saved as a *job*, to be queued later, shared, or run from the command line.

This page describes the run queue, jobs and job files, and how to run a list of jobs as a script. For a single analysis, see [Run FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#run-fragpipe) in the FragPipe tutorial, and for runs without the FragPipe window, [Running FragPipe from the command line](https://fragpipe.nesvilab.org/docs/tutorial_headless.html).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **The run queue replaces the Batch tab.** It is on the **Run** tab. **Load jobs...** replaces *Load job(s)* and *Load job manifest*, and **Save queue...** replaces *Save job manifest* and *Write jobs to batch script*. **Save as job** saves a job without adding it to a table: load it into the queue with **Load jobs...**.
> * **RUN during a run queues the next analysis**, with the settings it had when **RUN** was clicked, so the settings can be changed for the next analysis right away.
> * **Resume**, **Restart**, and **Queue this run again**, in the right-click menu of the queue, run a failed, stopped, or finished run again. **Resume** skips the steps that finished.
> * **The queue is kept when FragPipe closes**: the runs that had not finished are back in the queue the next time FragPipe starts.
> * **The Tools folder column of job files is ignored**: FragPipe always runs the tools of its own installation.

## Queue runs from the Run tab
The **Run queue**, under the buttons of the **Run** tab, lists the runs that are waiting, running, or have ended:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/batch-run-queue.png)

To run several analyses:
1. Set up the first analysis (workflow, spectral files, database, settings, and **Output dir**) and click **RUN**. It runs in the FragPipe window, as a single run does.
2. While it runs, set up the next analysis, with another **Output dir**, and click **RUN** again. The run is added to the end of the queue, and starts once the runs ahead of it have ended.
3. Repeat for each analysis.

When **RUN** adds a run to the queue, FragPipe saves the settings and the list of files at that moment, in the `jobs/queue` folder of the FragPipe installation, so the settings can be changed for the next analysis right away. A queued run runs as a headless FragPipe (see [Running FragPipe from the command line](https://fragpipe.nesvilab.org/docs/tutorial_headless.html)): its output is shown in the console, and its log is written to its output folder as it goes. Before adding a run, FragPipe asks whether to go on if another run of the queue writes into the same output folder, or if the output folder is not empty.

The runs run one at a time, in the order of the queue. A run that fails does not stop the queue: the next run starts. The console shows the running run, and its title, *Console: ...*, names the output folder of that run.

The columns of the queue:

| Column | Contents |
|---|---|
| **#** | Position in the queue |
| **Status** | **Queued** (waiting), **Running**, **Done**, **Failed**, or **Stopped** |
| **Output folder** | The output folder of the run. Double-click a run to open its folder |
| **Time** | How long the run has been running, or how long it took |
| **View results** | For a run that has ended, the FragViz logo: click it to open the results in FragViz |

## Manage the queue
The buttons above the queue:

| Button | What it does |
|---|---|
| **Start queue** | Starts the waiting runs, in order. **RUN** also starts the queue |
| **Move up**, **Move down** | Move the selected waiting runs earlier or later. Alt+Up and Alt+Down, or dragging the runs, do the same |
| **Remove** | Takes the selected runs out of the queue (or press Delete). A running run stays: **Stop** stops it |
| **Undo remove** | Puts back the runs removed last (or press Ctrl+Z) |
| **Clear finished** | Takes the runs that have ended out of the queue |
| **Load jobs...** | Adds the runs of job files to the end of the queue (see [Save and load jobs](https://fragpipe.nesvilab.org/docs/tutorial_batch.html#save-and-load-jobs)) |
| **Save queue...** | Saves the runs of the queue as a job list, or as a script (see [Save and load jobs](https://fragpipe.nesvilab.org/docs/tutorial_batch.html#save-and-load-jobs)) |

Right-click a run for more:
* **Move to top**, **Move up**, **Move down**, and **Move to bottom** move waiting runs.
* **Resume**, **Restart**, and **Queue this run again** run a run again (see [Resume, restart, or repeat a run](https://fragpipe.nesvilab.org/docs/tutorial_batch.html#resume-restart-or-repeat-a-run)).
* **Remove** and **Undo remove**, as the buttons.
* **Open in FragViz**, **Open output folder**, and **Open log**, which opens the newest log in the output folder.
* **Load its settings into FragPipe** loads the workflow, the spectral files, the output folder, the database, and the memory and threads of the run into the FragPipe window, for example to change them for another run.

**Stop**, next to **RUN**, stops the running run and the queue: the waiting runs wait until **Start queue** or **RUN** is clicked. A **Dry run** cannot start while a run of the queue is running.

If FragPipe is closed while runs are running or waiting, they are kept. The next time FragPipe starts, they are back in the queue, waiting: click **Start queue** to run them. A run that was running when FragPipe closed is stopped, and starts again from the beginning (or from its first step that did not finish, if it was resuming).

## Resume, restart, or repeat a run
The right-click menu of the queue runs earlier runs again, with the settings they ran with:

* **Resume** runs a failed or stopped run again from its first step that did not finish, skipping the steps that finished, as recorded in `fragpipe-progress.tsv` in its output folder. The menu item says where the run resumes, for example *Resume from MSBooster (step 11 of 24)*. Fix the cause of the failure first, for example by freeing disk space.
* **Restart** runs the run again from the beginning. A running run is stopped first, once you confirm.
* **Queue this run again** adds a run that has ended to the end of the queue, to run again from the beginning.

All three start the queue. **Resume** and **Restart** put the run next in line. The run runs as a headless FragPipe, with the settings it ran with. For a run that ran in the FragPipe window, these are the settings it saved in its output folder (`fragpipe.job`): if it was stopped before it saved them, it cannot be run again this way.

From the command line, `--resume` does the same as **Resume** (see [Resume a failed or stopped run](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#resume-a-failed-or-stopped-run)).

## Save and load jobs
A *job* is an analysis saved to run later: a workflow file, a manifest file, and a job file (`.job`) that names them, with the output folder, the memory, and the threads. **Save as job** and **Load previous job** are on the bar at the top of the **Run** tab, and **Load jobs...** and **Save queue...** are above the queue:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/batch-run-tab-top.png)

* **Save as job** saves the current settings as a job, without running it: `<name>.workflow`, `<name>.fp-manifest`, and `<name>.job`, in the `jobs` folder of the FragPipe installation. Type the name in the *Job name (optional)* box next to the button; without one, the job is named `job_` followed by the date and time. Set the **Output dir** first. To prepare several analyses to run later, for example overnight, set up each one with its own output folder and save it as a job.
* **Load jobs...**, above the queue, adds the runs of one or more job files to the end of the queue. They wait: click **Start queue** to run them. (**RUN** would also start the queue, but it first adds the current settings as one more run.)
* **Load previous job** loads the settings of a job into the FragPipe window, to look at them or to change them: its workflow, its spectral files, the output folder, the database, and the memory and threads. If the job file holds several jobs, the first is loaded.
* **Save queue...** saves the runs of the queue, in order, either as a job list, a `.job` file that **Load jobs...** can load later, or as a script that runs them one after another in headless FragPipe (see [Run jobs from the command line](https://fragpipe.nesvilab.org/docs/tutorial_batch.html#run-jobs-from-the-command-line)). Click **Clear finished** first to save only the runs that are still to run.

Every run also saves its own job to its output folder, as `fragpipe.job`, next to `fragpipe.workflow` and `fragpipe-files.fp-manifest`. Load it with **Load jobs...** to run the same analysis again, or with **Load previous job** to change it first.

The `jobs` folder is in the FragPipe installation folder, so uninstalling FragPipe deletes it: copy the jobs you want to keep first.

## Job files
A job file is a text file with one job per line, in eight columns separated by tabs. Empty lines and lines that start with `#`, such as the header line that FragPipe writes, are skipped.

| Column | Contents |
|---|---|
| Job name (optional) | A name for the job |
| Workflow file path | The workflow file. Required |
| Manifest file path | The manifest file. Required |
| Output directory | The output folder. Required. It is created if it does not exist |
| Tools folder path (optional) | Ignored: FragPipe always uses the `tools` folder of its installation |
| Fasta path (optional) | A FASTA file to search instead of the database of the workflow |
| RAM (optional) | The most memory FragPipe may use, in GB. 0 lets FragPipe choose |
| Threads (optional) | The number of threads. 0 uses all the logical processors |

For example, a job list of two analyses with the same workflow:

```
# Job name (optional)	Workflow file path	Manifest file path	Output directory	Tools folder path (optional)	Fasta path (optional)	RAM (optional)	Threads (optional)
cohort	/storage/project/lfq.workflow	/storage/project/cohort.fp-manifest	/storage/project/results-cohort			120	32
cell-lines	/storage/project/lfq.workflow	/storage/project/cell-lines.fp-manifest	/storage/project/results-cell-lines			120	32
```

* The first four columns are required. The optional columns can be left out at the end of a line, or left empty in the middle (as the Tools folder and Fasta path are above). An empty RAM or threads column counts as 0.
* A job whose workflow, manifest, or FASTA file cannot be found is skipped, with a message.
* The **Fasta path** takes the place of the database that the workflow names, if it names one. FragPipe then runs a copy of the workflow with the new database, saved in the output folder as `fragpipe-batch-input_<number>.workflow`. The FASTA file must contain decoys, marked with the decoy tag of the workflow (such as `rev_`), as the Database tab makes them; otherwise the job is skipped.
* Job files can be written with a text editor or a script, or saved by FragPipe with **Save as job** or **Save queue...**.

## Run jobs from the command line
To run the jobs of the queue without the FragPipe window, for example on a server, click **Save queue...** and choose *Script running the jobs in headless FragPipe* as the file type. The script runs one headless FragPipe after another, with one line per job. On Linux, it looks like this:

```
#!/bin/bash
set -x

/storage/fragpipe-25.0/bin/fragpipe --headless --workflow /storage/project/lfq.workflow --manifest /storage/project/cohort.fp-manifest --workdir /storage/project/results-cohort --ram 120 --threads 32
/storage/fragpipe-25.0/bin/fragpipe --headless --workflow /storage/project/lfq.workflow --manifest /storage/project/cell-lines.fp-manifest --workdir /storage/project/results-cell-lines --ram 120 --threads 32
```

On Windows, the script is a `.bat` file, and each line starts with `call`, so that the script goes on to the next job when one ends. Its first lines set `JAVA_HOME` to the Java that comes with FragPipe, in the `jre` folder of the installation, so no other Java is needed.

The script names the FragPipe installation (and, on Windows, its Java), the workflow and manifest files, and the output folders as they are on the computer that saved it. To run it on another computer, change these paths, and the paths in the workflow and manifest files. The options of the commands are described in [Running FragPipe from the command line](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#options).
