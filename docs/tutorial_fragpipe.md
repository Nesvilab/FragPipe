# Using FragPipe

FragPipe runs a complete analysis of mass spectrometry proteomics data, from the search of the spectra to quantified proteins, peptides, and modification sites.
Each step of the analysis is set up on its own tab, and a **workflow** sets up all the tabs at once for a type of experiment, such as label-free quantification, TMT, open search, or glycoproteomics.
Once FragPipe is [set up](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html), an analysis can be as simple as choosing a workflow, adding the spectral files, choosing a protein database, and clicking **RUN**.

This tutorial walks through the tabs of FragPipe in the order they are used. Click a tab below to see what it does (the tabs are in the same order as in FragPipe):

<div class="tabs app" data-label="FragPipe tabs" markdown="1">
<div class="tab-panel" data-label="Config" data-icon="{{ '/assets/img/tabs/150-cogs.png' | relative_url }}" markdown="1">
Shows the FragPipe version and the tools it includes.

[Configure FragPipe →](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-fragpipe){: .tab-goto}
</div>
<div class="tab-panel" data-label="Workflow" data-icon="{{ '/assets/img/tabs/icon-workflow-16.png' | relative_url }}" markdown="1">
Loads or saves a workflow, sets the memory and threads, and lists the spectral files with their experiments and bioreplicates.

[Select workflow and add spectral files →](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#select-workflow-and-add-spectral-files){: .tab-goto}
</div>
<div class="tab-panel" data-label="DIA Pseudo MS2" data-icon="{{ '/assets/img/tabs/dia-umpire-16x16.png' | relative_url }}" markdown="1">
Extracts pseudo-MS/MS spectra from DIA data.

<div class="tab-tools"><span class="tool-chip">DIA-Umpire</span><span class="tool-chip">diaTracer</span></div>

[DIA data →](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#dia-data){: .tab-goto}
</div>
<div class="tab-panel" data-label="Database" data-icon="{{ '/assets/img/tabs/icon-dna-helix-16.png' | relative_url }}" markdown="1">
Sets the protein sequence database, which can be downloaded from UniProt.

[Specify a protein sequence database →](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#specify-a-protein-sequence-database){: .tab-goto}
</div>
<div class="tab-panel" data-label="MSFragger" data-icon="{{ '/assets/img/tabs/bolt-outlined-16.png' | relative_url }}" markdown="1">
Database search with MSFragger.

<div class="tab-tools"><span class="tool-chip">MSFragger</span></div>

[Configure MSFragger search →](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-msfragger-search){: .tab-goto}
</div>
<div class="tab-panel" data-label="Validation" data-icon="{{ '/assets/img/tabs/icon-filtration-16.png' | relative_url }}" markdown="1">
Rescoring, PSM validation, site localization, protein inference, and FDR filtering.

<div class="tab-tools"><span class="tool-chip">MSBooster</span><span class="tool-chip">Percolator</span><span class="tool-chip">PeptideProphet</span><span class="tool-chip">PTMProphet-rs</span><span class="tool-chip">ProteinProphet</span><span class="tool-chip">Philosopher</span></div>

[Validation →](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#validation){: .tab-goto}
</div>
<div class="tab-panel" data-label="De Novo" data-icon="{{ '/assets/img/tabs/bolt-outlined-16.png' | relative_url }}" markdown="1">
De novo peptide sequencing.

<div class="tab-tools"><span class="tool-chip">FragNovo</span></div>

[De novo sequencing →](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html){: .tab-goto}
</div>
<div class="tab-panel" data-label="Glyco" data-icon="{{ '/assets/img/tabs/glyco-16.png' | relative_url }}" markdown="1">
Glycan assignment and FDR, and O-glycan localization.

<div class="tab-tools"><span class="tool-chip">GlycoShepherd</span><span class="tool-chip">O-Pair</span></div>

[Glycoproteomics tutorial →](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html){: .tab-goto}
</div>
<div class="tab-panel" data-label="Library Builder" data-icon="{{ '/assets/img/tabs/icon-library-16.png' | relative_url }}" markdown="1">
Builds spectral libraries, mainly for DIA analysis.

<div class="tab-tools"><span class="tool-chip">FragSpecLib</span><span class="tool-chip">FragCast</span></div>

[DIA tutorial →](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html){: .tab-goto}
</div>
<div class="tab-panel" data-label="Quant" data-icon="{{ '/assets/img/tabs/icon-scales-balance-color-2-16.png' | relative_url }}" markdown="1">
Quantification: IonQuant for label-free and MS1-labeled (e.g., SILAC) data, TMT-Integrator for TMT/iTRAQ data, FragDIA for DIA data.

<div class="tab-tools"><span class="tool-chip">IonQuant</span><span class="tool-chip">TMT-Integrator</span><span class="tool-chip">FragDIA</span></div>

[Label-free quantification →](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#lfq-label-free-quantification){: .tab-goto}
</div>
<div class="tab-panel" data-label="Skyline" data-icon="{{ '/assets/img/tabs/icon-skyline-16.png' | relative_url }}" markdown="1">
Exports the results to Skyline.

<div class="tab-tools"><span class="tool-chip">Skyline</span></div>

[Exporting results to Skyline →](https://fragpipe.nesvilab.org/docs/tutorial_skyline.html){: .tab-goto}
</div>
<div class="tab-panel" data-label="Special Reports" data-icon="{{ '/assets/img/tabs/185-clipboard.png' | relative_url }}" markdown="1">
Reports for special types of experiments: PTM-Shepherd (open and mass offset searches), GlycoReporter (glyco), and FPOP-Reporter (FPOP).

<div class="tab-tools"><span class="tool-chip">PTM-Shepherd</span><span class="tool-chip">GlycoReporter</span><span class="tool-chip">FPOP-Reporter</span></div>

[PTMs and special reports →](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#ptms-and-special-reports){: .tab-goto}
</div>
<div class="tab-panel" data-label="Run" data-icon="{{ '/assets/img/tabs/video-play-16.png' | relative_url }}" markdown="1">
Sets the output folder, runs the analysis, and keeps the queue of runs.

[Run FragPipe →](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#run-fragpipe){: .tab-goto}
</div>
<div class="tab-panel" data-label="Downstream" data-icon="{{ '/assets/img/tabs/icon-saint-20.png' | relative_url }}" markdown="1">
Opens the results in FragViz or FragPipe-Analyst, and runs SAINTexpress for AP-MS data.

<div class="tab-tools"><span class="tool-chip">FragViz</span><span class="tool-chip">FragPipe-Analyst</span><span class="tool-chip">SAINTexpress</span></div>

[Examine the results →](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#examine-the-results){: .tab-goto}
</div>
</div>

Not every tab is used in every analysis: the loaded workflow enables the steps it needs, and the tabs of the others can be left alone.
For complete examples with a dataset, see the tutorials for [label-free quantification](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html), [TMT](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html), and the other experiment types listed on the [FragPipe homepage](https://fragpipe.nesvilab.org/). The output files are described [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **The tools come with FragPipe.** MSFragger, IonQuant, diaTracer, and the other tools no longer need to be downloaded or located on the Config tab, and Python is no longer needed. See [Configure FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-fragpipe).
> * **Workflow tab**: the *IM-MS* / *Regular MS* choice is gone: FragPipe treats the data as timsTOF ion mobility data when Bruker .d files are loaded. It also sets the data type (DDA, DDA+, or DIA) of each file from the file's contents. See [Select workflow and add spectral files](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#select-workflow-and-add-spectral-files).
> * **Validation tab**: the steps are shown in order across the top of the tab, a *Preset* sets the filtering for a type of analysis, the FDR levels, the filter method, and the group FDR have their own boxes, and **PTMProphet-rs** replaces PTMProphet. Crystal-C is no longer a separate step: MSFragger removes open search artifacts itself. See [Validation](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#validation).
> * **Quant tab**: label-free, isobaric, and DIA quantification are now sub-tabs of one **Quant** tab. IonQuant is the only tool for MS1-based quantification; FreeQuant is no longer included. See [LFQ: Label-free Quantification](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#lfq-label-free-quantification) and [Isobaric Labeling-Based Quantification](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#isobaric-labeling-based-quantification).
> * **Special Reports tab**: PTM-Shepherd (formerly on the PTMs tab), GlycoReporter, and FPOP-Reporter. See [PTMs and special reports](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#ptms-and-special-reports).
> * **Run tab**: runs wait in a **run queue**, so you can set up and add the next analysis while one is running. Every run also writes a PDF summary, `fragpipe-report.pdf`, to its output folder. See [Run FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#run-fragpipe).
> * **FragViz** replaces the FragPipe-PDV viewer. See [Examine the results](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#examine-the-results).

## Before you start: spectral file formats

FragPipe reads mzML, Thermo .raw, Bruker timsTOF .d, and .mgf files. Not every step works with every format: see the [table of supported formats](https://fragpipe.nesvilab.org/#supported-instruments-and-file-formats) on the homepage.

* **Thermo data** (with or without FAIMS) can be loaded as .raw files, or [converted to mzML with peak picking](https://fragpipe.nesvilab.org/docs/tutorial_convert.html). DIA data acquired with overlapping (staggered) windows must be [converted to mzML with demultiplexing](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-thermo-dia-raw-files-with-staggered-windows).
* **Bruker timsTOF** ddaPASEF and diaPASEF data are best loaded as the raw .d folders. Other Bruker .d files should be [converted to mzML](https://fragpipe.nesvilab.org/docs/tutorial_convert.html). If MSFragger has already searched the .d files, keep the .mzBIN files it wrote next to them: a new analysis of the same files then starts faster. The .mgf files that Bruker's software writes are not recommended: MSFragger's support for MGF files is limited, and they have no MS1 spectra for quantification (see [Analyzing timsTOF ddaPASEF data](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_pasef.html#before-you-start)).

## Configure FragPipe

When FragPipe opens, it shows the **Config** tab. In FragPipe 25.0, all the tools come with FragPipe, so nothing needs to be configured here: the tab shows the FragPipe version and the versions of the main tools. See [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#check-the-config-tab) for details, including the few programs that FragPipe does not include.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-config-tab.png)

## Select workflow and add spectral files

On the **Workflow** tab:

<figure class="hotspots" data-size="1280x848">
  <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-workflow-tab.png" alt="The Workflow tab of FragPipe, with the LFQ-MBR workflow loaded and six spectral files added" width="1280" height="848">
  <ol class="hs-legend">
    <li data-box="30,140,1009,32" data-marker="16,156"><strong>Choose a workflow</strong><span class="hs-text">Load it, or save your changes as a new one</span></li>
    <li data-box="30,395,351,34" data-marker="16,412"><strong>Memory and threads</strong><span class="hs-text">RAM 0 lets FragPipe choose</span></li>
    <li data-box="30,487,477,34" data-marker="16,504"><strong>Add the spectral files</strong><span class="hs-text">Or drag and drop them into the table</span></li>
    <li data-box="935,487,315,128" data-marker="921,551"><strong>Check the data type</strong><span class="hs-text">Detected from the files: DDA, DDA+, or DIA</span></li>
    <li data-box="30,549,604,64" data-marker="16,581"><strong>Experiments and bioreplicates</strong><span class="hs-text">Decide how the reports are organized</span></li>
    <li data-box="509,487,242,34" data-marker="765,504"><strong>Save or load a manifest</strong><span class="hs-text">The file list with its annotations</span></li>
  </ol>
</figure>

1. **Choose a workflow** from the *Select a workflow* list: it is loaded at once, and its description is shown below the list. Use **Basic-Search** for a simple closed search, or a workflow for your type of experiment, such as **LFQ-MBR** for label-free quantification or **TMT10** for TMT 10-plex data (see the [list of built-in workflows](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html)). We recommend always starting from one of the built-in workflows and changing it as needed. To keep your changes, save them as a new workflow: **Save to built-in folder** adds it to FragPipe's own `workflows` folder, so it appears in the list, while **Save to custom folder** saves it anywhere, for example to share it. To load a workflow saved elsewhere, choose **Custom** from the list.

2. **Set the memory and threads.** *RAM* is the most memory (in GB) that FragPipe may use; 0 lets FragPipe choose a safe amount from the memory of the computer. *Parallelism* is the number of threads; the default is one less than the number of logical processors.

   **Note about HPC:** on some high-performance computing systems, a RAM setting of 0 may be taken literally, so set the amount of memory yourself.

3. **Add the spectral files.** Drag and drop the files (or the .d folders) into the table, or use **Add files**, or **Add folder recursively** to add all the spectral files in a folder and its subfolders.

4. **Check the data type** of the files. While **Detect data types from file contents** is checked (the default), FragPipe reads from each file you add whether it holds DDA, DDA+ (DDA with isolation windows wider than 4 Th), or DIA data; hover over a cell of the *Data type* column to see how its type was chosen. To change it, or to use one of the other types, select the files in the table (or select none to set all of them) and click **Set DDA**, **Set DDA+**, **Set DIA**, **Set DIA-Quant**, **Set DIA-Lib**, or **Set GPF-DIA**. Hover over the *Data type* column header for a description of each type. Most workflows for DIA data use the DIA type, and the [DIA tutorial](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html) describes the others.

5. **Assign experiments and bioreplicates**, which decide how the reports are organized (described below). The **Set experiments** and **Set bioreplicates** buttons fill in the columns: **Consecutive** numbers all the files in order, **Consecutive by experiment** numbers the bioreplicates within each experiment, **By parent directory** names the experiment of each file after the folder that holds it, **By file name** after the file itself, and **Custom** sets the experiment (or bioreplicate) of the selected files to a name (or number) that you type. You can also edit a cell of the table directly. Experiment names may only contain letters, numbers, and underscores (`_`).

**Save as manifest** saves the list of files with their experiments, bioreplicates, and data types, so that **Load manifest** can restore it later, or another FragPipe run (e.g., [from the command line](https://fragpipe.nesvilab.org/docs/tutorial_headless.html)) can use it.

The *Experiment* and *Bioreplicate* columns are filled in differently for each kind of experiment:

<div class="tabs" data-label="Experiment designs" markdown="1">
<div class="tab-panel" data-label="Single experiment" markdown="1">

#### Single-experiment report
Leave the 'Experiment' and 'Bioreplicate' columns empty. Use this option if you want to analyze all input files together and generate a single merged report (e.g., building a combined spectral library from all input data).

</div>
<div class="tab-panel" data-label="Several experiments" markdown="1">

#### Multi-experiment report
Indicate the 'Experiment' and 'Bioreplicate' for each input file as shown below, where each replicate of two experimental conditions is composed of two fractions. Different fractions from the same sample should have the same 'Experiment'/'Bioreplicate' name.

| Path            | Experiment | Bioreplicate |
|-----------------|------------|--------------|
| run_name_1.mzML | Control    | 1            |
| run_name_2.mzML | Control    | 1            |
| run_name_3.mzML | Control    | 2            |
| run_name_4.mzML | Control    | 2            |
| run_name_5.mzML | Treatment  | 3            |
| run_name_6.mzML | Treatment  | 3            |
| run_name_7.mzML | Treatment  | 4            |
| run_name_8.mzML | Treatment  | 4            |

FragPipe then writes the reports of each experiment (or each experiment and bioreplicate) to its own subfolder of the output folder, as well as combined reports across all experiments.

**Note:** If you would like to use MSstats for downstream statistical analysis of FragPipe-generated reports, the 'Bioreplicate' ID (e.g., 1, 2, 3, and 4 in the table above) should not be reused by different replicates from different experiments. However, if each pair of 'Control' and 'Treatment' is from the same study subject (detailed discussion [here](https://github.com/Nesvilab/FragPipe/issues/183)), you should use the same 'Bioreplicate' ID for the corresponding 'Control' runs and 'Treatment' runs like this:

| Path            | Experiment | Bioreplicate |
|-----------------|------------|--------------|
| run_name_1.mzML | Control    | 1            |
| run_name_2.mzML | Control    | 1            |
| run_name_3.mzML | Control    | 2            |
| run_name_4.mzML | Control    | 2            |
| run_name_5.mzML | Treatment  | 1            |
| run_name_6.mzML | Treatment  | 1            |
| run_name_7.mzML | Treatment  | 2            |
| run_name_8.mzML | Treatment  | 2            |

where 'run_name_1.mzML', 'run_name_2.mzML', 'run_name_5.mzML', and 'run_name_6.mzML' are controls and treatments from the same study subject; 'run_name_3.mzML', 'run_name_4.mzML', 'run_name_7.mzML', and 'run_name_8.mzML' are controls and treatments from another study subject.

</div>
<div class="tab-panel" data-label="Affinity purification (AP-MS)" markdown="1">

#### Affinity-purification data
When analyzing AP-MS and related data (e.g. BioID) for compatibility with the Resource for Evaluation of Protein Interaction Networks ([REPRINT](https://reprint-apms.org/)) or with SAINTexpress on the **Downstream** tab, 'Experiment' names should be written as follows:

Negative controls: Put `CONTROL` in the Experiment column, and label each biological replicate with a different replicate number.

Bait IPs: Use `[GENE]_[condition]` format to describe the experiments, where `[GENE]` is the official gene symbol of the bait protein, e.g. `HDAC5`. If there are multiple conditions for the same bait protein (e.g. mutant and wt), add a condition, e.g. `HDAC5_mut`.

| Path            | Experiment | Bioreplicate |
|-----------------|------------|--------------|
| run_name_1.mzML | CONTROL    | 1            |
| run_name_2.mzML | CONTROL    | 2            |
| run_name_3.mzML | CONTROL    | 3            |
| run_name_4.mzML | HDAC5      | 1            |
| run_name_5.mzML | HDAC5      | 2            |
| run_name_6.mzML | HDAC5      | 3            |
| run_name_7.mzML | HDAC5_mut  | 1            |
| run_name_8.mzML | HDAC5_mut  | 2            |
| run_name_9.mzML | HDAC5_mut  | 3            |

**Note:** All negative controls should be labeled the same, as `CONTROL`, even if you have negative controls generated under different conditions or in different cell lines.

</div>
<div class="tab-panel" data-label="TMT/iTRAQ" markdown="1">

#### TMT/iTRAQ data
TMT/iTRAQ experiments typically consist of one or more "plexes" (multiplexed samples), each composed of multiple spectral files (if samples were prefractionated). Use 'Experiment' to denote spectral files/fractions from the same plex while leaving the 'Bioreplicate' column empty. Different plexes must be organized into separate, uniquely-named folders. E.g., if you have 2 TMT plexes, with 2 spectral files (peptide fractions) in each, you can create a folder (e.g. named 'MyData'), containing two subfolders (e.g. 'TMT1' and 'TMT2') each containing the corresponding spectral files. We recommend you load data by clicking **Add folder recursively** and selecting the 'MyData' folder, then clicking **By parent directory** under *Set experiments*, resulting in the following spectral file annotation:

| Path                 | Experiment | Bioreplicate |
|----------------------|------------|--------------|
| run_name_tmt1_1.mzML | TMT1       |              |
| run_name_tmt1_2.mzML | TMT1       |              |
| run_name_tmt2_1.mzML | TMT2       |              |
| run_name_tmt2_2.mzML | TMT2       |              |

Each plex folder also holds the plex's sample/channel annotation file (see [Isobaric Labeling-Based Quantification](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#isobaric-labeling-based-quantification)).

</div>
</div>

## DIA data

DIA data can be analyzed in several ways: by searching the DIA spectra directly with MSFragger-DIA, or by first extracting pseudo-MS/MS spectra on the **DIA Pseudo MS2** tab, with [DIA-Umpire](https://diaumpire.nesvilab.org/) for data without ion mobility, or with [diaTracer](https://diatracer.nesvilab.org/) for diaPASEF .d files. The identified peptides can then be built into a spectral library on the **Library Builder** tab, or the library can be predicted for the whole protein database with [FragCast](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html), optionally fine-tuned on the data by [transfer learning](https://fragpipe.nesvilab.org/docs/tutorial_transfer_learning.html). [FragDIA](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html) then searches the DIA runs against the library and quantifies them, on the **DIA** sub-tab of the **Quant** tab. The DIA workflows (DIA-EmpLib, DIA-PredLib, and others) set up all of these steps: see the [DIA tutorial](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html).

## Specify a protein sequence database

On the **Database** tab, use **Browse** to select a FASTA file from an earlier FragPipe analysis, or **Download** to get one from [UniProt](https://www.uniprot.org/):

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-database-tab.png)

**Download** opens the options below. Select an organism, or choose **Other** and enter a UniProt proteome ID, like 'UP000000625' for _E. coli_, or a comma-separated list of IDs, like 'UP000005640,UP000464024' for human + SARS-CoV-2. We generally recommend **Reviewed sequences only**, with decoys and common contaminants added. iRT sequences can be added as well (e.g., if you added iRT peptides to your samples), as can additional sequences from a FASTA file of your own (under *Spike-in sequences*). Click **OK**, then choose the folder to download the database to.

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-database-download.png" width="363">

The database must contain decoy sequences (and should contain common contaminants), and FragPipe shows how many of its entries are decoys: about 50% is expected. If you use a custom FASTA database, click **Add decoys** to add decoys, or decoys and common contaminants, to it. **Please note that sequence headers need to follow specific [formatting](https://github.com/Nesvilab/philosopher/wiki/How-to-prepare-a-protein-database#header-formatting); UniProt databases are generally recommended.**

To combine two existing databases (e.g., custom protein sequence files A.fas and B.fas) that do not yet contain decoys or contaminants, use Philosopher, which is in the `tools\supporting\philosopher` folder of your FragPipe installation:
1) Open a command line window and go to the folder with the two database files.
2) Run `philosopher workspace --init`, where `philosopher` is the full path to the Philosopher program file.
3) Run `philosopher database --custom A.fas --add B.fas --contam`. The `--custom` option adds decoy (reversed) sequences, and `--contam` adds common [contaminants](https://www.thegpm.org/crap/).
4) Optionally, run `philosopher workspace --clean` to delete the intermediate files of these steps.

The **Metaproteomics database preparation (FragMeta, beta)** box below is only used for metaproteomics workflows.

## Configure MSFragger search

On the **MSFragger** tab, check that the search parameters suit your data. The loaded workflow sets them for its type of experiment, so usually only a few need to be changed, such as the enzyme or the variable modifications. To keep changed parameters, save the workflow on the Workflow tab.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-msfragger-tab.png)

**Note about calibration and optimization:** *Calibration and optimization* is set, by default, to "Mass calibration, parameter optimization". It effectively performs multiple simplified MSFragger searches with different parameters to find the optimal settings for your data. In practice, it results in 5-10% more identified PSMs at the expense of increased analysis time. To save time, consider changing this option to "Mass calibration" or even "None", especially if you already know your data (e.g. from previous searches of the same or similar files) and can adjust the corresponding MSFragger parameters (fragment tolerance, number of peaks used, intensity transformation) manually, if needed.

**Note about highly complex searches:** for nonspecific searches, or searches with many variable modifications, MSFragger may need more memory than the computer has. Set *Split database* (in *Protein digestion*) to 2 or more to search the database in that many parts.

**Note about custom enzymes:** to use an enzyme not listed in the *Load rules* list, choose `nonspecific` from *Load rules*, enter the custom cleavage rules (*Cuts*, *No cuts*, and *Sense*), then select `ENZYMATIC` as the *Cleavage*.

**Modifications** are set in the two tables of the *Modifications* box: check a row to use it, edit its site or mass, or add one with **Add common mod...**. Searches for modifications that are too large, too many, or too labile for variable modifications, such as glycans, use [mass offsets](https://fragpipe.nesvilab.org/docs/tutorial_offset.html), which are set with **Edit mass offsets...** in *Advanced options*.

## Validation

If you loaded one of the built-in workflows, the **Validation** tab is already set up for it. The steps run in this order:

<ol class="flow">
  <li><span class="flow-kicker">1 · Rescoring</span><span class="flow-tool">MSBooster</span><span class="flow-desc">Predicted spectra, retention time, and ion mobility as features</span></li>
  <li><span class="flow-kicker">2 · PSM validation</span><span class="flow-tool">Percolator or PeptideProphet</span><span class="flow-desc">Probability of each PSM</span></li>
  <li class="optional"><span class="flow-kicker">3 · Site localization</span><span class="flow-tool">PTMProphet-rs</span><span class="flow-desc">Optional: phospho and other PTMs</span></li>
  <li><span class="flow-kicker">4 · Protein inference</span><span class="flow-tool">ProteinProphet</span><span class="flow-desc">Proteins from the peptides</span></li>
  <li class="is-output"><span class="flow-kicker">5 · FDR filter and report</span><span class="flow-tool">Philosopher</span><span class="flow-desc">psm.tsv, ion.tsv, peptide.tsv, protein.tsv</span></li>
</ol>

The same steps are shown across the top of the tab; each is turned on or off with the check box of its box below:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-validation-tab.png)

**Update settings with a Preset** sets how strictly the results are filtered, and leaves the other settings as they are: *Default (whole proteome)* filters at 1% FDR at every level, *No filtering* keeps everything, and *Purified protein* turns off the protein FDR filter, for samples of one or a few proteins.

1. **Rescoring (MSBooster)** predicts spectra, retention times, and (for timsTOF data) ion mobility with deep learning, and adds how well they match as features for Percolator. It increases identifications, particularly for DIA and immunopeptidomics (HLA) data, and requires Percolator.
2. **PSM validation** with [Percolator](https://github.com/percolator/percolator/wiki) or [PeptideProphet](http://peptideprophet.sourceforge.net/). Percolator is the default in most workflows, and should perform better than PeptideProphet for low mass accuracy (e.g. ion trap) MS/MS data. Open searches use PeptideProphet, with the *Defaults for* list setting its options for each type of search.
3. **PTM site localization** with PTMProphet-rs gives the localization probability of each variable modification site; the phospho workflows use it. It localizes the variable modifications set on the MSFragger tab, so it needs no setup. *Mods affecting cleavage* sets whether a modification that stops the enzyme from cutting, such as ubiquitination of lysine, can be placed on the residue where the enzyme cut: by default (*Block unless confident (soft)*), only with a probability of 0.9 or more. To localize other modifications, check *Override defaults* and enter them in `--mods`, in the format `STY:79.966331,M:15.9949`, with masses that match the MSFragger search.
4. **Protein inference** with [ProteinProphet](http://proteinprophet.sourceforge.net/).
5. **FDR filter and report**: Philosopher filters the results to the *FDR* levels set for PSMs, ions, peptides, and proteins (1% each by default; 1 turns the filter of a level off), and writes the reports (psm.tsv, ion.tsv, peptide.tsv, protein.tsv).
   * *Method* sets how the protein FDR applies to the other levels. **Sequential** takes the PSMs that pass the PSM FDR and belong to a protein that passes the protein FDR, and filters them again at the PSM, ion, and peptide FDR. **2D** filters the PSMs of the proteins that pass the protein FDR, together with those of their decoys, at the PSM, ion, and peptide FDR, with the protein FDR fixed at 1%.
   * *Group FDR* estimates the FDR separately for groups of PSMs, such as PSMs with rare modifications. See [Group FDR](https://fragpipe.nesvilab.org/docs/tutorial_group_fdr.html).
   * *Cmd line opts* takes additional Philosopher filter options, such as `--minPepLen 8`.

For open searches, MSFragger removes open search artifacts automatically using the Crystal-C algorithm, so Crystal-C is no longer a separate step.

## PTMs and special reports

The **Special Reports** tab holds the reports for special types of experiments, on its own sub-tabs:
* **Open Search**: [PTM-Shepherd](https://github.com/Nesvilab/PTM-Shepherd/wiki/2.-PTM-Shepherd-basics) summarizes the mass shifts found by open and mass offset searches, localizes them, and can mine the spectra for diagnostic ions. See the [open search tutorial](https://fragpipe.nesvilab.org/docs/tutorial_open.html).
* **Glyco**: GlycoReporter writes the glycoform, glycosite, glycopeptide, and glycoprotein tables of glyco searches. See the [glyco tutorial](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html).
* **FPOP**: FPOP-Reporter reports the extent of modification of FPOP experiments. See the [FPOP tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html).

For glyco workflows, glycan composition assignment and FDR control are performed by GlycoShepherd on the **Glyco** tab; see [this section of the glyco tutorial](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#glycan-composition-assignment-and-fdr-with-glycoshepherd).

## LFQ: Label-free Quantification

Label-free quantification and MS1-labeled quantification (e.g., SILAC, dimethyl) are set up on the **DDA MS1** sub-tab of the **Quant** tab. Make sure **Run IonQuant** is checked. Analyses run without any quantification report spectral counts.

[IonQuant](https://ionquant.nesvilab.org/) is the quantification tool. Choose **LFQ** for label-free data, or **Labeling** for MS1-labeled data, for which the light, medium, and heavy labels are entered (see the [SILAC tutorial](https://fragpipe.nesvilab.org/docs/tutorial_silac.html)). **Add MaxLFQ** adds MaxLFQ protein intensities to the reports (recommended), and *MaxLFQ min ions* (default 1) sets how many quantified ions a protein needs. Match-between-runs (**MBR**) transfers identifications between runs, and is available for closed search workflows.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-quant-ionquant.png)

**Note:** IonQuant provides a lot of flexibility with how identifications are transferred between runs with MBR. Two of the key parameters controlling MBR are 'MBR min correlation' and 'MBR top runs'. The **MBR min correlation** parameter allows matching only between runs with an overlap-weighted correlation (Spearman correlation of [retention time, intensity, and ion mobility] * overlap in IDs) above the specified threshold (0 by default). In addition, **MBR top runs** is applied to allow transfer of ions only from the highest N (by default 10) correlated runs that are above the 'MBR min correlation'.

The optimal choice of MBR parameters depends on the experimental design. For example, in an AP-MS experiment with three replicates of Bait protein and 3 replicates of Negative Controls, one may want to set 'MBR top runs' parameter to 2, so only runs of the same kind can be used as donor runs for MBR. As a result, MBR will be performed only between Bait IP runs, or between the Control runs, but not between the two groups. Checking **MBR only within the same Experiment** has a similar effect.

If you want to allow transfer between all runs in the dataset, set 'MBR top runs' to a large value (larger than the number of runs in the dataset) and set 'MBR min correlation' to 0.

MBR is [FDR-controlled](https://www.mcponline.org/article/S1535-9476(21)00050-5/fulltext), and we recommend an *MBR ion FDR* of 0.01 (i.e., 1%, the default value). To allow more transfers (at the risk of introducing more quantification error), the MBR ion FDR can be relaxed, e.g. to 0.05 (5%).

## Isobaric Labeling-Based Quantification

TMT and iTRAQ quantification is set up on the **DDA Isobaric** sub-tab of the **Quant** tab, where [TMT-Integrator](https://tmt-integrator.nesvilab.org/) combines the reporter ion intensities into gene, protein, peptide, and modification site reports.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt2plex-proteome-quant-tab.png)

1. Check that the correct **Label type** is selected (e.g. TMT-10, TMT-16, iTRAQ-4). To change it, we recommend loading the matching workflow on the Workflow tab instead, since the label mass must also be set in the MSFragger search.
2. The *Sample/channel annotation* table has a row for each experiment set on the Workflow tab. For each one, click **Edit/Create** to name the sample in each channel, or **Browse** to load an existing annotation file. If a file whose name ends in `annotation.txt` is in the folder of the experiment's spectral files, FragPipe finds it automatically.

In the annotation window, choose the label type under *Load annotation stubs for* and click **Load into table** to list its channels, then type the name of the sample in each channel, and click **Save**:

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt2plex-annotation-dialog.png" width="433">

**Save** asks for a file name, in the folder of the experiment's spectral files, and adds `_annotation.txt` to it: for example, `plex1` is saved as `plex1_annotation.txt`. Only one annotation file is allowed per folder, so we recommend separate folders for each plex (see [TMT/iTRAQ data](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#tmtitraq-data) above). To leave a channel out of the reports, name its sample `NA`.

**Note:** Instead of naming the samples in FragPipe, you can write the annotation files in advance (as long as the file names end in 'annotation.txt'): FragPipe loads each one automatically if it is in the same folder as the corresponding spectral files. In these files, separate the channel (first column) from the sample name (second column) with a space, not a tab or any other character.

**Note:** If you have multiple plexes and added a common reference sample to each plex for bridging purposes, label these common reference samples as commonprefix_plexnumber (e.g. pool01, pool02, etc). To use this common reference as the basis for computing the ratios for each PSM, select `Reference sample` as *Define reference*, and enter the text that marks the reference channels (e.g. 'pool') as *Ref sample tag*. In each plex, exactly one sample name must contain this text; otherwise FragPipe stops before the run. Alternatively, select `Virtual` if you do not have a reference sample. With the virtual reference approach, the channel intensities of each PSM are converted to ratios by dividing each by the average intensity across all channels in that PSM. See the [multi-plex TMT tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt-2plexes.html) for an example.

## Run FragPipe

On the **Run** tab:
1. Set the **Output dir**, the folder where the results will be written. Its path must not contain spaces.
2. Click **RUN** to start the analysis. The console shows the progress of each step, and the **Run queue** shows the run with its status and time.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-run-tab.png)

* **Dry run**, checked before clicking RUN, lists the commands FragPipe would run, without running them. It is a quick way to check the settings.
* While a run is going, you can set up the next analysis and click **RUN** again: it waits in the run queue and starts when the run before it ends. See [Running multiple FragPipe jobs](https://fragpipe.nesvilab.org/docs/tutorial_batch.html) for more on the run queue.
* **Save as job** saves the current settings as a job, which **Load jobs...** adds to the run queue later.
* **Save FragViz project** packs the results into one `.fragviz` file, for example to share them or view them on another computer. Check **Include raw data** to also pack the spectra.
* **Delete temp files** deletes the large intermediate files (such as the pepXML and pin files) at the end of the run.
* **Export log** saves the console text. FragPipe also saves the log of each run to its output folder, as `log_<date>_<time>.txt`.

For help with errors, see the MSFragger [wiki](https://github.com/Nesvilab/MSFragger/wiki), the [FAQ](https://github.com/Nesvilab/MSFragger/wiki/Frequently-Asked-Questions), or search the [issues on GitHub](https://github.com/Nesvilab/FragPipe/issues?q=is%3Aissue). **Report errors** opens the issue tracker to report a new one.

## Examine the results

When the run finishes, its output folder holds the reports, such as psm.tsv, peptide.tsv, and protein.tsv, for each experiment, the combined reports across experiments, and a PDF summary of the run, `fragpipe-report.pdf`. The files are described in [Interpreting output files](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).

To browse the results, open them in **FragViz**: click **Open FragViz** on the **Downstream** tab, or the FragViz logo of the run in the run queue. FragViz shows the identified proteins, peptides, and PSMs, with the annotated spectra and chromatograms, and the quantification. See [Viewing results with FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html) for an overview, and the [label-free quantification tutorial](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html) for an example.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-downstream-tab.png)

The Downstream tab also opens [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/) for statistical analysis of the quantified proteins, and runs SAINTexpress to score protein-protein interactions in AP-MS data. The results can also be loaded into [Skyline](https://fragpipe.nesvilab.org/docs/tutorial_skyline.html), [MSstats](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html), and [Perseus](https://fragpipe.nesvilab.org/docs/tutorial_perseus.html).
