# Analyzing timsTOF ddaPASEF data

FragPipe reads Bruker timsTOF data directly from the .d folders written by the instrument, and uses the ion mobility of the precursors in rescoring and quantification.
This page covers what is specific to timsTOF data when you analyze your own ddaPASEF runs, with a label-free analysis of four HeLa runs with the **LFQ-MBR** workflow as the example.
For the steps that are the same for all data, it links to the [FragPipe tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html) and the [label-free quantification tutorial](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html). For diaPASEF data, see the [DIA tutorial](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html).

| Step | Tool | FragPipe tab |
|---|---|---|
| Input | The .d folders, with the data type of each read from its contents | Workflow |
| Search | **MSFragger**: database search | MSFragger |
| Validation | **MSBooster** (rescoring, including predicted ion mobility), **Percolator**, **ProteinProphet**, and **Philosopher** | Validation |
| Quantification | **IonQuant**: label-free quantification, with ion mobility tolerances | Quant (DDA MS1) |
| Visualization | **FragViz**: interactive viewer for the results | Downstream |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **Nothing to install or configure.** MSFragger, IonQuant, and the Bruker library that reads .d folders come with FragPipe. See [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html).
> * **No MS data type to choose.** The *Regular MS* and *IM-MS* buttons of the Workflow tab are gone: adding a .d folder makes the analysis an ion mobility analysis.
> * **The data type is read from each file.** FragPipe reads each .d folder you add and sets its *Data type*: DDA for ddaPASEF data, DIA for diaPASEF data. See [Load the .d folders](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_pasef.html#load-the-d-folders).
> * **The Quant tab**: the IonQuant settings, including the ion mobility tolerances, are on the **DDA MS1** sub-tab of the **Quant** tab (previously the *Quant (MS1)* tab).
> * **FragViz** replaces the FragPipe-PDV viewer, and every run writes `fragpipe-report.pdf`, a summary of the run, to the output folder.

## Before you start
* **Load the .d folders, not converted files.** FragPipe uses ion mobility only when the inputs are .d folders: mzML files converted from timsTOF data are analyzed as data without ion mobility. The .mgf files written by Bruker's software are not recommended either: FragPipe warns that MSFragger's support for MGF files is limited, and MGF files have no MS1 spectra for quantification. Only timsTOF .d folders can be read directly; data from other Bruker instruments must be [converted to mzML](https://fragpipe.nesvilab.org/docs/tutorial_convert.html).
* **On Windows**, the Bruker library that reads .d folders needs the [Microsoft Visual C++ Redistributable](https://aka.ms/vs/16/release/VC_redist.x64.exe), which is already installed on many computers. If FragPipe shows an error about the Bruker native library, install it and restart FragPipe (see [Troubleshooting](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#troubleshooting)).
* **Memory and disk space**: timsTOF data needs more of both than most data: likely 24 GB of RAM or more, and more disk space for quantification (see the [system requirements](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#system-requirements)). The memory FragPipe may use is set with **RAM** on the Workflow tab (0 lets FragPipe choose).
* **.mzBIN files**: the first time MSFragger searches a .d folder, it writes the spectra to an .mzBIN file next to it (X.d gives X.mzBIN). Later analyses of the same data reuse the .mzBIN file and start faster, so keep it next to its .d folder, and move them together. FragPipe does not delete .mzBIN files, even with **Delete temp files** checked on the Run tab.

## Load the .d folders
On the **Workflow** tab:

1. **Add the .d folders**: click **Add files** and select the .d folders (each run is a folder whose name ends in .d), or drag and drop them onto the file table. **Add folder recursively** adds every .d folder under the folder you choose, without looking inside the .d folders; remove anything else it adds with **Remove selected files**.
2. **Check the Data type column.** While **Detect data types from file contents** is checked (the default), FragPipe reads each .d folder and sets **DDA** for ddaPASEF data (**DDA+** if its median isolation window is wider than 4 Th). If the box is unchecked, or the contents do not settle it, FragPipe goes by the path instead, and then takes a .d folder as DIA unless its path contains "dda". Point at a *Data type* cell to see how the type was chosen. To change it, select the rows and click **Set DDA**.
3. **Assign experiments and bioreplicates.** In this example, the four HeLa runs are replicates of one sample: select them, click **Custom** next to *Set experiments* and enter `HeLa`, then click **Consecutive** next to *Set bioreplicates* to number them 1 to 4. Each run then gets its own folder of reports (HeLa_1 to HeLa_4), and the combined reports compare the four runs. For fractionated samples and other designs, see [Select workflow and add spectral files](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#select-workflow-and-add-spectral-files).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/pasef-workflow-tab.png)

## Choose a workflow
Choose the workflow for your experiment from the *Select a workflow* list at the top of the Workflow tab, as for any DDA data. There are no separate workflows for timsTOF data: FragPipe adjusts the analysis to ion mobility data by itself. For example:

| Experiment | Workflow |
|---|---|
| Label-free quantification (this example) | **LFQ-MBR** |
| Identification without quantification | **Basic-Search** |
| Phosphoproteomics with label-free quantification | **LFQ-phospho** |
| HLA immunopeptidomics | **Nonspecific-HLA** |

See the [list of built-in workflows](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html) for the others.

## Sequence database
Choose or download the protein sequence database on the **Database** tab as for any other data: see [Specify a protein sequence database](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#specify-a-protein-sequence-database). For human samples such as the HeLa runs of this example, click **Download** and get the human proteome from UniProt, with decoys and common contaminants added.

## Search and validation settings
* **MSFragger** has no settings specific to timsTOF data: the search settings of the workflow apply to .d folders as they are. To change them, see [Configure MSFragger search](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-msfragger-search).
* **MSBooster** (**Rescoring (MSBooster)** on the **Validation** tab) predicts the ion mobility of each peptide when the inputs are .d folders, besides its retention time and spectrum, and adds how well the measured ion mobility matches the prediction as a feature for Percolator.

## Quantification settings
Label-free quantification is set up on the **DDA MS1** sub-tab of the **Quant** tab, as described in [Quantification settings](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#quantification-settings) of the label-free quantification tutorial.
With .d folders, IonQuant also uses the ion mobility (1/K<sub>0</sub>) of the precursors. The **IM (1/k0)** column under **Advanced options** sets the ion mobility tolerance for quantification (**Tolerance**, 0.05 in the LFQ-MBR workflow) and for match-between-runs (**MBR tolerance**, also 0.05). These tolerances are used only for ion mobility data.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-quant-ionquant.png)

## Run the analysis
On the **Run** tab, set the **Output dir** to a new folder for the results, and click **RUN**. The first analysis of a .d folder takes longer, because MSFragger first writes its .mzBIN file (see [Before you start](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_pasef.html#before-you-start)).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/pasef-run-tab.png)

To view the results in FragViz on another computer, check **Save FragViz project** before clicking **RUN**. With **Include raw data** also checked, the .d folders are stored whole in the project, which can make it much larger. For more on the Run tab, see [Run FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#run-fragpipe).

## Ion mobility in the results
The output folder holds the same reports as for other data, described in the [guide to FragPipe results](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html). For timsTOF data, [psm.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#psmtsv) also has:
* **Ion Mobility**: the ion mobility (1/K<sub>0</sub>) of the precursor.
* Ion mobility columns of the precursor's MS1 peak, such as **Apex Ion Mobility**, from IonQuant.
* **IMScore**: how well the ion mobility matches MSBooster's prediction.

To explore the results, click **Open FragViz** on the **Downstream** tab: see [Visualizing results in FragViz](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#visualizing-results-in-fragviz) in the label-free quantification tutorial.

## Key references
Yu, F., Haynes, S. E., Teo, G. C., Avtonomov, D. M., Polasky, D. A., & Nesvizhskii, A. I. (2020). [Fast quantitative analysis of timsTOF PASEF data with MSFragger and IonQuant](https://doi.org/10.1074/mcp.TIR120.002048). Molecular & Cellular Proteomics, 19(9), 1575-1585.

Yu, F., Haynes, S. E., & Nesvizhskii, A. I. (2021). [IonQuant enables accurate and sensitive label-free quantification with FDR-controlled match-between-runs](https://doi.org/10.1016/j.mcpro.2021.100077). Molecular & Cellular Proteomics, 20, 100077.
