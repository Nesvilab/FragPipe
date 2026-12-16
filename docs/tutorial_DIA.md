# Analyzing DIA data with FragPipe

FragPipe analyzes data-independent acquisition (DIA) data with a **spectral library**: a list of peptide precursors with their fragment spectra, retention times, and, for timsTOF data, ion mobilities.
**FragDIA**, FragPipe's DIA engine, looks for every precursor of the library in each DIA run, controls the false discovery rate (FDR), and quantifies the precursors, peptides, proteins, and genes across the runs.
FragPipe 25.0 builds the library in one of three ways:

* **Empirical library** (**DIA-EmpLib** workflow): the peptides that MSFragger identifies in the DIA data (or in DDA runs added to them) are built into a library by **FragSpecLib**.
* **Predicted library** (**DIA-PredLib** workflow): **FragCast** predicts the spectrum, retention time, and ion mobility of every peptide in the protein sequence database, with no search. FragCast can first be fine-tuned on the peptides identified in the data, which is called **transfer learning**; the workflows with *TL-PredLib* in their names, such as **DIA-TL-PredLib_Phospho**, do this.
* **Screened predicted library**: FragCast, fine-tuned on the data, predicts only the candidate peptides that a permissive MSFragger search finds. This keeps the library small when the search space is very large, as in nonspecific searches for HLA peptides (the **Nonspecific-HLA_DIA** workflow).

This tutorial explains how to choose between these libraries, and builds all three from a small dataset of ten DIA runs.

A DIA analysis uses the following tools, each set up on its own tab of FragPipe:

| Step | Tool | FragPipe tab |
|---|---|---|
| Pseudo-MS/MS spectra (diaPASEF data, wide-window data) | **diaTracer** or **DIA-Umpire** | DIA Pseudo MS2 |
| Search (empirical and screened libraries, transfer learning) | **MSFragger-DIA** (MSFragger for pseudo-MS/MS and DDA spectra) | MSFragger |
| Validation | **MSBooster** (rescoring with FragCast predictions), **Percolator**, **ProteinProphet**, and **Philosopher** | Validation |
| Spectral library | **FragSpecLib** (empirical library), **FragCast** (transfer learning and predicted library) | Library Builder |
| Library search and quantification | **FragDIA** | Quant, *DIA* sub-tab |
| Visualization | **FragViz**, with a *DIA Results* tab for FragDIA's results | Downstream |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **FragDIA** is FragPipe's new DIA engine. It comes with FragPipe, and is set up on the **DIA** sub-tab of the **Quant** tab (previously the *Quant (DIA)* tab). See [FragDIA](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html) for a description of FragDIA.
> * **FragSpecLib** replaces EasyPQP for building empirical spectral libraries, so DIA analysis no longer needs Python.
> * **FragCast**, included with FragPipe, predicts spectra, retention times, and ion mobilities on your own computer. It is MSBooster's default model for rescoring, predicts the libraries of the DIA-PredLib and Nonspecific-HLA_DIA workflows, and can be fine-tuned on your data. See [FragCast](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html) and [Transfer learning](https://fragpipe.nesvilab.org/docs/tutorial_transfer_learning.html).
> * **New workflows**: **DIA-EmpLib** and **DIA-PredLib** replace the *DIA_SpecLib_Quant* workflows. See [Choosing a workflow](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#choosing-a-workflow).
> * **The Library Builder tab** has three steps that can be combined: **Empirical Library**, **Transfer Learning**, and **Predicted Library**.
> * **FragViz** shows FragDIA's results on its **DIA Results** tab, with the chromatograms of each precursor and its fragments, and the library spectrum.

## Choosing a workflow
The three ways of building a library differ in where its peptides come from, and so in what they can find and how long they take:

| | Empirical library | Predicted library | Screened predicted library |
|---|---|---|---|
| Workflow | DIA-EmpLib | DIA-PredLib | Nonspecific-HLA_DIA (for HLA peptides), or DIA-PredLib set up as described below |
| Peptides in the library | Peptides identified by MSFragger at 1% FDR | Every peptide of the FASTA digest (within the precursor charge and m/z limits) | Candidates of a permissive MSFragger search (top 5 per spectrum, targets and decoys, no FDR filter) |
| Spectra, retention times, and ion mobilities | Measured in the data | Predicted by FragCast, optionally fine-tuned on the data | Predicted by FragCast, fine-tuned on the data |
| MSFragger search | Yes | No (yes for transfer learning) | Yes |
| Recommended for | diaPASEF data, where it may be faster than DIA-PredLib; PTM-enriched samples (the DIA-EmpLib_Phospho and DIA-EmpLib_Ubiq workflows); libraries built from separate DDA runs | Tryptic DIA data of whole proteomes (the recommended default) | Nonspecific searches, such as HLA peptides, and other search spaces too large to predict whole |

How each library is built and the runs quantified (dashed steps are optional):

<div class="tabs" data-label="How each DIA library is built" markdown="1">
<div class="tab-panel" data-label="DIA-EmpLib: empirical" markdown="1">
<ol class="flow">
  <li class="is-input"><span class="flow-kicker">Input</span><span class="flow-tool">DIA runs</span><span class="flow-desc">DDA runs can be added</span></li>
  <li class="optional"><span class="flow-kicker">diaPASEF only</span><span class="flow-tool">diaTracer</span><span class="flow-desc">Pseudo-MS/MS spectra</span></li>
  <li><span class="flow-kicker">Search</span><span class="flow-tool">MSFragger-DIA</span><span class="flow-desc">Then validation at 1% FDR</span></li>
  <li><span class="flow-kicker">Library</span><span class="flow-tool">FragSpecLib</span><span class="flow-desc">Measured spectra, RT, and ion mobility</span></li>
  <li class="is-output"><span class="flow-kicker">Search and quantify</span><span class="flow-tool">FragDIA</span><span class="flow-desc">Two-pass library refinement</span></li>
</ol>

**Recommended for** diaPASEF data, PTM-enriched samples, and libraries built from separate DDA runs. Library in this tutorial: about 8,200 precursors. See [Empirical library: DIA-EmpLib](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#empirical-library-dia-emplib).
</div>
<div class="tab-panel" data-label="DIA-PredLib: predicted" data-default markdown="1">
<ol class="flow">
  <li class="is-input"><span class="flow-kicker">Input</span><span class="flow-tool">FASTA database</span><span class="flow-desc">Digested as set on the MSFragger tab</span></li>
  <li class="optional"><span class="flow-kicker">Optional</span><span class="flow-tool">Transfer learning</span><span class="flow-desc">MSFragger search, then FragCast fine-tuned</span></li>
  <li><span class="flow-kicker">Prediction</span><span class="flow-tool">FragCast</span><span class="flow-desc">Every peptide of the digest</span></li>
  <li class="is-output"><span class="flow-kicker">Search and quantify</span><span class="flow-tool">FragDIA</span><span class="flow-desc">Two-pass library refinement</span></li>
</ol>

**Recommended for** tryptic DIA data of whole proteomes: the recommended default. Library in this tutorial: about 6.1 million precursors. See [Predicted library: DIA-PredLib](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#predicted-library-dia-predlib).
</div>
<div class="tab-panel" data-label="Screened predicted library" markdown="1">
<ol class="flow">
  <li class="is-input"><span class="flow-kicker">Input</span><span class="flow-tool">DIA runs</span><span class="flow-desc">and the FASTA database</span></li>
  <li><span class="flow-kicker">Search</span><span class="flow-tool">MSFragger-DIA</span><span class="flow-desc">Results used twice</span></li>
  <li><span class="flow-kicker">Transfer learning</span><span class="flow-tool">FragCast</span><span class="flow-desc">Fine-tuned on peptides at 1% FDR</span></li>
  <li><span class="flow-kicker">Prediction</span><span class="flow-tool">FragCast</span><span class="flow-desc">Search candidates: top 5 per spectrum, with decoys</span></li>
  <li class="is-output"><span class="flow-kicker">Search and quantify</span><span class="flow-tool">FragDIA</span><span class="flow-desc">With the library decoys</span></li>
</ol>

**Recommended for** nonspecific searches such as HLA peptides (the Nonspecific-HLA_DIA workflow). Library in this tutorial: about 76,000 precursors, targets and decoys. See [Screened predicted library](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#screened-predicted-library).
</div>
</div>

With all three libraries, FragDIA then searches the DIA runs against the library twice (**two-pass library refinement**): the precursors found in the first pass form a smaller library specific to the experiment, against which the second pass searches every run again, so that a precursor found in some runs can be found in the others. Each run's identifications still pass that run's own FDR.
The results are filtered to 1% FDR at the precursor and peptide levels, and to 1% experiment-wide (5% run-specific) FDR at the protein level (Nonspecific-HLA_DIA sets no protein filter), and the peptides, proteins, and genes are quantified with MaxLFQ.

A predicted library covers peptides that a search may miss in DIA spectra, but it is large: in this tutorial the predicted library holds about 6.1 million precursors, 750 times more than the empirical library. **Transfer learning** fine-tunes FragCast on the peptides identified in the data, so that its predictions match the instrument, the chromatography, and the modifications of the experiment. It needs an MSFragger search of the data, and is part of every screened predicted library.

### Other DIA workflows
The built-in workflows list has DIA workflows for other experiments, all based on the three libraries above. See the [list of built-in workflows](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#dia) for their descriptions:

| Workflow | For |
|---|---|
| [DIA-EmpLib_Phospho](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#dia-emplib_phospho), [DIA-EmpLib_Ubiq](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#dia-emplib_ubiq) | Phosphorylation and ubiquitination (diGly) sites, with site-level reports |
| [DIA-TL-PredLib_Phospho](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#dia-tl-predlib_phospho) | Phosphorylation sites, with a predicted library fine-tuned on the data: more phosphosites than DIA-EmpLib_Phospho, but several times slower |
| [MultiplexedDIA-EmpLib](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#multiplexeddia-emplib), [MultiplexedDIA-TL-PredLib](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#multiplexeddia-tl-predlib) | Multiplexed DIA with SILAC labels, with an empirical library or a predicted library fine-tuned on the data: see [Multiplexed DIA](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#multiplexed-dia) |
| [Nonspecific-HLA_DIA](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#nonspecific-hla_dia) | HLA immunopeptidomics, with a screened predicted library |
| [glyco-N-DIA](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#glyco-n-dia), [glyco-O-DIA-HCD](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#glyco-o-dia-hcd), [glyco-O-DIA-OPair](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#glyco-o-dia-opair) | Glycoproteomics: see the [glycoproteomics tutorial](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html) |
| [chemprot-ABPP-IADTB_DIA-EmpLib](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#chemprot-abpp-iadtb_dia-emplib), [chemprot-ABPP-IADTB_DIA-TL-PredLib](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#chemprot-abpp-iadtb_dia-tl-predlib) | Activity-based profiling of reactive cysteines with the IA-DTB probe, with an empirical library or a predicted library fine-tuned on the data |
| [chemprot-ABPP-isoDTB_DIA-EmpLib](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#chemprot-abpp-isodtb_dia-emplib), [chemprot-ABPP-isoDTB_DIA-TL-PredLib](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#chemprot-abpp-isodtb_dia-tl-predlib) | The same with isoDTB tags (the light tag only) |
| [chemprot-ABPP-diaTOP](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#chemprot-abpp-diatop) | Activity-based profiling of reactive cysteines with an acid-cleavable tag (diaTOP) |

## Input files and data types
FragPipe reads DIA data from:
* **Thermo** .raw files, or mzML files converted from them. FragDIA reads .raw files directly. Data acquired with overlapping (staggered) windows must be [converted to mzML with demultiplexing](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-thermo-dia-raw-files-with-staggered-windows).
* **Bruker timsTOF diaPASEF** .d folders. For the workflows that search the data, diaTracer first extracts pseudo-MS/MS spectra from them (on the **DIA Pseudo MS2** tab), which MSFragger then searches. FragDIA reads the .d folders directly.
* **SCIEX** and other instruments: convert the data to mzML (see [Converting LC/MS data files to mzML](https://fragpipe.nesvilab.org/docs/tutorial_convert.html)).

The **Data type** column of the file table on the Workflow tab says what FragPipe does with each file. FragPipe sets the type of each file from its contents when it is added; change it with the **Set ...** buttons:

| Data type | Searched by MSFragger to build the library | Searched and quantified by FragDIA |
|---|---|---|
| **DIA** | Yes | Yes |
| **DIA-Quant** | No | Yes |
| **DIA-Lib** | Yes | First pass of two-pass library refinement only: used to refine the library, not quantified or reported |
| **GPF-DIA** (gas-phase fractionated DIA) | Yes | No |
| **DDA** | Yes | No |

DIA is the usual type. Use **DIA-Lib** for runs that only help to build the library, such as gas-phase fractionation runs or runs of "boosting" samples, **DIA-Quant** for runs that should be quantified but not searched (for example, when the library is built from separate DDA runs), and **DDA** to add DDA runs to an empirical library (a hybrid library).
In the DIA-PredLib workflow, which does not search the data, all DIA and DIA-Quant files are quantified, and DIA-Lib files only refine the library.

## Tutorial dataset
This tutorial uses a subset of the data from [Integrated Proteogenomic Characterization of Clear Cell Renal Cell Carcinoma](https://doi.org/10.1016/j.cell.2019.10.007), a study by the Clinical Proteomic Tumor Analysis Consortium (CPTAC). The researchers profiled 110 tumor samples and 83 samples of normal adjacent tissue (NAT) from patients with clear cell renal cell carcinoma (ccRCC), with tandem mass tags (TMT) and with DIA. The DIA data were acquired on an Orbitrap Fusion Lumos with variable isolation windows.

This tutorial uses 10 DIA runs from 5 patients: one tumor and one NAT sample from each. To make the analysis fast, each run holds only the data of two isolation windows (613 to 650 m/z) of the original file. The ten mzML files can be downloaded from [here](https://www.dropbox.com/scl/fo/zpd2rxlh6uzg0ewyhqtir/h?rlkey=25fgtzhckw9q8adu12kd7mjnp&dl=1).

## Empirical library: DIA-EmpLib
FragPipe 25.0 includes all the tools of the DIA workflows, so nothing has to be set up on the Config tab. Its **Engines** card shows FragDIA and FragCast with their versions, and the **Supporting tools** card lists FragSpecLib:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-config-engines.png)

### Load the workflow and the data
On the **Workflow** tab:

1. Choose **DIA-EmpLib** from the *Select a workflow* list. Its description is shown below the list.
2. Add the ten mzML files with **Add files**, or drag and drop them onto the file table. Their data type is set to DIA.
3. Assign the experiments and bioreplicates: select the five tumor files (ending in `_T`), click **Custom** next to *Set experiments*, and enter `Tumor`; then do the same for the five NAT files with `NAT`. Number the bioreplicates 1 to 10, as in the table below, by typing them into the table (double-click a cell to edit it).

| Path | Experiment | Bioreplicate | Data type |
|---|---|---|---|
| CPTAC_CCRCC_W_JHU_20190112_LUMOS_C3L-00418_T.mzML | Tumor | 1 | DIA |
| CPTAC_CCRCC_W_JHU_20190112_LUMOS_C3L-00606_T.mzML | Tumor | 2 | DIA |
| CPTAC_CCRCC_W_JHU_20190112_LUMOS_C3L-01882_T.mzML | Tumor | 3 | DIA |
| CPTAC_CCRCC_W_JHU_20190112_LUMOS_C3N-00577_T.mzML | Tumor | 4 | DIA |
| CPTAC_CCRCC_W_JHU_20190112_LUMOS_C3N-00733_T.mzML | Tumor | 5 | DIA |
| CPTAC_CCRCC_W_JHU_20190112_LUMOS_C3L-00418_NAT.mzML | NAT | 6 | DIA |
| CPTAC_CCRCC_W_JHU_20190112_LUMOS_C3L-00606_NAT.mzML | NAT | 7 | DIA |
| CPTAC_CCRCC_W_JHU_20190112_LUMOS_C3L-01882_NAT.mzML | NAT | 8 | DIA |
| CPTAC_CCRCC_W_JHU_20190112_LUMOS_C3N-00577_NAT.mzML | NAT | 9 | DIA |
| CPTAC_CCRCC_W_JHU_20190112_LUMOS_C3N-00733_NAT.mzML | NAT | 10 | DIA |

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-workflow-tab.png)

FragDIA reports each run in its own columns, named after the file. The experiments and bioreplicates are used for the MSstats input (see [Skyline and MSstats](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#skyline-and-msstats)), where bioreplicate numbers must not be reused between experiments. Click **Save as manifest** to reuse the file list and its annotation later.

### Fetch a sequence database
On the **Database** tab, click **Download**, keep the default options (Homo sapiens, reviewed sequences only, with decoys and common contaminants), and choose a folder to save the database in. See [Fetch a sequence database](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#fetch-a-sequence-database) in the label-free quantification tutorial for details.

### Search and validation settings
The **MSFragger** tab shows the search settings of the workflow: fully tryptic peptides (*stricttrypsin*) of 7 to 35 residues with up to 1 missed cleavage, a 20 ppm fragment mass tolerance (refined by mass calibration and parameter optimization), and the top 5 peptides reported for each DIA spectrum. MSFragger-DIA searches each DIA spectrum directly, for the peptides whose precursors fall in its isolation window.

The *Modifications* box of the MSFragger tab sets the modifications of the search, and with them the modified peptides the library can hold: an empirical library holds the modified peptides that MSFragger identifies, and a predicted library the modified forms of the digested peptides. DIA-EmpLib and DIA-PredLib search carbamidomethylation of C (+57.02146) as a fixed modification, and oxidation of M (+15.9949) and acetylation of the protein N-terminus (+42.0106, site `[^`) as variable modifications, each at most once per peptide. The rows for phosphorylation (STY) and pyro-glutamate (`nQnC`, `nE`) are in the table, but cleared.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-msfragger-modifications.png)

To search another modification, check its row, choose it in **Add common mod...**, which fills a row with its sites and mass, or type its site and mass delta into an empty row (`n^` is any peptide N-terminus, `[^` a protein N-terminus, and `nQ` a Q at the N-terminus of a peptide). *Max variable mods* limits the number of variable modifications on a peptide, and the *Max occurrences* column the number of each. FragCast, which predicts the spectra and retention times that MSBooster rescores with, finds the composition of each modification in UniMod. A peptide with a modification that is not in UniMod is predicted with the right masses, but with the retention time and fragment intensities of the unmodified peptide, unless FragCast has been fine-tuned on that modification (see [Modifications](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html#modifications) on the FragCast page). To report modification sites, see [Modified peptides and sites](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#modified-peptides-and-sites).

The **Validation** tab rescores the search results with MSBooster, using FragCast's predictions of the spectra and retention times, then validates them with Percolator, infers proteins with ProteinProphet, and filters them to 1% FDR at the PSM, ion, peptide, and protein levels, keeping peptides of 8 residues or more. The results of all the files are validated together, so that the library holds every peptide identified in any run.

### Library settings
The DIA-EmpLib workflow checks only **Empirical Library** on the **Library Builder** tab. FragSpecLib builds the library from the peptides that pass the FDR filter (psm.tsv and peptide.tsv), taking the fragment intensities from the spectra and aligning the retention times (and ion mobilities) of all the runs:

* **RT calibration**: *Automatic selection of a run as reference RT* aligns all runs to the run with the most identified peptides. *ciRT* (common human peptides), *Biognosys_iRT*, and *Pierce_iRT* align them on the peptides of a kit or common peptides instead, which is needed when the library is built only from fractionated DDA data; ciRT is the safest option for human samples. *User provided RT calibration file* takes a list of your own iRT peptides.
* **IM calibration**: the same for the ion mobility of timsTOF data.
* **Fragment annotation tol (ppm)**: the largest mass error of a fragment peak used in the library.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-emplib-library-builder.png)

The library is written as `library.parquet` in the output folder.

### Quantification settings
FragDIA is selected on the **DIA** sub-tab of the **Quant** tab, with the workflow's settings. They are described in [Quantification with FragDIA](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#quantification-with-fragdia).

### Set the output location and run
On the **Run** tab, set the **Output dir** to a new folder for the results, and click **RUN**.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-run-tab.png)

The analysis takes about 6 minutes with 14 threads: about 3 minutes for the MSFragger-DIA search, 2 minutes for validation, a few seconds for FragSpecLib, and 1 minute for FragDIA. See [Examine the results](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#examine-the-results) for the output files.

## Predicted library: DIA-PredLib
DIA-PredLib needs no search: FragCast predicts a library for every peptide of the FASTA database, and FragDIA searches the DIA runs against it.
To run it, follow the steps of DIA-EmpLib above, choosing **DIA-PredLib** on the Workflow tab instead. The files, their annotation, and the database stay as they are when another workflow is loaded.

**Digestion settings.** The **Run MSFragger** box on the **MSFragger** tab is cleared, which greys out the tab, but its **Protein digestion** settings still define the peptides that FragCast predicts: the enzyme, the missed cleavages, and the peptide length (here, fully tryptic peptides of 7 to 35 residues with up to 1 missed cleavage). To change them, check **Run MSFragger**, change the settings, and clear the box again; the settings are kept.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-predlib-msfragger-digestion.png)

**Modifications.** The *Modifications* box of the MSFragger tab also sets the modified forms of each peptide in the predicted library: the fixed modifications, and every combination of the checked variable modifications, up to *Max variable mods* per peptide and the *Max occurrences* of each. With the workflow's settings, every peptide carries carbamidomethyl C, and the library also holds its forms with oxidized M and with an acetylated protein N-terminus (see [Search and validation settings](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#search-and-validation-settings)). To change them, check **Run MSFragger**, change them, and clear the box again, as for the digestion settings. Each variable modification added multiplies the precursors to predict and search: phosphorylation of S, T, and Y, for example, adds a precursor for every combination of phosphosites of every peptide. For searches with many variable modifications, such as PTM searches, use DIA-EmpLib, whose library holds only the modified peptides that MSFragger identifies.

**Library settings.** The workflow checks only **Predicted Library** on the **Library Builder** tab, with *All FASTA-derived peptides* selected:

* **Custom model**: a fine-tuned model to predict with (a .zip file written by transfer learning). If blank, FragCast's pretrained model is used, or the model fine-tuned in the same run when Transfer Learning is checked.
* **Output format**: parquet or tsv. When FragDIA searches the library, it is always written in parquet.
* **Save library as (optional)**: a file to save the library to, so that later analyses can [search it again](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#searching-an-existing-spectral-library) without predicting it. If blank, as here, the library is saved as `fragpipe-predicted-speclib.parquet` in the output folder.
* **Min/Max precursor charge** and **Min/Max precursor m/z**: the precursors to predict, for each peptide of the digest. Narrowing the m/z range to the range of the isolation windows of your data makes the library smaller and the analysis faster. The tutorial data, for example, hold only the 613 to 650 m/z windows, so a range of 613 to 650 m/z would predict only the precursors the data can contain; this tutorial keeps the default range of 300 to 1,800 m/z, as for complete data.
* **Keep decoys**: also predict the peptides of the decoy proteins, and have FragDIA use them (**Use library decoys** on the Quant tab is then checked automatically). Cleared, as here, FragDIA generates its own decoys.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-predlib-library-builder.png)

The Validation tab is turned off, as there is no search to validate, and FragDIA keeps the settings of DIA-EmpLib. Set a new output folder on the Run tab and click **RUN**.
FragPipe digests the database (the *MSFragger Digest* step), FragCast predicts the library (6.1 million precursors for this database), and FragDIA searches the ten runs. The analysis takes about 21 minutes with 14 threads: about 8 minutes to predict the library and 12 minutes for FragDIA.

### Adding transfer learning
FragCast's pretrained model predicts spectra and retention times well for most tryptic peptides. Fine-tuning it on peptides identified in the data, called transfer learning, adapts the predictions to the instrument, the chromatography, and the modifications of the experiment.
Transfer learning trains on an empirical library, so it needs the MSFragger search of DIA-EmpLib. To add it to DIA-PredLib, after loading the workflow:

1. On the **MSFragger** tab, check **Run MSFragger**.
2. On the **Validation** tab, check **Run validation tools**.
3. On the **Library Builder** tab, check **Empirical Library** and **Transfer Learning**, and keep **Predicted Library** checked.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-predlib-tl-library-builder.png)

FragPipe then searches and validates the data as in DIA-EmpLib, builds the empirical library, fine-tunes FragCast on it, predicts the whole FASTA library with the fine-tuned model, and quantifies the runs with FragDIA. The fine-tuned model is saved as `fragpipe-transfer-learning-model.zip` in the output folder, and also as the file named in **Save model as (optional)**, to be used again for other data from the same instrument and method. With transfer learning, the analysis of the tutorial data takes about 27 minutes with 14 threads: about 5 minutes for the search, validation, and the empirical library, 1 minute for transfer learning, 8 minutes to predict the library, and 12 minutes for FragDIA.
In a large experiment, a few representative runs are enough to fine-tune FragCast: set the data type of the other runs to **DIA-Quant**, so that they are quantified without being searched by MSFragger.
See [Transfer learning](https://fragpipe.nesvilab.org/docs/tutorial_transfer_learning.html) for its settings, how to reuse a fine-tuned model, and how it changed the results of this tutorial.

## Screened predicted library
A screened predicted library combines the search of DIA-EmpLib with the predictions of DIA-PredLib. MSFragger searches the DIA runs, and its results are used twice:
* the peptides identified at 1% FDR form an empirical library, on which FragCast is fine-tuned (transfer learning);
* the candidate peptides of the search, the top 5 for each spectrum, targets and decoys, without FDR filtering, are predicted with the fine-tuned model.

FragDIA then searches the runs against this screened library, with the decoys of the library. Because the library holds only peptides that the search found as candidates, it stays small when a predicted library of the whole database would be too large, as in nonspecific searches for HLA peptides. The **Nonspecific-HLA_DIA** workflow builds one for HLA class I peptides.

To build one for the tutorial data, load **DIA-PredLib** on the Workflow tab, then:

1. On the **MSFragger** tab, check **Run MSFragger**.
2. On the **Validation** tab, check **Run validation tools**.
3. On the **Library Builder** tab, check **Empirical Library** and **Transfer Learning**, keep **Predicted Library** checked, and select *MSFragger-screened peptides* in the Predicted Library card, which also checks **Keep decoys**. **Use library decoys** is then checked on the Quant tab.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-screenedpredlib-library-builder.png)

Set a new output folder on the Run tab and click **RUN**. The analysis of the tutorial data takes about 10 minutes with 14 threads: the search and validation take as long as in DIA-EmpLib, transfer learning about 1 minute, the prediction of the library a few seconds, and FragDIA about 3.5 minutes. The screened library holds 75,754 precursors, targets and decoys, compared with 8,179 in the empirical library.

## Quantification with FragDIA
FragDIA is selected on the **DIA** sub-tab of the **Quant** tab in all DIA workflows. The settings of the workflows suit most experiments:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-quant-fragdia.png)

* **Search**:
  * **Spectral library (optional)**: blank, so FragDIA searches the library built in the same run. See [Searching an existing spectral library](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#searching-an-existing-spectral-library).
  * **Precursor tolerance** and **Fragment tolerance** (10 and 20 ppm), with **Automatic mass tolerance**: FragDIA calibrates the masses and chooses the tolerances from the data, with these two values as the largest tolerances allowed.
  * **Use library decoys**: use the decoys of the library instead of generating them. Checked automatically when the Predicted Library step keeps decoys, as for a screened predicted library.
  * **Two-pass library refinement**: search the runs twice, as described in [Choosing a workflow](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#choosing-a-workflow).
  * **Mods affecting cleavage**: whether a modification can sit on the residue the enzyme cut at. See [Modified peptides and sites](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#modified-peptides-and-sites).
* **Multiplexed DIA**: see [Multiplexed DIA](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#multiplexed-dia). Cleared in all workflows but the MultiplexedDIA ones.
* **Quantification**:
  * **Intensity mode**: the quantity reported: *MS1+MS2 blend* (default), *MS2* (fragment ions), or *MS1* (precursor isotopes).
  * **Use MaxLFQ**: also report MaxLFQ intensities for the peptides, proteins, and genes.
  * **Cross-run normalization**: normalize the quantities across runs. Clear it when differences between whole runs are real, as in a two-proteome spike-in experiment.
* **FDR filters**: the q-value thresholds, run-specific and global (experiment-wide), at the precursor, peptide, and protein levels. For immunopeptidomics, set both protein thresholds to 1.
* **PTM site reporting**: **Target modifications** and **Min localization probability**, for site-level reports of modifications. See [Modified peptides and sites](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#modified-peptides-and-sites).
* **Reports**: **Include decoys in reports** and **Generate MSstats input** also write the decoys to the reports, and write the input of MSstats.

See [FragDIA](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html) for a full description of these settings and of FragDIA's output files.

## Examine the results
FragDIA writes its reports to the `dia-quant-output` folder in the output folder:

| File | Contents |
|---|---|
| combined_protein.tsv, combined_gene.tsv | One row per protein group (or gene), with its intensity and MaxLFQ intensity in each run |
| combined_peptide.tsv | One row per peptide, with its intensity and MaxLFQ intensity in each run |
| combined_precursor.tsv | One row per precursor (peptide and charge), with its retention time and intensity in each run |
| precursor.parquet | Every precursor identified in each run, with its scores and quantities |
| pass_2_library.tsv | The library of the second pass of two-pass library refinement |
| fragdia-report.pdf | Quality plots for each run |
| log.txt | FragDIA's log, with a summary of the numbers of identifications in all runs and in each run |

The run also writes the spectral library (`library.parquet` for an empirical library, `fragpipe-predicted-speclib.parquet` for a predicted one), the search reports (psm.tsv, peptide.tsv, and protein.tsv of the files searched to build the library), and `fragpipe-report.pdf`, a summary of the run.
For the columns of each FragDIA report, see [FragDIA's output files](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html#output-files).

To browse the results, click **Open FragViz** on the **Downstream** tab. FragViz's **DIA Results** tab lists FragDIA's protein groups and precursors, with the MS1 and fragment chromatograms of each precursor in each run and the library spectrum, and its **Analyst** tab compares the protein intensities between the Tumor and NAT samples. See [Viewing results with FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html).

## Modified peptides and sites
FragDIA identifies and quantifies the modified peptides of the library like any other peptide, and with **Target modifications** (a *mod tag*) it localizes the sites of the chosen modifications and writes site-level reports (combined_site.tsv and combined_multi_site.tsv). The DIA-EmpLib_Phospho, DIA-TL-PredLib_Phospho, and DIA-EmpLib_Ubiq workflows set this up for phosphorylation and ubiquitination.

To quantify a modification and its sites:

1. **Search it.** On the MSFragger tab, check the modification in the variable modifications, or add it (see [Search and validation settings](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#search-and-validation-settings)). The phosphorylation workflows check phosphorylation of S, T, and Y (+79.96633, up to 2 per peptide). DIA-EmpLib_Ubiq adds the GG remnant that ubiquitin leaves on K (+114.04293, up to 2 per peptide), and allows 3 missed cleavages, as trypsin does not cut after a modified K. The library holds only the modified peptides that MSFragger identifies (empirical library), or the modified forms that the variable modifications allow (predicted library).
2. **Set the mod tag.** On the **DIA** sub-tab of the Quant tab, enter in **Target modifications** the residues and mass of each modification to report sites for: `STY:79.96633` in DIA-EmpLib_Phospho, `K:114.04293` in DIA-EmpLib_Ubiq, or several, separated by commas. **Choose mods...** writes it for you: check the modifications to report among the variable modifications of the MSFragger tab, and click **OK**.

   <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragdia-mod-tag-editor.png" width="630">

   **Min localization probability** (0.75) is the localization probability at or above which FragDIA counts a site as localized. **Mods affecting cleavage**, in the *Search* group (*Block unless confident (soft)* by default), keeps FragDIA from placing a modification that blocks the enzyme, such as GG on K, on the last residue of a tryptic peptide, unless the evidence for it is near-certain.
3. **Custom modifications** (only for a modification that is not in UniMod): give FragCast the composition and mass of the modification in the **Transfer Learning** card of the Library Builder tab, and fine-tune it on data with that modification. The fine-tuned model keeps the modification. See [Modifications](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html#modifications) on the FragCast page.

The three PTM workflows also run **PTM site localization** (PTMProphet-rs) on the Validation tab. It localizes the sites in the search results, and FragSpecLib records its localization in the empirical library, where transfer learning uses it to leave out poorly localized precursors (**Min site localization probability**, 0.9). FragDIA localizes the sites of its reports itself, from the DIA runs. See [Modification sites](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html#modification-sites) on the FragDIA page for the format of the mod tag and how FragDIA localizes the sites.

## Multiplexed DIA
The **MultiplexedDIA-EmpLib** workflow quantifies DIA runs of samples labeled with light, medium, and heavy SILAC labels (lysine and arginine). MSFragger searches the labels as variable modifications to build an empirical library, and FragDIA, with **Multiplexed DIA** checked, searches the library as it is: it merges the channels' entries of each peptide into one, and searches each run for the light, medium, and heavy forms of every precursor. Each channel is reported as a run of its own (`<file>@L`, `<file>@M`, and `<file>@H`). The **MultiplexedDIA-TL-PredLib** workflow does the same with a library predicted by FragCast, fine-tuned on the data, instead.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-quant-multiplexed-dia.png)

* **Preset** fills the **Light**, **Medium**, and **Heavy** labels with a common set: SILAC 3-plex (K4R6, K8R10) here, SILAC 2-plex, mTRAQ, or dimethyl labels.
* **Channel normalization**: *Per file*, as here, applies one correction to each file, keeping the ratios between its channels as measured, for a dilution series, a spike-in, or protein turnover. *Channel specific* normalizes each channel of each file as a sample of its own, for channels that hold independent samples.
* **Channel q-value**: the q-value threshold for a precursor to be reported in a channel.

The labels of each channel are written as groups separated by `;`, each the labeled sites followed by the **full** mass the label adds there: `K8.014199;R10.008269` puts +8.014199 Da on K and +10.008269 Da on R. SILAC's light channel is written `K0;R0`, which names the labeled residues. `n` is the peptide N-terminus, as in the mTRAQ and dimethyl presets (`nK28.0313` labels the N-terminus and every K). See [Multiplexed DIA](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html#multiplexed-dia) on the FragDIA page for the presets and other details.

The labels are also searched, so that the empirical library holds the peptides identified in each channel: the MSFragger tab of MultiplexedDIA-EmpLib has the medium (K +4.025107, R +6.020129) and heavy (K +8.014199, R +10.008269) labels as variable modifications, up to 3 of each per peptide. MultiplexedDIA-TL-PredLib leaves them unchecked.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-multiplexed-msfragger-modifications.png)

For two channels, choose the *SILAC 2-plex (K8R10)* preset, which leaves the Medium field empty, and clear the medium labels in the variable modifications of MultiplexedDIA-EmpLib. See Frankenfield et al., [Mol Cell Proteomics 24, 100980 (2025)](https://doi.org/10.1016/j.mcpro.2025.100980) for MultiplexedDIA-EmpLib.

### Example: spike-in SILAC (DIA-SiS)
This example uses the main benchmark of DIA-SiS ([PXD052080](https://www.ebi.ac.uk/pride/archive/projects/PXD052080)): mixtures of human and *E. coli* digests in which the *E. coli* proteins differ 1:50 between samples S1 and S3, and the human proteins do not change. Each sample was run with the same heavy (K8R10) reference spiked in, and without it (label-free). The spike-in runs were analyzed with MultiplexedDIA-EmpLib and MultiplexedDIA-TL-PredLib set up for two channels, and the label-free runs with DIA-EmpLib and DIA-PredLib with transfer learning.

![FragPipe + FragDIA on the DIA-SiS benchmark (PXD052080)](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-multiplexed-diasis-example.png)

* **A**: protein groups per run with the spike-in, beside the results of the original paper.
* **B**: S1 against S3. Human proteins beyond the dashed lines (P = 0.01 and a 2-fold change) are false changes: 68 and 66 label-free, 0 and 5 with the spike-in.

**Reference**: Welter AS, Gerwien M, Kerridge R, Alp KM, Mertins P, Selbach M. [Combining Data Independent Acquisition With Spike-In SILAC (DIA-SiS) Improves Proteome Coverage and Quantification](https://doi.org/10.1016/j.mcpro.2024.100839). Mol Cell Proteomics 23:100839 (2024).

###### **NOTE**: These results were produced using FragPipe 25.0 (build 21) with MSFragger 4.5-rc30, diaTracer 3.1.5, MSBooster 1.18.0, FragCast 0.11.1, Philosopher 5.2.0-RC5, FragSpecLib 0.8.1, and FragDIA 0.13.0. Results with other versions may differ slightly.

## Other options

### Searching an existing spectral library
To quantify DIA runs with a library from an earlier analysis, or from another source, load the DIA-EmpLib workflow, then:
1. Clear **Run MSFragger** on the MSFragger tab, **Run validation tools** on the Validation tab, and all three steps on the Library Builder tab.
2. On the Quant tab, enter the library in **Spectral library (optional)**: a .parquet or .tsv library, such as the `library.parquet` or `fragpipe-predicted-speclib.parquet` of an earlier FragPipe run.

A parquet library built by FragPipe records the digestion rule of its MSFragger settings, which FragDIA reads to describe the peptides in its reports; a TSV library, or a library without the rule, is taken as strict trypsin. FragPipe refuses a run that names a library while the steps that build a library are checked, as FragDIA would not use their results.

### Writing the reports again
To change the FDR thresholds, the intensity mode, MaxLFQ, or the MSstats output of a finished FragDIA analysis without searching again, select the same output folder, check **Reuse existing precursor.parquet (skip search and quantification)** on the Quant tab, change the settings of the *Quantification*, *FDR filters*, *PTM site reporting*, and *Reports* groups, clear the steps before FragDIA (MSFragger, validation, and the Library Builder steps) so that they do not run again, and click **RUN**. FragDIA writes the reports again from the `precursor.parquet` of the earlier run. The run-specific precursor threshold can only be made stricter.

### Skyline and MSstats
* **MSstats**: check **Generate MSstats input** on the Quant tab to write `msstats.csv` (and `msstats_ptm.csv` with a mod tag) in the dia-quant-output folder. It takes the conditions and bioreplicates from the experiments and bioreplicates set on the Workflow tab, so every DIA and DIA-Quant file needs an experiment. See [Running MSstats](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html).
* **Skyline**: the **Skyline** tab exports the peptides that MSFragger identified to a Skyline document. It does not read FragDIA's results, so it needs a workflow that searches the data, such as DIA-EmpLib. See [Exporting results to Skyline](https://fragpipe.nesvilab.org/docs/tutorial_skyline.html).

## Expected results
The table below shows the numbers of precursors, peptides, protein groups, and genes that FragDIA reported for the ten runs with each workflow (from the end of `dia-quant-output/log.txt`), and the time each analysis took with 14 threads:

| Workflow | Library precursors | Precursors | Peptides | Protein groups | Genes | Time |
|---|---|---|---|---|---|---|
| DIA-EmpLib | 8,179 | 7,919 | 7,684 | 3,763 | 3,760 | 6 min |
| DIA-PredLib | 6,113,060 | 10,215 | 9,881 | 4,565 | 4,563 | 21 min |
| DIA-PredLib with transfer learning | 6,113,060 | 10,531 | 10,284 | 4,723 | 4,720 | 27 min |
| Screened predicted library | 75,754 (with decoys) | 8,327 | 8,098 | 3,968 | 3,966 | 10 min |

The predicted libraries found the most: DIA-PredLib reported 29% more precursors and 21% more protein groups than DIA-EmpLib, and transfer learning added another 3% of both. The screened predicted library found slightly more than DIA-EmpLib, as its library holds only the candidates of the MSFragger search; it is meant for search spaces too large to predict whole, and for tryptic data of whole proteomes like these, DIA-PredLib is recommended. Most of the time of the DIA-PredLib analyses goes to predicting the 6.1 million precursors of the library and to searching the runs. FragDIA searches only the precursors inside the isolation windows of the runs, 235,751 of them here, so for this two-window subset, narrowing the precursor m/z range of the Predicted Library step to 613-650 m/z would shorten the prediction (see [Predicted library: DIA-PredLib](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#predicted-library-dia-predlib)).

The numbers for each run are listed at the end of log.txt. With DIA-EmpLib, for example, FragDIA identified between 5,682 and 7,320 precursors and between 2,915 and 3,569 protein groups in each run.

###### **NOTE**: Tutorial results were produced using FragPipe 25.0 (build 21) with MSFragger 4.5-rc30, MSBooster 1.18.0, FragCast 0.11.1, Philosopher 5.2.0-RC5, FragSpecLib 0.8.1, and FragDIA 0.13.0. Results with other versions may differ slightly.

## Further reading
A more comprehensive DIA tutorial from the [EMBO Practical Course: Targeted proteomics](https://meetings.embo.org/event/23-targeted-proteomics), written for an earlier version of FragPipe, can be found [here](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/docs/Tutorial-5-DIA-Fragpipe.pdf).

## Key references
Manuscripts describing FragDIA, FragCast, and transfer learning in FragPipe are in preparation. Until they are published, please cite [FragPipe 25.0](https://fragpipe.nesvilab.org/).

Yu F, Teo GC, Kong AT, Fröhlich K, Li GX, Demichev V, Nesvizhskii AI. [Analysis of DIA proteomics data using MSFragger-DIA and FragPipe computational platform](https://doi.org/10.1038/s41467-023-39869-5). Nature Communications 14:4154 (2023).

Li K, Teo GC, Yang KL, Yu F, Nesvizhskii AI. [diaTracer enables spectrum-centric analysis of diaPASEF proteomics data](https://doi.org/10.1038/s41467-024-55448-8). Nature Communications 16:95 (2025).

Yang KL, Yu F, Teo GC, Li K, Demichev V, Ralser M, Nesvizhskii AI. [MSBooster: improving peptide identification rates using deep learning-based features](https://doi.org/10.1038/s41467-023-40129-9). Nature Communications 14:4539 (2023).

Tsou CC, Avtonomov D, Larsen B, Tucholska M, Choi H, Gingras AC, Nesvizhskii AI. [DIA-Umpire: comprehensive computational framework for data-independent acquisition proteomics](https://doi.org/10.1038/nmeth.3255). Nature Methods 12:258-64 (2015).
