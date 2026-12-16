# De novo sequencing with FragNovo

**De novo sequencing** reads the sequence of a peptide from its MS/MS spectrum alone, without a protein database. FragPipe does it with **FragNovo**, a deep-learning de novo sequencing engine that comes with FragPipe for Windows and Linux. FragNovo runs on your own computer's CPU: no GPU or internet connection is needed.

FragNovo runs after the database search, on the same spectra, and adds to its results:
* **A second opinion on each PSM**: the peptide FragNovo reads from the spectrum, and whether it agrees with the peptide of the database search.
* **Peptides the database search did not find**: spectra without a PSM get FragNovo's best peptide, added to psm.tsv as new rows.
* **An extended protein database**: a copy of the database with FragNovo's new peptides added, for a follow-up search.

This page shows how to set up de novo sequencing, explains its settings, and describes its results. For the rest of an analysis, see the [FragPipe tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **FragNovo runs on your computer by default** (**Run on**: *Local (CPU)*), and LoRA fine-tuning and prediction with LoRA weights now run there too.
> * **Merge de novo results into psm.tsv**, on by default, adds FragNovo's peptide and scores to each PSM, and the spectra without a PSM as new rows. See [Results](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#results).
> * **The models have new names.** A workflow saved with an earlier model name, such as *DDA_Orbitrap*, loads with the **DDA** model: check the **Model** after loading it, and save the workflow again.
> * **New defaults**: a **Precursor mass tolerance** of 20 ppm (was 50 ppm) and a **Score threshold** of 0.90 (was 0.8). FragNovo now takes the peptide length range and the fragment mass tolerance from the MSFragger tab.

## FragNovo in FragPipe
FragNovo is installed in `tools/engines/fragnovo` of the FragPipe folder, with its models. The **Engines** card of the **Config** tab shows its version; nothing has to be set up.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-config-engines.png)

In an analysis, FragNovo runs once the database search has been validated and filtered:

<ol class="flow">
  <li class="is-input"><span class="flow-kicker">Input</span><span class="flow-tool">DDA runs</span><span class="flow-desc">mzML, Thermo .raw, or Bruker .d</span></li>
  <li><span class="flow-kicker">Search</span><span class="flow-tool">MSFragger</span><span class="flow-desc">Then validation and FDR filtering: psm.tsv</span></li>
  <li class="optional"><span class="flow-kicker">Optional</span><span class="flow-tool">LoRA fine-tuning</span><span class="flow-desc">On the PSMs of one run</span></li>
  <li><span class="flow-kicker">De novo</span><span class="flow-tool">FragNovo</span><span class="flow-desc">Candidate peptides for each spectrum</span></li>
  <li><span class="flow-kicker">Merge</span><span class="flow-tool">psm.tsv</span><span class="flow-desc">FragNovo columns and new rows</span></li>
  <li class="is-output"><span class="flow-kicker">Output</span><span class="flow-tool">Generated FASTA</span><span class="flow-desc">The database plus the new peptides</span></li>
</ol>

When the results are merged into psm.tsv, the tools that read psm.tsv later in the analysis, such as IonQuant, TMT-Integrator, and PTM-Shepherd, run after the merge and read the merged psm.tsv.

## Requirements
* **DDA data.** FragNovo sequences the spectral files whose data type is **DDA** on the Workflow tab. Files of other data types in the same analysis are processed as usual, without de novo sequencing.
* **DIA data** are sequenced from their pseudo-MS/MS spectra, in an analysis of their own. An analysis that searches diaPASEF data writes these spectra with diaTracer to `<run>_diatracer.mzML`, next to each .d folder, and one that uses DIA-Umpire (on the **DIA Pseudo MS2** tab) writes them to mzML files ending in `_Q1`, `_Q2`, and `_Q3` in its output folder. Add these mzML files to a new analysis, with the data type **DDA**, and choose a DIA or diaPASEF **Model**.
* **mzML, Thermo .raw, or Bruker .d files.** FragNovo reads mzML files directly. For .raw and .d files, it reads the uncalibrated mzML file that MSFragger writes beside each of them during the search, so keep MSFragger on. Convert files of other formats to mzML (see [Convert spectral files with MSConvert](https://fragpipe.nesvilab.org/docs/tutorial_convert.html)).
* **A validated database search**, for merging the results into psm.tsv and for LoRA fine-tuning, which read the psm.tsv files of the same analysis: keep MSFragger and **FDR filter and report** (Validation tab) on.
* **MSBooster or an RT calibration file**, for **Use RT** (see [Sequencing](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#sequencing)).

## Set up de novo sequencing
1. On the **Workflow** tab, load a workflow for your data, and add the spectral files with the data type **DDA** (see [Select workflow and add spectral files](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#select-workflow-and-add-spectral-files)). De novo sequencing can be added to any workflow that searches DDA data.
2. On the **Database** tab, set the protein database, as for any search.
3. On the **De Novo** tab, check **De novo sequencing (FragNovo)**.
4. Check the **Model**, and review the other settings, described below. Loading a workflow sets them: the Nonspecific workflows, such as Nonspecific-HLA, choose a Nonspecific model, and the others choose **DDA**.
5. Run the analysis from the **Run** tab, as usual.

<figure class="hotspots" data-size="1280x497">
  <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/denovo-tab.png" alt="The De Novo tab of FragPipe, with de novo sequencing turned on and its default settings" width="1280" height="497">
  <ol class="hs-legend">
    <li data-box="37,91,225,24" data-marker="16,103"><strong>Turn on de novo sequencing</strong><span class="hs-text">Adds FragNovo to the analysis</span></li>
    <li data-box="37,122,278,20" data-marker="350,132"><strong>Run on</strong><span class="hs-text">Local (CPU): on this computer</span></li>
    <li data-box="37,254,347,54" data-marker="420,281"><strong>Precursor mass match</strong><span class="hs-text">Tolerance and isotope errors</span></li>
    <li data-box="37,344,252,24" data-marker="16,356"><strong>Score threshold</strong><span class="hs-text">For new psm.tsv rows and FASTA peptides</span></li>
    <li data-box="37,374,208,20" data-marker="282,384"><strong>Merge into psm.tsv</strong><span class="hs-text">FragNovo columns, and new rows</span></li>
    <li data-box="37,410,595,48" data-marker="16,434"><strong>Use RT</strong><span class="hs-text">Needs MSBooster or a calibration file</span></li>
    <li data-box="648,254,197,24" data-marker="880,266"><strong>Model</strong><span class="hs-text">Choose the one for your data</span></li>
    <li data-box="648,284,595,128" data-marker="610,348"><strong>Built-in model or fine-tuning</strong><span class="hs-text">Or LoRA weights of an earlier analysis</span></li>
  </ol>
</figure>

## Settings

### Run on
* **Local (CPU)**, the default, runs FragNovo on this computer, with the number of threads set by **Parallelism** on the Workflow tab. No internet connection or credential is needed.
* **Remote server** runs fine-tuning and prediction on a FragNovo server, with a **Credential file** that holds the server's address and API key. This option is currently available to selected collaborators only. **Prediction timeout per file (sec)** limits how long the server may work on each spectral file; increase it for large files.

### Model
Choose the model that matches your peptides and your instrument:

| Model | Peptides | Instrument and acquisition |
|---|---|---|
| **DDA** | Tryptic | Orbitrap, DDA |
| **DIA** | Tryptic | Orbitrap, DIA |
| **diaPASEF** | Tryptic | timsTOF, diaPASEF |
| **Nonspecific_DDA** | Nonspecific (HLA class I) | Orbitrap, DDA |
| **Nonspecific_ddaPASEF** | Nonspecific (HLA class I) | timsTOF, ddaPASEF |
| **Nonspecific_diaPASEF** | Nonspecific (HLA class I) | timsTOF, diaPASEF |

Whatever the MSFragger tab searches for, each model predicts the amino acids, with cysteine only in the forms below, and these modifications:

| Modification | Written as | Models |
|---|---|---|
| Carbamidomethylation of C | `C[57.0215]` | All |
| Oxidation of M | `M[15.9949]` | All |
| Deamidation of N and Q | `N[0.9840]`, `Q[0.9840]` | All |
| N-terminal acetylation | `n[42.0106]` | All |
| N-terminal carbamylation | `n[43.0058]` | All |
| N-terminal loss of ammonia | `n[-17.0265]` | All |
| N-terminal carbamylation and loss of ammonia | `n[25.9803]` | All |
| Unmodified C | `C` | Nonspecific models |
| Cysteinylation of C | `C[119.0041]` | Nonspecific models |
| Pyro-glu from E | `E[-18.0106]` | Nonspecific models |
| Pyro-glu from Q | `Q[-17.0265]` | Nonspecific_ddaPASEF, Nonspecific_diaPASEF |

**Note:** The tryptic models know cysteine only as carbamidomethylated. For samples whose cysteines are not alkylated, use a Nonspecific model, or add unmodified cysteine by LoRA fine-tuning. The built-in models cannot predict peptides with other modifications, such as phosphorylation or TMT labels: add these by LoRA fine-tuning (see [Additional modifications](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#additional-modifications)).

### Built-in model or LoRA fine-tuning
FragNovo predicts with the model as it is, or first fine-tunes it on your own data. **LoRA fine-tuning** trains the model further on the PSMs of the database search, so that it learns the instrument, the fragmentation, and the modifications of your data. It saves what it learned as LoRA weights, which later analyses can use again.

| Option | What FragNovo does |
|---|---|
| **Built-in model** (default) | Predicts with the selected model as it is |
| **LoRA fine-tuning and prediction** | Fine-tunes the model on the PSMs of this analysis, then predicts with the fine-tuned model |
| **Use existing LoRA weights** | Predicts with the LoRA weights of an earlier fine-tuning |
| **Run LoRA fine-tuning only, no prediction** | Fine-tunes the model and saves its LoRA weights, without predicting |

Fine-tuning helps most when your data differ from those the model was trained on, or carry modifications the model does not know. It makes the analysis take longer.

<div class="tabs" markdown="1">
<div class="tab-panel" data-label="Fine-tune on this analysis" markdown="1">
![LoRA fine-tuning, with phosphorylation of S, T, and Y added](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/denovo-prediction-fine-tuning.png)

1. Choose the **Model** closest to your data, and select **LoRA fine-tuning and prediction**.
2. In **Additional modifications**, add the modifications of your search that the model does not know (see [below](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#additional-modifications)).

FragNovo fine-tunes the model on the PSMs of one run, the DDA run with the most PSMs in psm.tsv, then predicts every DDA run with the fine-tuned model. It saves the LoRA weights as `lora_weights.tar` in the `FragNovo` folder of the output folder.

**Run LoRA fine-tuning only, no prediction** fine-tunes the same way but predicts nothing, for example to prepare LoRA weights for later analyses of data from the same instrument and method.
</div>
<div class="tab-panel" data-label="Use LoRA weights again" markdown="1">
![Prediction with the LoRA weights of an earlier analysis](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/denovo-prediction-lora-weights.png)

1. Set the **Model** to the one the weights were fine-tuned from: FragNovo refuses weights fine-tuned from another model.
2. Select **Use existing LoRA weights**, and choose the `lora_weights.tar` of the earlier analysis, in its `FragNovo` folder, as the **LoRA weights file**.

The weights include the modifications they were fine-tuned with, so **Additional modifications** is not needed.
</div>
</div>

### Additional modifications
With the two fine-tuning options, **Additional modifications** adds modifications that the model does not know (see the [list above](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#model)), so that fine-tuning learns them from the PSMs of your search. Write each as the residue, its mass shift in brackets with four decimals, a colon, and the mass of the modified residue (the residue mass plus the shift), and separate them with semicolons. For phosphorylation of S, T, and Y:

```
S[79.9663]:166.998358; T[79.9663]:181.014000; Y[79.9663]:243.029659
```

Unmodified cysteine, for a tryptic model, is `C:103.009185`. For a modification of the peptide N-terminus, write `n` in place of the residue, and the mass shift alone after the colon. Add only modifications the model does not know.

### Sequencing
* **Precursor mass tolerance (ppm)** (20 by default) and **Isotope error range** (0 to 1 by default): FragNovo keeps only candidate peptides whose mass matches the precursor within the tolerance, allowing for the isotope errors of the range. An isotope error of 1 means the instrument picked the second isotope peak of the precursor in place of its monoisotopic peak.
* **Score threshold** (0.90 by default, from 0 to 1): the lowest FragNovo Score of a spectrum without a PSM to be added to psm.tsv as a new row, and of a peptide to be added to the generated FASTA file. It does not filter the FragNovo columns of the PSMs, which hold the best candidate of their spectrum whatever its score, nor the results in the `FragNovo` folder, which hold every candidate. Raise it for fewer, more reliable new peptides, and lower it for more.
* **Merge de novo results into psm.tsv** (on by default) adds FragNovo's results to the psm.tsv of each experiment (see [Results](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#results)). It needs prediction, so not **Run LoRA fine-tuning only**, and **FDR filter and report** on the Validation tab; it is greyed out otherwise.
* **Use RT** (on by default) gives the model the retention time of each spectrum, calibrated by MSBooster. It needs an RT calibration file: the one MSBooster (**Rescoring (MSBooster)** on the Validation tab) writes during the same analysis, or the file selected as **RT calibration file (optional)**, such as a `_RTcalibration.txt` file that MSBooster wrote for the same data in an earlier analysis. With MSBooster off and no file selected, the run stops before it starts: turn on MSBooster, select a file, or uncheck **Use RT**.

### Settings from other tabs
* **Peptide length** (MSFragger tab, *Protein digestion*): FragNovo writes no candidate shorter or longer than this range.
* **Fragment mass tolerance** (MSFragger tab, *Peak matching*): the tolerance of FragNovo BCS (see [FragNovo columns in psm.tsv](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#fragnovo-columns-in-psmtsv)).
* **The protein database and its decoy prefix** (Database tab), and the digestion rules (MSFragger tab): used to find the proteins of the new psm.tsv rows, and to write the generated FASTA file.
* **Parallelism** (Workflow tab): the number of threads FragNovo uses on this computer.

## Results

### The FragNovo folder
FragNovo writes its files to the `FragNovo` folder of the output folder:
* `<run>.denovo.tsv`, for each DDA run: the candidate peptides of each spectrum, up to five, ranked, with their scores, whatever these are.
* `lora_weights.tar`, when the analysis fine-tunes: the LoRA weights, for **Use existing LoRA weights** in later analyses.
* `<database name>_fragnovo.fasta`, when FragNovo predicts and the analysis has a protein database: the generated FASTA file (see [Searching the new peptides](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#searching-the-new-peptides)).

### FragNovo columns in psm.tsv
With **Merge de novo results into psm.tsv**, FragNovo rewrites the [psm.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#psmtsv) of each experiment, adding five columns before the Protein column:

| Column | Contents |
|---|---|
| FragNovo Peptide | FragNovo's peptide for the spectrum. Modifications are mass shifts in brackets after their residue, such as `M[15.9949]`, and `n[…]` before the peptide for the N-terminus |
| FragNovo Score | FragNovo's score of the peptide, from 0 to 1 |
| FragNovo BCS | Backbone cleavage score of FragNovo's peptide: computed with b and y ions on the raw spectrum, at the fragment mass tolerance of the MSFragger tab, so not directly comparable to the BCS column, which MSFragger computes on its processed spectrum |
| FragNovo AA Scores | FragNovo's score of each residue of the peptide, from the N- to the C-terminus |
| DB vs FragNovo | How FragNovo's peptide compares with the peptide of the database search |

Each PSM gets the best of its spectrum's candidates, whatever their scores: the first in the order of the table below, then the one with the highest score. *DB vs FragNovo* is one of:

| DB vs FragNovo | FragNovo's peptide |
|---|---|
| `agree` | Is the PSM's peptide, with the same modifications. I and L count as the same, and D and E as deamidated N and Q |
| `agree_different_scan` | Is not the PSM's peptide, but is the peptide of another PSM of the same run |
| `ptm_differ` | Has the residues of the PSM's peptide, with other modifications |
| `isobaric` | Replaces residues of the PSM's peptide with others of the same mass, such as GG for N or AG for Q |
| `aa_shuffle` | Has the residues and modifications of the PSM's peptide, in another order |
| `differ` | Is another peptide |
| `db_only` | None: FragNovo has no candidate for the spectrum |
| `denovo_only` | Is the peptide of a new row (see below) that no PSM of its run has |

The FragNovo columns are empty for the PSMs of runs that FragNovo did not sequence, such as runs of another data type.

### New rows in psm.tsv
A spectrum without a PSM in psm.tsv is added as a new row when its best candidate scores at least the **Score threshold**. In these rows:
* The peptide columns hold FragNovo's peptide, and *DB vs FragNovo* is `denovo_only`, or `agree_different_scan` when a PSM of the same run has the same peptide.
* The scores of the database search are placeholders: Probability and Hyperscore are 0. To find the new rows, filter psm.tsv on a Probability of 0.
* The protein columns are those of a PSM with the same peptide, or else those of a database protein, decoys included, that contains the peptide where the digestion rules of the MSFragger tab allow it. A peptide that no protein contains is assigned to the protein `FragNovo`.

**Warning:** The new rows are not FDR-controlled, and the tools that run after FragNovo and read psm.tsv, such as IonQuant, TMT-Integrator, and PTM-Shepherd, read them with the other rows. To keep them out of these tools' reports, uncheck **Merge de novo results into psm.tsv**.

### Searching the new peptides
FragPipe does not search the generated FASTA file in the same analysis. The file is a copy of the protein database, decoys included, with each new peptide added as a protein of its own, `sp|fragnovo<n>|FRAGNOVO_<n>`, and its decoy. The new peptides are those that no protein of the database contains (I and L counted as the same), and that score at least the **Score threshold**:
* With the merge into psm.tsv: the FragNovo peptides of the psm.tsv rows whose *DB vs FragNovo* is `differ` or `denovo_only`.
* Without it: the best candidate of each spectrum.

The proteins of the database are marked `PE=1` in their headers, and the new peptides `PE=2`. To search the new peptides, load the generated FASTA file on the **Database** tab of a new analysis, and use group FDR by protein evidence, so that the new peptides are filtered to the FDR on their own: see [Group FDR](https://fragpipe.nesvilab.org/docs/tutorial_group_fdr.html#group-by-enzymatic-termini-or-protein-evidence). For HLA peptides, the [Nonspecific-HLA-customDB-groupFDR](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#nonspecific-hla-customdb-groupfdr) workflow is set up this way.
