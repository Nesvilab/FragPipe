# Label-free quantification with FragPipe

Label-free quantification (LFQ) compares the abundance of proteins between samples using the MS1 intensities of their peptides, without any labeling.
FragPipe identifies the peptides in each run, and then **IonQuant** measures their intensities, transfers identifications between runs with FDR-controlled **match-between-runs (MBR)** to reduce missing values, and computes protein intensities with the MaxLFQ algorithm.
This tutorial walks through a complete LFQ analysis of a small dataset with the **LFQ-MBR** workflow, from loading the data to finding the proteins that differ between two groups of samples.

An LFQ analysis uses the following tools, each set up on its own tab of FragPipe:

| Step | Tool | FragPipe tab |
|---|---|---|
| Search | **MSFragger**: closed database search | MSFragger |
| Validation | **MSBooster** (rescoring), **Percolator**, **ProteinProphet**, and **Philosopher**: 1% FDR at the PSM, ion, peptide, and protein levels | Validation |
| Quantification | **IonQuant**: MS1 intensities, match-between-runs, and MaxLFQ protein intensities | Quant (DDA MS1) |
| Visualization and statistics | **FragViz**: interactive viewer for the results, with differential analysis on its Analyst tab | Downstream |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **Nothing to install or configure.** MSFragger, IonQuant, and Philosopher come with FragPipe, so they no longer have to be downloaded on the Config tab. See [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html).
> * **The Quant tab**: the IonQuant settings are now on the **DDA MS1** sub-tab of the **Quant** tab (previously the *Quant (MS1)* tab). See [Quantification settings](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#quantification-settings).
> * **FragViz** replaces the FragPipe-PDV viewer. It shows the intensities of a protein or peptide across all samples, and its **Analyst** tab performs a statistical analysis similar to that of FragPipe-Analyst (volcano plots, PCA, heatmaps, etc.) without leaving the viewer. See [Visualizing results in FragViz](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#visualizing-results-in-fragviz).
> * **PDF summary**: every run writes `fragpipe-report.pdf`, a summary of the identifications and quality metrics, to the output folder.

## Tutorial dataset
This tutorial uses data from the study [Proteomics separates adult-type diffuse high-grade gliomas in metabolic subgroups independent of 1p/19q codeletion and across IDH mutational status](https://doi.org/10.1016/j.xcrm.2022.100877) (ProteomeXchange identifier [PXD024427](https://proteomecentral.proteomexchange.org/cgi/GetDataset?ID=PXD024427)).
High-grade adult-type diffuse gliomas are malignant brain tumors with poor survival rates. The researchers used MS1-based label-free quantification to characterize 42 formalin-fixed, paraffin-embedded (FFPE) samples from IDH-wild-type (IDHwt) gliomas, IDH-mutant (IDHmut) gliomas, and non-neoplastic controls.

For training purposes, this tutorial uses just 6 samples, 3 IDHmut and 3 IDHwt, analyzed on a Q Exactive HF. The six mzML files can be downloaded from [here](https://www.dropbox.com/scl/fo/i8m5hb3vgonr8n0q8el8h/h?rlkey=oan5otg2ss07x9s3rqhny8hmb&dl=1). The Thermo .raw files of the same runs, available from [PRIDE](https://www.ebi.ac.uk/pride/archive/projects/PXD024427), can be used instead.

## Load the LFQ-MBR workflow and the data
FragPipe 25.0 includes all the tools this tutorial needs, so nothing has to be set up on the Config tab. On the **Workflow** tab:

1. Choose **LFQ-MBR** from the *Select a workflow* list. It is loaded at once, and its description is shown below the list. The workflow sets up a closed search with MSFragger, rescoring with MSBooster and Percolator, protein inference with ProteinProphet, FDR filtering with Philosopher, and label-free quantification with match-between-runs with IonQuant.
2. Add the six mzML files with **Add files**, or drag and drop them onto the file table. Their data type is set to DDA automatically.
3. Assign the experiment and bioreplicate of each file as in the table below. To name the experiments, select the three IDHmut files (sample11, sample12, and sample13), click **Custom** next to *Set experiments*, and enter `IDHmut`; then do the same for the other three files with `IDHwt`. Then type the bioreplicate numbers into the table: double-click a cell to edit it.

| Path | Experiment | Bioreplicate | Data type |
|---|---|---|---|
| 20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample11.mzML | IDHmut | 1 | DDA |
| 20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample12.mzML | IDHmut | 2 | DDA |
| 20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample13.mzML | IDHmut | 3 | DDA |
| 20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample03.mzML | IDHwt | 4 | DDA |
| 20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample06.mzML | IDHwt | 5 | DDA |
| 20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample09.mzML | IDHwt | 6 | DDA |

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-workflow-tab.png)

Each sample gets its own experiment and bioreplicate pair, so FragPipe writes a folder of reports for each sample (IDHmut_1, IDHmut_2, … IDHwt_6), and the combined reports compare the six samples.
The experiment names (IDHmut and IDHwt) are also used as the conditions for the statistical analysis. Bioreplicate numbers are not reused between the two experiments, as needed for [MSstats](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html).
For more on assigning experiments and bioreplicates, see [this section of the FragPipe tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#select-workflow-and-add-spectral-files).

To reuse the file list and its annotation later, click **Save as manifest**; **Load manifest** restores it.

## Fetch a sequence database
On the **Database** tab, click **Download**. Keep the default options: Homo sapiens (UniProt proteome UP000005640), reviewed sequences only, with decoys and common contaminants added, and click **OK**.

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-database-download.png" width="363">

Then choose a folder to save the database in. When the download is finished, the *FASTA file path* points to the new database, a file named after the date and the options, such as `2025-07-08-decoys-reviewed-contam-UP000005640.fas`.

## Search and validation settings
The **MSFragger** tab shows the search settings loaded by the workflow: a closed search with ±20 ppm precursor and 20 ppm fragment mass tolerances (refined by mass calibration and parameter optimization), fully tryptic peptides (*stricttrypsin*) of 7 to 50 residues with up to 2 missed cleavages, methionine oxidation and protein N-terminal acetylation as variable modifications, and carbamidomethylation of cysteine as a fixed modification.
These settings are suitable for most LFQ experiments; to change them, see [Configure MSFragger search](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-msfragger-search).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-msfragger-tab.png)

The **Validation** tab shows the steps that score and filter the search results: rescoring with MSBooster, PSM validation with Percolator, protein inference with ProteinProphet, and filtering to 1% FDR at the PSM, ion, peptide, and protein levels. PTM site localization is not needed for this analysis, so it is turned off.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-validation-tab.png)

## Quantification settings
Label-free quantification is set up on the **DDA MS1** sub-tab of the **Quant** tab. The LFQ-MBR workflow turns on **Run IonQuant**, with these settings:

* **LFQ** with **Add MaxLFQ**: IonQuant reports two protein intensities for each sample: *Intensity*, which sums the intensities of the protein's peptide ions, and *MaxLFQ Intensity*, computed with the MaxLFQ algorithm from the ratios of the ions shared by each pair of samples. MaxLFQ intensities are generally recommended for comparing samples.
* **Match between runs (MBR)**: a peptide ion identified by MS/MS in one run is also quantified in the other runs where it was not identified, by finding its MS1 feature at the expected m/z and retention time. The transfers are FDR-controlled: *MBR ion FDR* 0.01 accepts transfers at 1% FDR.
* **Normalize intensity across runs** corrects for differences in the total amount of sample loaded in each run.
* **Peptide-protein uniqueness**: proteins are quantified from their unique and razor peptides (*unique+razor*).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-quant-ionquant.png)

With the default **MBR top runs** of 10 and **MBR min correlation** of 0, each of the six runs can receive identifications from all the other runs. For experiments where transfers should be restricted, for example between bait and control samples of an affinity purification experiment,
see the notes on the MBR parameters in [LFQ: Label-free Quantification](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#lfq-label-free-quantification) in the FragPipe tutorial.

## Set the output location and run
On the **Run** tab, set the **Output dir** to a new folder for the results (its path must not contain spaces), and click **RUN**. The console shows the progress of each step, and the run queue shows the run with its status.
The analysis takes about 15 minutes using 12 threads. When the run is finished, FragPipe writes a PDF summary of the run (fragpipe-report.pdf) to the output folder, and the run is shown as finished in the run queue.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-run-tab.png)

To view the results in FragViz on another computer or to share them, check **Save FragViz project** (and **Include raw data** to also pack the spectra) before clicking RUN. For more on the Run tab, see [Run FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#run-fragpipe).

## Examine the results

### Output files
The output folder holds a folder for each sample (IDHmut_1 to IDHwt_6), with its psm.tsv, ion.tsv, peptide.tsv, and protein.tsv reports, and the combined reports across all samples:

| File | Contents |
|---|---|
| combined_protein.tsv | One row per protein, with its spectral counts, *Intensity*, and *MaxLFQ Intensity* in each sample |
| combined_peptide.tsv, combined_modified_peptide.tsv, combined_ion.tsv | The intensity of each peptide sequence, modified peptide, and peptide ion in each sample |
| combined_site.tsv | The intensity of each modified site (here, oxidized methionines and carbamidomethylated cysteines) in each sample |
| msstats.csv, msstats_ptm.csv | Ion intensities in the formats of [MSstats and MSstatsPTM](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html) |
| experiment_annotation.tsv | The samples and their conditions, for [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/) |
| fragpipe-report.pdf | A summary of the identifications and quality metrics of the run |

In the ion.tsv and peptide.tsv reports of each sample, the **Match Type** column tells how each ion or peptide was found in that sample: *MS/MS* if it was identified from an MS/MS spectrum, and *MBR* if it was transferred from another run by match-between-runs (its *Spectral Count* is then 0).
In ion.tsv, *MBC* (match-between-charges) marks an ion that was not identified itself, but was quantified because the same peptide was identified at another charge state in the same run.
A guide to all output files, with descriptions of each column, can be found [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).

### Visualizing results in FragViz
**FragViz** is an interactive viewer for FragPipe results that replaces the FragPipe-PDV viewer of earlier versions. To open the results of the current run, click **Open FragViz** on the **Downstream** tab
(this opens the output folder set on the Run tab), or click the FragViz logo of the finished run in the run queue on the Run tab. To view results from an earlier analysis, use **File ▸ Open Result Folder…** in FragViz.
For an overview of FragViz, see [Viewing results with FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html), and for a complete guide, **Help ▸ Tutorial & guide** in FragViz.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-downstream-tab.png)

The **Summary** tab gives an overview of the run: the numbers of proteins, peptides, and PSMs (summed over the six samples), the experiment design, the raw files, the tool versions, and the search settings. Further down, charts show the identifications in each run, the precursor and fragment mass errors, and the time each step took.
FragViz names each sample by a shortened form of its file name (sample11 for the run of IDHmut_1, and so on). The short names can be edited in the **Experiment design** table.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/lfq-fragviz-summary.png)

The **Results** tab (named *Results (DDA)* for this search) lists the proteins, modified sites, peptides, and PSMs of the sample chosen in the list above the Proteins table (or of all samples). Selecting a protein shows its sequence coverage, its sites, and its peptides; selecting a peptide shows its PSMs, the MS1 chromatogram (XIC) of its isotopes, and the annotated MS/MS spectrum.
In the example below, galectin-3 (LGALS3) was found by typing its name in the search box of the Proteins table of sample03 (IDHwt_4), and its peptide IQVLVEPDHFK was selected.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/lfq-fragviz-results.png)

To compare a protein between the samples, click **samples** above the Proteins table. With **combined_protein.tsv** as the *source* and **MaxLFQ Intensity** as the *value*, the chart shows that galectin-3 is more than 10 times as abundant in the IDHwt samples as in the IDHmut samples.
Shift- or ctrl-click other proteins in the table to add them to the chart. Similarly, **samples** in the MS1 XIC panel shows the chromatogram of the selected ion in every sample, marking the samples where it was identified by MS/MS, which helps to check the intensities found by match-between-runs.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/lfq-fragviz-samples.png)

### Differential analysis
The **Analyst** tab of FragViz finds the proteins whose abundance differs between conditions, with a statistical analysis similar to that of [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/):

1. Go to the **Analyst** tab. In the **Setup** card, the *Source* is **Report file** and the *Report* is **LFQ · Protein — combined_protein.tsv**. Set *Quantity* to **MaxLFQ**.
2. Set *Min % valid (in a condition)* to **100**, so that only proteins quantified in all three samples of at least one condition are tested. Missing values of the tested proteins are imputed (*Perseus-type* imputation by default).
3. The **Samples and conditions** card, next to Setup, assigns each sample to its condition, taken from the experiment names (IDHmut or IDHwt). If the conditions are empty, click **Auto-group**.
4. Click **Run analysis**, below the two cards.

The **Volcano** view shows the fold change (log2 FC) and adjusted p-value of each protein between the IDHmut and IDHwt samples, with the significant proteins (adjusted p ≤ 0.05 and |log2 FC| ≥ 1 by default) colored: here, 1530 of the 5353 proteins tested, 755 more abundant in the IDHmut samples and 775 in the IDHwt samples.
Click a protein in the **Features** table (sorted here by adjusted p-value) or in the plot to highlight it, as for galectin-3 below. The **Feature**, **PCA / MDS**, **Correlation**, **Heatmap**, **QC**, and **Pathways** views show the selected proteins and the samples in other ways, and **Export…** saves the result tables and figures.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/lfq-fragviz-analyst.png)

The same analysis can also be run in [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/) in a web browser: click **Open FragPipe-Analyst** on the Downstream tab, choose the "LFQ" mode, and upload the combined_protein.tsv and experiment_annotation.tsv files from the output folder.
For other statistical tools, see the tutorials for [MSstats](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html) and [Perseus](https://fragpipe.nesvilab.org/docs/tutorial_perseus.html).

## Expected results
The table below shows the numbers of PSMs, peptides, and proteins reported for each sample (in psm.tsv, peptide.tsv, and protein.tsv of its folder). Peptides that were quantified by match-between-runs, but not identified by MS/MS in that sample, are counted separately:

| Sample | PSMs | Peptides (MS/MS) | Peptides (MBR) | Proteins |
|---|---|---|---|---|
| IDHmut_1 | 69,924 | 42,065 | 6,194 | 5,799 |
| IDHmut_2 | 73,712 | 46,214 | 5,021 | 6,160 |
| IDHmut_3 | 67,962 | 41,785 | 1,412 | 5,669 |
| IDHwt_4 | 70,891 | 46,208 | 2,708 | 6,500 |
| IDHwt_5 | 72,232 | 45,059 | 4,003 | 6,529 |
| IDHwt_6 | 68,722 | 42,665 | 2,363 | 6,095 |

combined_protein.tsv lists 8189 proteins, of which 6667 have a MaxLFQ intensity in at least one sample and 3722 in all six samples.
The differential analysis described above found 1530 significant proteins among the 5353 tested. Proteins of the immune system and the extracellular matrix, such as galectin-3 (LGALS3), fibronectin (FN1), and S100A8/S100A9, are among the most significant proteins that are more abundant in the IDHwt samples.

###### **NOTE**: Tutorial results were produced using FragPipe 25.0 (build 21) with MSFragger 4.5-rc30, MSBooster 1.18.0, Percolator 3.07.1, Philosopher 5.2.0-RC5, IonQuant 1.17.3, and FragViz 0.6.8. Results with other versions may differ slightly.

## Further reading
A more comprehensive LFQ tutorial from the US HUPO 2023 short course, written for an earlier version of FragPipe, can be found [here](https://docs.google.com/document/d/1Y3irUF1cPImOWdjvcQo1wZ5Pdqd4jg8bo_PSDOG173k/edit?usp=sharing).

## Key references
Yu, F., Haynes, S. E., Teo, G. C., Avtonomov, D. M., Polasky, D. A., & Nesvizhskii, A. I. (2020). [Fast quantitative analysis of timsTOF PASEF data with MSFragger and IonQuant](https://doi.org/10.1074/mcp.TIR120.002048). Molecular & Cellular Proteomics, 19(9), 1575-1585.

Yu, F., Haynes, S. E., & Nesvizhskii, A. I. (2021). [IonQuant enables accurate and sensitive label-free quantification with FDR-controlled match-between-runs](https://doi.org/10.1016/j.mcpro.2021.100077). Molecular & Cellular Proteomics, 20, 100077.

Hsiao, Y., Zhang, H., Li, G. X., Deng, Y., Yu, F., Valipour Kahrood, H., Steele, J. R., Schittenhelm, R. B., & Nesvizhskii, A. I. (2024). [Analysis and visualization of quantitative proteomics data using FragPipe-Analyst](https://doi.org/10.1021/acs.jproteome.4c00294). Journal of Proteome Research.
