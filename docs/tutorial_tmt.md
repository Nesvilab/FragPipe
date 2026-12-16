# TMT quantification with FragPipe

In isobaric labeling experiments, the peptides of each sample are labeled with a different tandem mass tag (TMT) reagent, and the labeled samples are combined into one multiplexed sample (a *plex*) that is analyzed by LC-MS. The samples are then quantified from the reporter ions that the tags release in the MS/MS (or MS3) spectra.
FragPipe identifies the peptides with MSFragger, **IonQuant** extracts the reporter ion intensities, and **TMT-Integrator** filters, normalizes, and summarizes them into quantification reports at the gene, protein, peptide, and modification site levels.
This tutorial walks through the analysis of a single TMT 10-plex with the **TMT10** workflow. For experiments with several plexes and a pooled reference sample, and for phosphosite reports, see [Multiple TMT plexes with a pooled reference sample](https://fragpipe.nesvilab.org/docs/tutorial_tmt-2plexes.html). iTRAQ data are analyzed the same way, with the iTRAQ4 workflows.

A TMT analysis uses the following tools, each set up on its own tab of FragPipe:

| Step | Tool | FragPipe tab |
|---|---|---|
| Search | **MSFragger**: closed database search, with the TMT labels as modifications | MSFragger |
| Validation | **MSBooster** (rescoring), **Percolator**, **ProteinProphet**, and **Philosopher**: 1% FDR at the PSM, ion, peptide, and protein levels | Validation |
| Quantification | **IonQuant**: reporter ion intensities. **TMT-Integrator**: filtering, normalization, and quantification reports | Quant (DDA Isobaric) |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **Nothing to install or configure.** MSFragger, IonQuant, and Philosopher come with FragPipe, so they no longer have to be downloaded on the Config tab. See [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html).
> * **The Quant tab**: the TMT-Integrator settings are now on the **DDA Isobaric** sub-tab of the **Quant** tab (previously the *Quant (Isobaric)* tab). See [Quantification settings](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#quantification-settings).
> * **Choose mods...**: the modifications for site-level reports are picked from a list of the variable modifications of the search, which writes the *Mod tag* for you. See [Quantifying modification sites](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#quantifying-modification-sites).
> * **PTMProphet-rs** replaces PTMProphet for site localization. It takes the modifications to localize from the MSFragger tab, so they no longer have to be typed on the Validation tab.
> * **Hyperplexing**: TMT-Integrator can quantify experiments that combine TMT with SILAC labeling, set up in the *Hyperplexing* section of the DDA Isobaric sub-tab.
> * **PDF summary**: every run writes `fragpipe-report.pdf`, a summary of the identifications and quality metrics, to the output folder.

## Tutorial dataset
This tutorial uses one LC-MS run from the study [Evaluation of NCI-7 Cell Line Panel as a Reference Material for Clinical Proteomics](https://doi.org/10.1021/acs.jproteome.8b00165) (ProteomeXchange identifier [PXD008952](https://proteomecentral.proteomexchange.org/cgi/GetDataset?ID=PXD008952)).
The sample is a TMT 10-plex of NCI-7, a mixture of seven human cancer cell lines, that was fractionated by high-pH reversed-phase chromatography before each fraction was analyzed on an Orbitrap Fusion Lumos.

Download the first fraction of the global proteome, `01_CPTAC_TMTS1-NCI7_Z_JHUZ_20170502_LUMOS.raw` (740 MB), from [PRIDE](https://www.ebi.ac.uk/pride/archive/projects/PXD008952), and place it in a new folder named `TMT_tutorial`. FragPipe reads Thermo .raw files directly, so the file does not need to be converted.
(The files of the same study with `_P_` in their names are from the phosphopeptide-enriched samples.)

## Load the TMT10 workflow and the data
FragPipe 25.0 includes all the tools this tutorial needs, so nothing has to be set up on the Config tab. On the **Workflow** tab:

1. Choose **TMT10** from the *Select a workflow* list. It is loaded at once, and its description is shown below the list. The workflow sets up a closed search with MSFragger with the TMT 10-plex labels, rescoring with MSBooster and Percolator, protein inference with ProteinProphet, FDR filtering with Philosopher, and quantification with IonQuant and TMT-Integrator.
2. Add `01_CPTAC_TMTS1-NCI7_Z_JHUZ_20170502_LUMOS.raw` with **Add files**, or drag and drop it onto the file table. Its data type is set to DDA automatically.
3. Leave the *Experiment* and *Bioreplicate* columns empty: this experiment has a single plex.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt-workflow-tab.png)

When an experiment has more than one plex, each plex needs its own folder, holding all the LC-MS files of that plex (its fractions) and its annotation file (see [Sample and channel annotation](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#sample-and-channel-annotation)).
For example, an experiment of three TMT 10-plexes (A, B, and C), each with 12 high-pH fractions, needs three folders (`A`, `B`, and `C`) with 12 LC-MS files and one annotation file in each. Then click **By parent directory** next to *Set experiments* to name the experiment of each file after its folder, as shown in the [multiple plexes tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt-2plexes.html).

Workflows are available for other labels and acquisition methods, such as **TMT16** (TMTpro 16-plex), **TMT18-Astral**, **TMT35**, **TMT35-Astral-HR** (TMTpro 35-plex in the TMT HR mode of the Orbitrap Astral Zoom), **TMT10-MS3** (reporter ions in SPS-MS3 spectra), and **iTRAQ4**, and for modified peptides, such as **TMT10-phospho**. See the [list of built-in workflows](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#isobaric-label-based-quantification-tmt-itraq).

## Fetch a sequence database
On the **Database** tab, click **Download**. Keep the default options: Homo sapiens (UniProt proteome UP000005640), reviewed sequences only, with decoys and common contaminants added, and click **OK**.

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-database-download.png" width="363">

Then choose a folder to save the database in, such as the `TMT_tutorial` folder. When the download is finished, the *FASTA file path* points to the new database, a file named after the date and the options, such as `2025-07-08-decoys-reviewed-contam-UP000005640.fas`.

## Search and validation settings
The **MSFragger** tab shows the search settings loaded by the workflow: a closed search with ±20 ppm precursor and 20 ppm fragment mass tolerances (refined by mass calibration and parameter optimization), and fully tryptic peptides (*stricttrypsin*) of 7 to 50 residues with up to 2 missed cleavages.
The TMT label (+229.1629 for TMT 10-plex) is a fixed modification of lysine, and a variable modification of the peptide N-terminus, so that peptides from protein N-termini can carry an acetyl group instead. TMT on serine is also a variable modification, for "overlabeled" peptides.
Methionine oxidation and protein N-terminal acetylation are the other variable modifications, and carbamidomethylation of cysteine is a fixed modification.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt-msfragger-modifications.png)

For other experiments, check that the label masses match your reagents: +229.1629 for TMT 6-, 10-, and 11-plex, and +304.2071 for TMTpro (16- and 18-plex). The workflows set the right mass for their label type.
To change other search settings, see [Configure MSFragger search](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-msfragger-search).

The **Validation** tab shows the steps that score and filter the search results: rescoring with MSBooster, PSM validation with Percolator, protein inference with ProteinProphet, and filtering to 1% FDR at the PSM, ion, peptide, and protein levels. PTM site localization is not needed for this analysis, so it is turned off; it is used to quantify modification sites, as described in [Quantifying modification sites](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#quantifying-modification-sites).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt-validation-tab.png)

## Quantification settings
Isobaric quantification is set up on the **DDA Isobaric** sub-tab of the **Quant** tab. The TMT10 workflow turns on **Run TMT-Integrator**, with **IonQuant** as the *Intensity extraction tool*: IonQuant reads the reporter ion intensities of each PSM from its MS/MS spectrum, and the intensity and purity of its precursor from the MS1 scans. TMT-Integrator then uses them to compute the quantification reports.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt-quant-tab.png)

### Sample and channel annotation
TMT-Integrator needs to know which sample was labeled with each TMT reagent (each *channel*). This is given by an annotation file for each plex: a text file, with a name ending in `annotation.txt`, with one line per channel holding the channel and the name of its sample, separated by a space or a tab:

```
126 sample-01
127N sample-02
127C sample-03
128N sample-04
128C sample-05
129N sample-06
129C sample-07
130N sample-08
130C sample-09
131N sample-10
```

The *Sample/channel annotation* table lists each plex (each experiment set on the Workflow tab; here there is one row, with no experiment name) and the path of its annotation file.
If the folder of a plex's LC-MS files already holds an annotation file when the files are added, FragPipe fills in its path. Click **Browse** to choose another annotation file, or create one in FragPipe:

1. Click **Edit/Create** in the row of the plex.
2. In the dialog, check that **TMT-10** is selected next to *Load annotation stubs for*, and click **Load into table**. The table lists the ten TMT-10 channels.
3. Double-click a sample name to edit it. The sample names become the column names of the reports, so give each channel a unique name. Here, the channels are named `sample-01` to `sample-10`.
4. Click **Save**, and save the file in the `TMT_tutorial` folder, with a name such as `TMT_tutorial`. FragPipe adds `_annotation.txt` to the name, and fills in the path of the new file in the table.

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt-annotation-dialog.png" width="433">

To leave a channel out of the normalization and the reports (for example, an empty channel), set its sample name to **NA**.
The channels must be named as in the stubs that **Load into table** lists for the label type. In particular, the last TMT-10 channel is `131N`: with an older annotation file that names it `131`, IonQuant stops with the error *Label 131 does not match any expected annotation*.

### TMT-Integrator settings
The other settings of the DDA Isobaric sub-tab control how TMT-Integrator computes the reports. The TMT10 workflow sets them as follows:

* **Label type** (**TMT-10**) must match the reagents, and **Quant level** (**MS2**) says where the reporter ions are: MS2 for reporter ions in the MS/MS spectra, MS3 for SPS-MS3 data, or ZOOM-HR for the separate reporter ion scans of the TMT HR mode of the Orbitrap Astral Zoom.
* **Define reference**: TMT-Integrator reports the intensity of each sample relative to a reference. With **Virtual**, the reference is the average of all the channels of the plex, which suits experiments without a reference sample. When each plex includes a pooled reference sample, choose **Reference sample**, and enter the tag that the reference's sample names contain (such as `pool`) in **Ref sample tag**. In each plex, exactly one sample name must contain the tag. A reference sample lets TMT-Integrator combine the plexes of a larger experiment, as shown in the [multiple plexes tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt-2plexes.html).
* **Group by**: **All** writes reports at all levels: gene, protein, peptide, and modified peptide (and modification site, when a mod tag is set; see below).
* **Normalization**: **MD (median centering)**, the recommended default, removes differences in the overall intensity of the channels, such as from unequal sample loading. **All** writes a set of reports for each normalization option.
* **Log2 transform the intensity**: the reports hold log2 values.
* **PTMs**: with **Mod tag** set to *none* and **Min site probability** set to -1, no modification site reports are written. See [Quantifying modification sites](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#quantifying-modification-sites).
* **Advanced options** choose which PSMs are used for quantification. By default, PSMs are left out when their probability is below 0.9 (*Min PSM probability*), when less than half of the intensity in the precursor isolation window comes from the precursor itself (*Min purity* 0.5), or when their summed reporter ion intensity is in the lowest 5% of all PSMs (*Min intensity (percent)* 0.05). These settings suit most experiments.

The *Hyperplexing* section is for experiments that combine TMT with SILAC labeling, and stays empty here. Hover over a setting in FragPipe to see its description, or see the [TMT-Integrator documentation](https://tmt-integrator.nesvilab.org/) for details.

## Set the output location and run
On the **Run** tab, set the **Output dir** to a new folder for the results, such as `TMT_tutorial/results` (its path must not contain spaces), and click **RUN**. The console shows the progress of each step, and the run queue shows the run with its status.
The analysis takes about 4 minutes using 12 threads. When the run is finished, FragPipe writes a PDF summary of the run (fragpipe-report.pdf) to the output folder.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt-run-tab.png)

For more on the Run tab, see [Run FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#run-fragpipe).

## Examine the results

### Output files
The output folder holds the identification reports of the plex and the `tmt-report` folder of TMT-Integrator. When the experiment has several plexes, the identification reports of each plex are in a folder named after its experiment.

| File | Contents |
|---|---|
| psm.tsv | One row per PSM, with the reporter ion intensity of each channel in the *Intensity sample-01* to *Intensity sample-10* columns (named after the samples), and the precursor *Purity* |
| ion.tsv, peptide.tsv, protein.tsv | The identified peptide ions, peptides, and proteins |
| tmt-report | The TMT-Integrator reports (see below) |
| fragpipe-report.pdf | A summary of the identifications and quality metrics of the run |

A guide to all output files, with descriptions of each column, can be found [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).
To browse the identified proteins, peptides, and their annotated spectra, open the results in FragViz with **Open FragViz** on the **Downstream** tab, as described in the [LFQ tutorial](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#visualizing-results-in-fragviz).

### TMT-Integrator reports
The `tmt-report` folder holds two reports for each level, named `<type>_<level>_<normalization>.tsv`:

| File | Contents |
|---|---|
| abundance_gene_MD.tsv, ratio_gene_MD.tsv | One row per gene |
| abundance_protein_MD.tsv, ratio_protein_MD.tsv | One row per protein |
| abundance_peptide_MD.tsv, ratio_peptide_MD.tsv | One row per peptide sequence |
| abundance_modified-peptide_MD.tsv, ratio_modified-peptide_MD.tsv | One row per modified form of a peptide |

Each report has a column for each sample, named as in the annotation file. In the **ratio** reports, it holds the normalized log2 ratio of the sample to the reference (here, the virtual reference). In the **abundance** reports, it holds the log2 ratio plus the log2 intensity of the reference (the *ReferenceIntensity* column), to give an estimate of the log2 abundance of each gene, protein, or peptide in each sample.
The other columns identify the gene, protein, or peptide, and give the number of PSMs used to quantify it (*NumberPSM*, or *Spectrum Number* in the peptide reports).

The reports can be opened in a spreadsheet program, or loaded into statistical tools.
For example, [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/) (click **Open FragPipe-Analyst** on the Downstream tab) finds the differences between groups of samples: choose the "TMT" data type, and upload a TMT-Integrator report, such as abundance_gene_MD.tsv, with the experiment_annotation.tsv file of the output folder, after filling in the condition and replicate of each sample in it.
Descriptions of all the columns of these reports can be found in the [output files guide](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).

## Quantifying modification sites
To quantify phosphorylation sites, load one of the phospho workflows, such as **TMT10-phospho**. They use a virtual reference: when each plex has a pooled reference sample, set **Define reference** and **Ref sample tag** as described in [TMT-Integrator settings](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#tmt-integrator-settings). Compared with the TMT10 workflow, these workflows:

* add phosphorylation of S, T, and Y (+79.96633) as a variable modification on the MSFragger tab;
* turn on **PTM site localization** with PTMProphet-rs on the Validation tab, which gives the localization probability of each possible site of the modifications. The modifications to localize are taken from the variable modifications on the MSFragger tab; check **Override defaults** only to change PTMProphet-rs's own options;

  <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt-phospho-ptm-localization.png" width="456">
* set the **Mod tag** and the **Min site probability** on the DDA Isobaric sub-tab, so that TMT-Integrator also writes multi-site and single-site reports for phosphorylation.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt-phospho-quant-tab.png)

The mod tag lists the modified residues, each with the modification mass to four decimal places: `S(79.9663),T(79.9663),Y(79.9663)` for phosphorylation. To make the mod tag for other modifications, click **Choose mods...**.
The dialog lists the variable modifications (and mass offsets) set on the MSFragger tab: check the ones to report, and click **OK** to write the mod tag. A modification must be searched to be quantified, so add it on the MSFragger tab first.

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt-mod-tag-editor.png" width="630">

**Min site probability** sets how confidently a site must be localized to be reported:

| Min site probability | Site reports |
|---|---|
| -1 | None: only the gene, protein, and peptide reports are written |
| 0 | Sites as placed by MSFragger, without a localization filter. Use 0 when PTM site localization is turned off |
| Above 0 (0.75 in the phospho workflows) | Only sites with a PTMProphet-rs localization probability at or above this value |

For a complete phosphoproteomics example, with an explanation of the multi-site and single-site reports, see [Multiple TMT plexes with a pooled reference sample](https://fragpipe.nesvilab.org/docs/tutorial_tmt-2plexes.html).

## Expected results
The table below shows the numbers of rows in the main reports:

| Report | Rows |
|---|---|
| psm.tsv (PSMs) | 16,643 |
| peptide.tsv (peptides) | 10,733 |
| protein.tsv (proteins) | 5,053 |
| tmt-report: gene | 4,867 |
| tmt-report: protein | 4,869 |
| tmt-report: peptide | 10,066 |
| tmt-report: modified-peptide | 10,614 |

The TMT-Integrator reports have fewer rows than the identification reports, as PSMs that do not pass the filters of the Advanced options (for example, PSMs with a probability below 0.9) are not used for quantification.

###### **NOTE**: Tutorial results were produced using FragPipe 25.0 (build 21) with MSFragger 4.5-rc30, MSBooster 1.18.0, Percolator 3.07.1, Philosopher 5.2.0-RC5, IonQuant 1.17.3, and TMT-Integrator 6.4.2. Results with other versions may differ slightly. The same run converted to mzML gives very similar identifications, but 4 to 7% fewer rows in the TMT-Integrator reports.
