# Multiple TMT plexes with a pooled reference sample

Large isobaric labeling experiments spread their samples over several plexes. To compare samples between plexes, each plex can include the same pooled reference sample, a mixture of all the samples of the experiment, in one of its channels.
**TMT-Integrator** expresses the intensity of each sample relative to the reference sample of its plex, which puts all the plexes on a common scale.
This tutorial analyzes two TMT 10-plexes, each with a pooled reference sample, from a study of clear cell renal cell carcinoma: first the phosphopeptide-enriched samples, with quantification of the phosphorylation sites, and then the whole proteome samples.
It builds on the [single-plex TMT tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html), which describes the annotation files and the TMT-Integrator settings in more detail.

The analysis of the phosphopeptide-enriched samples uses the following tools, each set up on its own tab of FragPipe:

| Step | Tool | FragPipe tab |
|---|---|---|
| Search | **MSFragger**: closed database search, with phosphorylation and the TMT labels as modifications | MSFragger |
| Validation | **MSBooster** (rescoring), **Percolator**, **PTMProphet-rs** (site localization), **ProteinProphet**, and **Philosopher**: 1% FDR at the PSM, ion, peptide, and protein levels | Validation |
| Quantification | **IonQuant**: reporter ion intensities. **TMT-Integrator**: normalization against the reference sample, and gene, protein, peptide, and phosphosite reports | Quant (DDA Isobaric) |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **Nothing to install or configure.** MSFragger, IonQuant, and Philosopher come with FragPipe, so they no longer have to be downloaded on the Config tab. See [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html).
> * **The Quant tab**: the TMT-Integrator settings are now on the **DDA Isobaric** sub-tab of the **Quant** tab (previously the *Quant (Isobaric)* tab).
> * **PTMProphet-rs** replaces PTMProphet for site localization. It takes the modifications to localize from the MSFragger tab, so they no longer have to be typed on the Validation tab.
> * **Choose mods...**: the modifications for site-level reports are picked from a list of the variable modifications of the search. See [Quantifying modification sites](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#quantifying-modification-sites) in the single-plex tutorial.
> * **PDF summary**: every run writes `fragpipe-report.pdf`, a summary of the identifications and quality metrics, to the output folder.
> * **No TMT10-phospho-bridge workflow**: load **TMT10-phospho**, and set the pooled reference sample on the Quant tab (see [Quantification settings](https://fragpipe.nesvilab.org/docs/tutorial_tmt-2plexes.html#quantification-settings)). TMT10-phospho now also rescores the PSMs with MSBooster.
> * **TMT10-bridge** writes only the median-centered (MD) reports. To also get the None and GN reports, set *Normalization* to **All**.

## Tutorial dataset
These data are part of the clear cell renal cell carcinoma (CCRCC) discovery study of the Clinical Proteomic Tumor Analysis Consortium ([CPTAC](https://dctd.cancer.gov/programs/occpr)), described in [Clark, D. J., et al. Integrated proteogenomic characterization of clear cell renal cell carcinoma. Cell 179.4 (2019): 964-983](https://doi.org/10.1016/j.cell.2019.10.007).
Tumor and normal adjacent tissue samples were labeled with TMT 10-plex reagents, with a pooled reference sample in channel 131N of each plex. Each plex was fractionated by high-pH reversed-phase chromatography and analyzed on an Orbitrap Fusion Lumos, both as a whole proteome and after phosphopeptide enrichment.

This tutorial uses two fractions of each of two plexes. Download these Thermo .raw files from the Proteomic Data Commons (PDC), from the study pages of the [phosphoproteome (PDC000128)](https://pdc.cancer.gov/pdc/study/PDC000128) and the [whole proteome (PDC000127)](https://pdc.cancer.gov/pdc/study/PDC000127). Each file is about 750 MB.

| Plex | Phosphopeptide-enriched (PDC000128) | Whole proteome (PDC000127) |
|---|---|---|
| 1 | 01CPTAC_CCRCC_P_JHU_20171106_LUMOS_f01.raw<br>01CPTAC_CCRCC_P_JHU_20171106_LUMOS_f02.raw | 01CPTAC_CCRCC_W_JHU_20171007_LUMOS_f01.raw<br>01CPTAC_CCRCC_W_JHU_20171007_LUMOS_f02.raw |
| 2 | 02CPTAC_CCRCC_P_JHU_20171108_LUMOS_f01.raw<br>02CPTAC_CCRCC_P_JHU_20171108_LUMOS_f02.raw | 02CPTAC_CCRCC_W_JHU_20171003_LUMOS_f01.raw<br>02CPTAC_CCRCC_W_JHU_20171003_LUMOS_f02.raw |

FragPipe reads Thermo .raw files directly, so the files do not need to be converted.

## Organize the files by plex
FragPipe and TMT-Integrator need to know which files belong to which plex, and which sample is in each channel of each plex. Put the files of each plex in a folder of their own, together with the annotation file of that plex. For the phosphopeptide-enriched samples:

```
tmt-phospho
├── TMT-P-01s
│   ├── 01CPTAC_CCRCC_P_JHU_20171106_LUMOS_f01.raw
│   ├── 01CPTAC_CCRCC_P_JHU_20171106_LUMOS_f02.raw
│   └── annotation.txt
└── TMT-P-02s
    ├── 02CPTAC_CCRCC_P_JHU_20171108_LUMOS_f01.raw
    ├── 02CPTAC_CCRCC_P_JHU_20171108_LUMOS_f02.raw
    └── annotation.txt
```

The annotation files list the sample in each channel. Create them in a text editor with the contents below, or with **Edit/Create** on the Quant tab later (see [Sample and channel annotation](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#sample-and-channel-annotation) in the single-plex tutorial).

`TMT-P-01s/annotation.txt`:
```
126 CPT0079430001
127N CPT0023360001
127C CPT0023350003
128N CPT0079410003
128C CPT0087040003
129N CPT0077310003
129C CPT0077320001
130N CPT0087050003
130C CPT0002270011
131N pool01
```

`TMT-P-02s/annotation.txt`:
```
126 NCI7-1
127N CPT0078840001
127C CPT0075570001
128N CPT0075560003
128C CPT0078830003
129N CPT0077490003
129C CPT0077500001
130N CPT0023690003
130C CPT0023710001
131N pool02
```

The samples are named by their CPTAC identifiers, and channel 126 of the second plex holds an NCI-7 cell line reference sample. The pooled reference sample is in channel 131N of each plex. Its sample name is different in each plex (`pool01` and `pool02`), but both names contain the tag **pool**, which tells TMT-Integrator which channels hold the reference. No other sample name in a plex may contain the tag.

## Load the TMT10-phospho workflow and the data
On the **Workflow** tab:

1. Choose **TMT10-phospho** from the *Select a workflow* list. It is loaded at once, and its description is shown below the list. The workflow sets up a closed search with MSFragger with phosphorylation as a variable modification, rescoring with MSBooster, PSM validation with Percolator, site localization with PTMProphet-rs, protein inference with ProteinProphet, FDR filtering with Philosopher, and quantification with IonQuant and TMT-Integrator. It uses a virtual reference, which you change to the pooled reference sample on the Quant tab (see [Quantification settings](https://fragpipe.nesvilab.org/docs/tutorial_tmt-2plexes.html#quantification-settings)).
2. Click **Add folder recursively**, and choose the `tmt-phospho` folder. The four .raw files are added, with the DDA data type.
3. Click **By parent directory** next to *Set experiments* to name the experiment of each file after its folder, so that each plex is one experiment. FragPipe replaces characters other than letters, digits, and underscores with underscores, so the experiments are named **TMT_P_01s** and **TMT_P_02s**.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt2plex-phospho-workflow-tab.png)

## Fetch a sequence database
If you have not already downloaded a human database with FragPipe (for example, in the [single-plex tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#fetch-a-sequence-database)), go to the **Database** tab and click **Download**. Keep the default options: Homo sapiens (UniProt proteome UP000005640), reviewed sequences only, with decoys and common contaminants added, click **OK**, and choose a folder to save the database in.

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-database-download.png" width="363">

## Search and validation settings
On the **MSFragger** tab, the workflow sets phosphorylation of S, T, and Y (+79.96633) as a variable modification, with methionine oxidation. The TMT label (+229.1629) is a fixed modification of lysine and of the peptide N-terminus, and carbamidomethylation of cysteine is also a fixed modification.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt2plex-phospho-modifications.png)

To save time in the search (at the expense of slightly fewer identifications), you can set *Calibration and optimization* to **None** in the *Peak matching* section of the MSFragger tab.

On the **Validation** tab, the workflow rescores the PSMs with MSBooster, validates them with Percolator, and turns on **PTM site localization** with PTMProphet-rs, which gives the localization probability of each possible phosphorylation site. The modifications to localize are taken from the variable modifications on the MSFragger tab, so the default settings do not need to be changed.
ProteinProphet and Philosopher then infer the proteins and filter the results to 1% FDR at the PSM, ion, peptide, and protein levels.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt2plex-phospho-validation-tab.png)

## Quantification settings
On the **DDA Isobaric** sub-tab of the **Quant** tab, the *Sample/channel annotation* table has a row for each plex (experiment). FragPipe found the `annotation.txt` file in the folder of each plex, and filled in its path: any file with a name ending in `annotation.txt` in the folder of the plex's files is found this way.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt2plex-phospho-quant-tab.png)

The TMT10-phospho workflow uses a virtual reference, the average of all the channels of each plex. To use the pooled reference samples instead, change two settings:

* **Define reference**: choose **Reference sample**.
* **Ref sample tag**: enter *pool*. In each plex, the channel whose sample name contains *pool* is the reference.

The workflow also sets:

* **Mod tag** `S(79.9663),T(79.9663),Y(79.9663)` and **Min site probability** 0.75: besides the gene, protein, and peptide reports, TMT-Integrator writes multi-site and single-site reports for phosphorylation, using the sites localized by PTMProphet-rs with a probability of at least 0.75.
* **Min PSM probability** 0.5, a lower PSM filter than for whole proteome data.

To check the annotation of a plex, click **Edit/Create** in its row. The dialog shows the sample name of each channel, which can be edited and saved back to the file.

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt2plex-annotation-dialog.png" width="433">

## Set the output location and run
On the **Run** tab, set the **Output dir** to a new folder, such as `my-tmt-phospho-results` (its path must not contain spaces), and click **RUN**.
The analysis takes about 15 minutes using 12 threads. When the run is finished, FragPipe writes a PDF summary of the run (fragpipe-report.pdf) to the output folder.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt2plex-phospho-run-tab.png)

## Examine the phospho results
The output folder holds a folder for each plex (TMT_P_01s and TMT_P_02s), with its psm.tsv, ion.tsv, peptide.tsv, and protein.tsv reports, and the `tmt-report` folder with the TMT-Integrator reports, which combine the two plexes:

| File | Contents |
|---|---|
| abundance_gene_MD.tsv, ratio_gene_MD.tsv | One row per gene |
| abundance_protein_MD.tsv, ratio_protein_MD.tsv | One row per protein |
| abundance_peptide_MD.tsv, ratio_peptide_MD.tsv | One row per peptide |
| abundance_multi-site_MD.tsv, ratio_multi-site_MD.tsv | One row per combination of phosphorylation sites on a peptide |
| abundance_single-site_MD.tsv, ratio_single-site_MD.tsv | One row per phosphorylation site |

Each report has a column for each of the 18 samples, named as in the annotation files; the reference channels (pool01 and pool02) are not listed. In the **ratio** reports, each value is the normalized log2 ratio of the sample to the reference sample of its plex. In the **abundance** reports, the log2 intensity of the reference (the *ReferenceIntensity* column) is added to the ratios, to give an estimate of the log2 abundance in each sample.
A more detailed guide to these files can be found [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).

### Multi-site and single-site reports
In the **multi-site** report, each row is a peptide region with a given number of phosphorylations, and the sites among them that were localized. In the **single-site** report, each row is one localized site. Its values are taken from the multi-site row in which that site is the only phosphorylation, or, if there is no such row, from the median of the multi-site rows that include the site. The *Index* column of each report identifies the row:

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt-site-reports.png" width="500px"/>

In the multi-site index, the first two numbers are the positions in the protein of the first and last residues of the peptide that could carry the modification (here, S, T, or Y). They are followed by the number of phosphorylations, the number of those that were localized (with a probability of at least *Min site probability*), and the localized sites.

For example, the peptide MESEGGADDSAEEGDLLDDDDNEDRGDDQLELIK of HNRNPC (UniProt P07910) has two serines that can be phosphorylated, S253 and S260, and no other S, T, or Y. In the tutorial results, it has these rows:

| Report | Index | Row |
|---|---|---|
| multi-site | P07910_253_260_1_0 | One phosphorylation, not localized |
| multi-site | P07910_253_260_1_1_S253 | One phosphorylation, at S253 |
| multi-site | P07910_253_260_1_1_S260 | One phosphorylation, at S260 |
| multi-site | P07910_253_260_2_2_S253S260 | Two phosphorylations, at S253 and S260 |
| single-site | P07910_S253 | Phosphorylation at S253, from the row P07910_253_260_1_1_S253 |
| single-site | P07910_S260 | Phosphorylation at S260, from the row P07910_253_260_1_1_S260 |

In the *Peptide* and *SequenceWindow* columns of the site reports, the localized sites are shown in lowercase, for example `MEsEGGADDSAEEGDLLDDDDNEDRGDDQLELIK` for S253.

## Analyze the whole proteome samples
While you inspect the phospho results, set up the analysis of the whole proteome samples, which follows the same steps:

1. Organize the four whole proteome .raw files in a `tmt-proteome` folder, with a folder for each plex (for example, `TMT-W-01s` and `TMT-W-02s`). The annotation files are the same as for the phosphopeptide-enriched samples of the same plexes: copy them into the folders of the matching plexes.
2. On the **Workflow** tab, click **Clear files**, choose the **TMT10-bridge** workflow, click **Add folder recursively** and choose the `tmt-proteome` folder, then click **By parent directory**.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt2plex-proteome-workflow-tab.png)

{: start="3"}
3. On the **DDA Isobaric** sub-tab of the Quant tab, check that the annotation file of each plex was found. Unlike TMT10-phospho, the TMT10-bridge workflow already sets **Define reference** to **Reference sample** and **Ref sample tag** to *pool*, so nothing needs to be changed. It writes the gene, protein, peptide, and modified peptide reports (no site reports: *Mod tag* is *none*), with median centering (MD).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/tmt2plex-proteome-quant-tab.png)

{: start="4"}
4. On the **Run** tab, set the output location to a new folder, such as `my-tmt-proteome-results`, and click **RUN**. The analysis takes about 9 minutes using 12 threads.

The phosphosite reports can be combined with the protein reports of the whole proteome samples, for example to tell changes in phosphorylation apart from changes in the abundance of the protein.

## Expected results
The tables below show the numbers of rows in the main reports of each analysis.

Phosphopeptide-enriched samples (TMT10-phospho workflow, with the *pool* reference samples):

| Report | TMT_P_01s | TMT_P_02s |
|---|---|---|
| psm.tsv (PSMs) | 20,212 | 23,080 |
| peptide.tsv (peptides) | 8,689 | 9,549 |
| protein.tsv (proteins) | 3,654 | 3,979 |
| Share of PSMs with a phosphorylation | 94.9% | 92.4% |

| TMT-Integrator report (both plexes) | Rows |
|---|---|
| gene | 3,987 |
| protein | 3,992 |
| peptide | 9,196 |
| multi-site | 12,968 |
| single-site | 9,549 |

Whole proteome samples (TMT10-bridge workflow):

| Report | TMT_W_01s | TMT_W_02s |
|---|---|---|
| psm.tsv (PSMs) | 29,655 | 29,759 |
| peptide.tsv (peptides) | 16,297 | 16,841 |
| protein.tsv (proteins) | 5,794 | 6,149 |

| TMT-Integrator report (both plexes) | Rows |
|---|---|
| gene | 6,727 |
| protein | 6,730 |
| peptide | 20,887 |
| modified peptide | 22,718 |

The TMT-Integrator reports combine the two plexes, so they can have more rows than the reports of each plex. PSMs that do not pass the filters of the Advanced options (for example, the *Min PSM probability*) are not used for quantification.

###### **NOTE**: Tutorial results were produced using FragPipe 25.0 (build 20) with MSFragger 4.5-rc30, MSBooster 1.18.0, FragCast 0.11.1, Percolator 3.07.1, PTMProphet-rs 0.2.3, Philosopher 5.2.0-RC5, IonQuant 1.17.3, and TMT-Integrator 6.4.1. Results with other versions may differ slightly.
