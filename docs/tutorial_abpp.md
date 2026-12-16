# Streamlined activity-based protein profiling of reactive cysteines (SLC-ABPP)

This tutorial shows how to analyze samples prepared for streamlined cysteine activity-based protein profiling (SLC-ABPP), which uses a desthiobiotin iodoacetamide (DBIA) probe and TMT labels to profile the reactivity of cysteines in many samples at once. The method and the dataset are described in the paper:

[Kuljanin, M., et al. _Reimagining high-throughput profiling of reactive cysteines for cell-based screening of large electrophile libraries._ Nature Biotechnology 39, 630–641 (2021)](https://www.nature.com/articles/s41587-020-00778-3)

Cells are treated with electrophilic compounds, which react with some of the cysteines of their proteins. In the cell lysates, the DBIA probe then labels the reactive cysteines that are still free, and after digestion and TMT labeling, the probe-labeled peptides are enriched with streptavidin. A cysteine that reacted with a compound gives a lower probe signal than in the control sample, so the abundance of each probe-labeled cysteine across the TMT channels shows which compounds reacted with it.

An SLC-ABPP analysis uses the following tools, each set up on its own tab of FragPipe:

| Step | Tool | FragPipe tab |
|---|---|---|
| Search | **MSFragger**: closed database search of the ion trap MS/MS spectra, with the TMT labels and the DBIA probe as modifications | MSFragger |
| Validation | **MSBooster** (rescoring), **Percolator**, **ProteinProphet**, and **Philosopher**: 1% FDR at the PSM, ion, peptide, and protein levels | Validation |
| Quantification | **IonQuant**: reporter ion intensities from the MS3 spectra. **TMT-Integrator**: normalization and reports at the gene, protein, peptide, and cysteine site levels | Quant (DDA Isobaric) |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **Nothing to install or configure.** MSFragger, IonQuant, and Philosopher come with FragPipe, so they no longer have to be downloaded on the Config tab. See [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html).
> * **The Quant tab**: the TMT-Integrator settings are now on the **DDA Isobaric** sub-tab of the **Quant** tab (previously the *Quant (Isobaric)* tab). See [Quantification settings](https://fragpipe.nesvilab.org/docs/tutorial_abpp.html#quantification-settings).
> * **Whole site masses**: psm.tsv now reports the whole modification mass of each site. A probe-labeled cysteine is reported as C(296.1849), the fixed carbamidomethylation (+57.02146) plus the probe's variable modification (+239.1634), so the workflow's *Mod tag* is now `C(296.1849)` (C(239.1634) in earlier versions). Workflows saved with an earlier version need the new mod tag. See [TMT-Integrator settings](https://fragpipe.nesvilab.org/docs/tutorial_abpp.html#tmt-integrator-settings).
> * **PDF summary**: every run writes `fragpipe-report.pdf`, a summary of the identifications and quality metrics, to the output folder.

## Tutorial dataset
This tutorial uses two TMT-16 plexes of the study (ProteomeXchange identifier [PXD022511](https://proteomecentral.proteomexchange.org/cgi/GetDataset?ID=PXD022511)), in which PaTu-8988T cells were treated with various chloroacetamide electrophiles. The unfractionated samples were analyzed on an Orbitrap Fusion Lumos with a real-time search (RTS) acquisition method: the peptides were identified from MS/MS spectra acquired in the ion trap, and quantified from the reporter ions in MS3 spectra. In each plex, the first channel (126) holds a DMSO-treated control sample.

Download the two files, `JM4989_8988T_Cys_TMT_1.raw` (1.3 GB) and `JM5020_8988T_Cys_TMT_20.raw` (1.4 GB), from [PRIDE](https://www.ebi.ac.uk/pride/archive/projects/PXD022511). FragPipe reads Thermo .raw files directly, so they do not need to be converted. (The screenshots below show the files as mzML files, which FragPipe reads as well.)

Each plex needs its own folder, holding its spectral file and an annotation file that gives the sample in each TMT channel. Create a folder named `ABPP_raw`, with a folder for each plex:

```
ABPP_raw
├── JM4989
│   ├── JM4989_8988T_Cys_TMT_1.raw
│   └── annotation.txt
└── JM5020
    ├── JM5020_8988T_Cys_TMT_20.raw
    └── annotation.txt
```

Each line of an annotation file holds a channel and the name of its sample, separated by a space. Copy the lines below into the `annotation.txt` file of each plex, or create the files in FragPipe as described in [Sample and channel annotation](https://fragpipe.nesvilab.org/docs/tutorial_abpp.html#sample-and-channel-annotation).

`annotation.txt` of plex JM4989:
```
126 DMSO-1
127N CL1-1
127C CL2-1
128N CL3-1
128C CL4-1
129N CL5-1
129C CL6-1
130N CL7-1
130C CL8-1
131N CL9-1
131C CL10-1
132N CL11-1
132C CL12-1
133N CL13-1
133C CL14-1
134N CL15-1
```

`annotation.txt` of plex JM5020:
```
126 DMSO-2
127N CL1-2
127C CL2-2
128N CL3-2
128C CL4-2
129N CL5-2
129C CL6-2
130N CL7-2
130C CL8-2
131N CL9-2
131C CL10-2
132N CL11-2
132C CL12-2
133N CL13-2
133C CL14-2
134N CL15-2
```

## Load the workflow and the data
FragPipe 25.0 includes all the tools this tutorial needs, so nothing has to be set up on the Config tab. On the **Workflow** tab:

1. Choose **chemprot-ABPP-IADTB-TMT16** from the *Select a workflow* list (in FragPipe 22 and earlier, this workflow was named *SLC-ABPP*; IA-DTB in its name is the DBIA probe). It is loaded at once, and its description is shown below the list. The workflow sets up a closed search with MSFragger, rescoring with MSBooster and Percolator, protein inference with ProteinProphet, FDR filtering with Philosopher, and quantification of the reporter ions in the MS3 spectra with IonQuant and TMT-Integrator.
2. Click **Add folder recursively** and select the `ABPP_raw` folder. Both spectral files are added, with the DDA data type.
3. Click **By parent directory** next to *Set experiments* to name the experiment of each file after its folder: JM4989 and JM5020. Each experiment is a plex. Leave the *Bioreplicate* column empty.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/abpp-workflow-tab.png)

## Fetch a sequence database
On the **Database** tab, click **Download**. Keep the default options: Homo sapiens (UniProt proteome UP000005640), reviewed sequences only, with decoys and common contaminants added, and click **OK**.

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-database-download.png" width="363">

Then choose a folder to save the database in, such as the `ABPP_raw` folder.

## Search and validation settings
The **MSFragger** tab shows the search settings loaded by the workflow for these data:

* a precursor mass tolerance of ±20 ppm, refined by mass calibration and parameter optimization;
* a fragment mass tolerance of 0.6 Da, for the ion trap MS/MS spectra, matching only singly charged fragment ions (*Max fragment charge* 1);
* a *Clear m/z range* of 125.5 to 134.5, which removes the TMT reporter ions from the MS/MS spectra before they are matched;
* fully tryptic peptides (*stricttrypsin*) of 7 to 50 residues, with up to 2 missed cleavages.

The TMTpro label (+304.20715) is a fixed modification of lysine and of the peptide N-terminus, and carbamidomethylation (+57.02146) is a fixed modification of cysteine. The DBIA probe on cysteine (+239.1634) and methionine oxidation are variable modifications, with at most 3 variable modifications per peptide.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/abpp-msfragger-modifications.png)

The cysteines that were not labeled by the probe were alkylated with iodoacetamide, so the search treats every cysteine as carbamidomethylated, and the probe as a variable modification of +239.1634 on top of it: the mass difference between the probe and the carbamidomethyl group. A probe-labeled cysteine thus carries +296.1849 in total, and psm.tsv reports it with this whole mass, as C(296.1849).

The **Validation** tab shows the steps that score and filter the search results: rescoring with MSBooster, PSM validation with Percolator, protein inference with ProteinProphet, and filtering to 1% FDR at the PSM, ion, peptide, and protein levels. PTM site localization is turned off: TMT-Integrator takes the probe sites as placed by MSFragger.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/abpp-validation-tab.png)

## Quantification settings
Isobaric quantification is set up on the **DDA Isobaric** sub-tab of the **Quant** tab. The workflow turns on **Run TMT-Integrator**, with **IonQuant** as the *Intensity extraction tool*: IonQuant reads the reporter ion intensities of each PSM from the MS3 spectrum that follows its MS/MS spectrum, and TMT-Integrator then uses them to compute the quantification reports.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/abpp-quant-tab.png)

### Sample and channel annotation
The *Sample/channel annotation* table lists the two plexes, JM4989 and JM5020 (the experiments set on the Workflow tab), with the path of the annotation file that FragPipe found in the folder of each plex. Click **Edit/Create** in the row of a plex to see or edit its sample names:

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/abpp-annotation-dialog.png" width="433">

If a plex has no annotation file yet, create it in this dialog: check that **TMT-16** is selected next to *Load annotation stubs for*, click **Load into table**, double-click each sample name to edit it, and click **Save**. The sample names become the column names of the reports, so give each channel a unique name. See [Sample and channel annotation](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#sample-and-channel-annotation) in the TMT tutorial for more.

### TMT-Integrator settings
The workflow sets everything this analysis needs, including the settings that the earlier version of this tutorial asked to change by hand (*Group by*, *Mod tag*, *Min site probability*, and *Min purity*):

* **Label type** (**TMT-16**) matches the reagents, and **Quant level** (**MS3**) says that the reporter ions are in the MS3 spectra.
* **Define reference**: with **Virtual**, each sample is compared with the average of all the channels of its plex, as the plexes have no pooled reference sample.
* **Group by**: **All** writes reports at the gene, protein, and peptide levels and, with the mod tag below, multi-site and single-site reports of the probe-labeled cysteines.
* **Normalization**: **MD (median centering)**, with **Log2 transform the intensity** checked.
* **Mod tag**: `C(296.1849)` selects the probe-labeled cysteines, by the whole mass that psm.tsv reports for them.
* **Min site probability**: with **0**, the probe sites are taken as placed by MSFragger, without PTM site localization.
* **Advanced options**: PSMs with a probability below 0.5 are left out (*Min PSM probability*; 0.9 in the TMT16 workflow), and *Min best peptide probability* is also 0.5. *Min purity* is 0, so PSMs are not filtered by precursor purity, which is not needed for these RTS-MS3 data. *Min intensity (percent)* is 0.025.

Hover over a setting in FragPipe to see its description, or see the [TMT tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#tmt-integrator-settings) and the [TMT-Integrator documentation](https://tmt-integrator.nesvilab.org/) for details.

## Set the output location and run
On the **Run** tab, set the **Output dir** to a new folder for the results, such as `ABPP_results` (its path must not contain spaces), and click **RUN**. The console shows the progress of each step, and the run queue shows the run with its status. When the run is finished, FragPipe writes a PDF summary of the run (fragpipe-report.pdf) to the output folder.
For more on the Run tab, see [Run FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#run-fragpipe).

## Examine the results
The output folder holds a folder for each plex (JM4989 and JM5020), with its psm.tsv, ion.tsv, peptide.tsv, and protein.tsv reports, and the `tmt-report` folder with the reports of TMT-Integrator:

| File | Contents |
|---|---|
| JM4989/psm.tsv, JM5020/psm.tsv | One row per PSM, with the reporter ion intensity of each channel in the *Intensity DMSO-1*, *Intensity CL1-1*, … columns (named after the samples) |
| tmt-report/abundance_gene_MD.tsv, ratio_gene_MD.tsv | One row per gene |
| tmt-report/abundance_protein_MD.tsv, ratio_protein_MD.tsv | One row per protein |
| tmt-report/abundance_peptide_MD.tsv, ratio_peptide_MD.tsv | One row per peptide sequence |
| tmt-report/abundance_multi-site_MD.tsv, ratio_multi-site_MD.tsv | One row per peptide region with a given number of probe-labeled cysteines |
| tmt-report/abundance_single-site_MD.tsv, ratio_single-site_MD.tsv | One row per probe-labeled cysteine |
| fragpipe-report.pdf | A summary of the identifications and quality metrics of the run |

Each TMT-Integrator report has a column for each sample, named as in the annotation files. The **ratio** reports hold the normalized log2 ratio of each sample to the reference of its plex (here, the virtual reference), and the **abundance** reports an estimate of the log2 abundance of the gene, protein, peptide, or site in each sample.
In the single-site reports, each row is a probe-labeled cysteine, identified in the *Index* column by the accession number of the protein and the position of the cysteine. The [multiple-plex TMT tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt-2plexes.html#multi-site-and-single-site-reports) explains the multi-site and single-site reports with a phosphorylation example, and the [output files guide](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#isobaric-labeling-tmt-and-itraq-reports) describes all their columns.

The single-site reports show the patterns of cysteine reactivity: to find the cysteines that reacted with a compound, compare the channel of the compound with the DMSO channel of the same plex. A cysteine that reacted with the compound was not free to be labeled by the probe, so it has a lower abundance than in the DMSO channel.

To browse the identified proteins, peptides, and their annotated spectra, open the results in FragViz with **Open FragViz** on the **Downstream** tab.
