# Diagnostic Ion Mining with PTM-Shepherd in FragPipe

Diagnostic ion mining allows you to find fragmentation patterns for PTMs from offset or open searches. These
can be used for things like chemical probe design or as input into MSFragger's labile mode in subsequent
searches. For info about the labile mode, check out the [MSFragger Labile paper](https://www.mcponline.org/article/S1535-9476(23)00048-8/fulltext). For info about the diagnostic ion mining mode, check out the [diagnostic ion mining paper](https://doi.org/10.1038/s41467-023-39828-0).

This tutorial will provide a brief overview of running the diagnostic ion mining tool in FragPipe. To build a diagnostic ion mining
workflow, we recommend loading the Diagnostic-ion-mining workflow in FragPipe. This workflow performs an open search before diagnostic ion mining, so it can be useful if you don't know the mass of your PTM of interest.
However, you can generally get more PSMs by doing an offset search if you already know the mass of your PTM, so we'll demonstrate how to enable diagnostic ion mining for offset searches too.

If you are new to MSFragger or FragPipe searches, please first consult the [Setup](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html) and [Basic](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html) tutorials.

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **PTM-Shepherd**, including diagnostic ion mining, has moved to the **Open Search** sub-tab of the **Special Reports** tab (the PTMs tab is gone).
> * **Mined ions are entered per mass offset**: each offset in the MSFragger [mass offsets editor](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#the-mass-offsets-editor) has its own diagnostic ions, peptide remainders, and fragment remainders, so the ions found for each mass shift can be searched with that mass shift only (see [below](https://fragpipe.nesvilab.org/docs/tutorial_diagnostic_mining.html#using-ptm-fragmentation-patterns-in-subsequent-labile-searches)).
> * **FragViz** can look up diagnostic ions in every spectrum of a raw file, and count how often remainder ions are found in the PSMs of a labile search.

## Diagnostic ion mining overview
The diagnostic ion mining module is embedded within PTM-Shepherd. It allows you to identify fragmentation patterns for PTMs identified via open searches or mass offset searches. Three types of fragmentation patterns are looked for. Each of these corresponds to an ion type that can be used in [MSFragger Labile mode](https://fragpipe.nesvilab.org/docs/tutorial_labile.html).

**Diagnostic ions** are ions that are found alone in the spectrum and have completely dissociated from the peptide. Examples of these are immonium ions derived from modified residues or oxonium ions from glycopeptides.

**Peptide remainder masses** are found when a peptide remains intact after the PTM fragments. It corresponds to the mass of the PTM that remains on the peptide. An example of this would be *Y*-ions from glycopeptides.

**Fragment remainder masses** are the PTM masses that remain on fragment ions (e.g., *b*- and *y*- backbone ions). If modifications are intact in the MS2, such as for non-labile modifications, then this is the mass of the modification. Sometimes, PTMs might dissociate from the peptide while taking a piece of the peptide with them, with the most famous example being the 98 Da neutral loss from phosphoserine and phosphothreonine. Fragment remainder masses in that case are presented as a negative remainder mass.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/diagnostic-mining-overview.png)

**The general steps of how these are identified can be described as follows:**
1. Calculate every possible diagnostic ion/peptide remainder mass/fragment remainder mass for a peptide given a spectrum where it is identified
2. Identify patterns that recur across peptides that bear a PTM
3. Check whether these patterns are enriched for peptides bearing the PTM as compared to unmodified peptides from the same dataset

The result of this analysis is a set of diagnostic ions, peptide remainder masses, and fragment remainder masses for every mass shift in a dataset.

## Running a diagnostic ion mining search using the default workflow

If you want to follow along with the tutorial and process the data yourself, you can download the input data [HERE](http://central.proteomexchange.org/cgi/GetDataset?ID=PXD023401). This dataset corresponds to a photoactivatable RNA crosslinker from [Photoactivatable ribonucleosides mark base-specific RNA-binding sites](https://www.nature.com/articles/s41467-021-26317-5) by Bae et al. (2021). We're going to use the `mRBS_dTamicon30K_4SU_HCD_half_1.raw` file for this tutorial. Note that all of the tools we'll be using in this analysis can directly process Thermo .raw files, so there's no need to convert to mzML.

1) After setting up FragPipe, navigate to the **Workflow** tab. From the dropdown menu at the top, select the **Diagnostic-ion-mining** workflow to load it. Then add the file to be analyzed by clicking **Add files**.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dim-workflow-tab.png)

2) Navigate to the **Database** tab to select your FASTA file. If you don't already have a FASTA file you'd like to use, you can download one directly from UniProt inside FragPipe. To do that, click **Download**. By default, FragPipe will download the reviewed human database, add contaminant proteins to it, and generate decoys. If that all looks okay (for our analysis, it does), click **OK** and select the directory you would like to download it to.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/share-database-options.png)

3) The workflow runs an open search with MSFragger (precursor mass tolerance -20 to +500 Da) and then PTM-Shepherd, on the **Open Search** sub-tab of the **Special Reports** tab, with **Mine for diagnostic ions and fragments** checked. The default mining settings work well for most data:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dim-ptmshepherd-tab.png)

| Setting | What it does |
|---|---|
| **Min. peptide ions per peak** | The number of peptide ions a mass shift (an MS1 delta mass peak) must have to be mined. Lower it to mine rarer mass shifts. |
| **Min. % of spectra with ion** | The percentage of the spectra with the mass shift in which a potential diagnostic, peptide, or fragment ion must be found. |
| **Min. intensity fold change** | How much more intense an ion must be, on average, in spectra with the mass shift than in spectra of unmodified peptides. |
| **Min. fragment ions per spec** | The number of shifted fragment ions a spectrum must have for a fragment remainder to count. Decrease it to increase sensitivity (and noise). |
| **Min. fragment propensity** | The percentage of the identified ions of an ion series that must be shifted by the fragment remainder. |

4) That's pretty much it! All that's left to do is to navigate to the **Run** tab, select **Browse** to choose your output directory, and then click **RUN**.

## Diagnostic ion mining in a mass offset search
If you already know the masses of the modifications of interest, a mass offset search will usually identify more modified peptides than an open search. To mine the ions of mass offsets:

1) Load a mass offset workflow (e.g., **Mass-Offset-CommonPTMs**) and set up the mass offsets on the **MSFragger** tab with **Edit mass offsets...**, as described in the [mass offset tutorial](https://fragpipe.nesvilab.org/docs/tutorial_offset.html). Keep **Localize mass shift (LOS)** checked.
2) On the **Open Search** sub-tab of the **Special Reports** tab, check **PTM-Shepherd** and **Mine for diagnostic ions and fragments**.

PTM-Shepherd mines each mass offset found in the results, with any **Report mass shift as a variable mod** setting, as long as **Localize mass shift (LOS)** is checked. The output is the same as for the open search workflow, described below.

## Interpreting results
PTM-Shepherd created a folder called `ptm-shepherd-output` inside your output folder. The most relevant files for this analysis are `global.profile.tsv` and `global.diagmine.tsv`. For a description of the output tables, check out our [Guide to FragPipe Results](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).

The first file we will look at is `global.profile.tsv`. It provides several metrics based on the MS1 mass shifts detected in the dataset. The image below has both its columns and rows truncated to fit in the tutorial, but the important information for this analysis is shown.

Notably, we see two abundant mass shifts that aren't annotated: a 226 Da mass shift and a 94 Da mass shift. These are likely to be related to the crosslinker. Are they the same modification? To see that, we go to the next table.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/diagnostic-mining_5.png)

In the `global.diagmine.tsv` table, several metrics are reported to describe diagnostic fragmentation features. The two mass shifts described above show similar remainder masses on *b*- and *y*-ions. This mass corresponds to the mass of the 94 Da mass shift from the MS1. Because the remainder masses produced are the same, the most reasonable explanation is that the 226 Da and 94 Da MS1 mass shifts correspond to the same modification, but there is a (226 Da - 94 Da =) 132 Da neutral loss occurring at both the MS1 and MS2 levels. The optimal way to search for these is probably an offset search with 226 Da and 94 Da as MS1 offsets, but for both only looking for the 94 Da mass on the fragment ions.

It's also common to see diagnostic ions corresponding to PTMs. One of the diagnostic ions identified for the heavier mass shift (133 Da) corresponds to the charged version of the neutral loss described above.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/diagnostic-mining_6.png)

## Using PTM fragmentation patterns in subsequent labile searches
Now that we have some PTM fragmentation information, we can use these patterns in the [MSFragger Labile mode](https://fragpipe.nesvilab.org/docs/tutorial_labile.html). Each mass shift gets its own mass offset, with the ions mined for it. For the crosslinker above:

1) Load a mass offset workflow (e.g., **Mass-Offset-CommonPTMs**). On the **MSFragger** tab, click **Edit mass offsets...**, then **Clear** to start from an empty list.
2) Add a row for each mass shift, and enter the ions from `global.diagmine.tsv` (diagnostic ions as m/z, remainders as neutral masses; separate several ions with commas):

| Mass (Da) | Sites | Diagnostic ions (m/z) | Peptide remainders (Da) | Fragment remainders (Da) |
|---|---|---|---|---|
| 226.0594 | | 241.0626, 133.0502 | | 94.017 |
| 94.017 | | 241.0626 | | 94.017 |

3) Leave **Sites** blank to allow the modification on any residue, or enter the residues the mass shift localized to (from the amino acid propensity columns of `global.profile.tsv`). Fragment remainders require **Localize mass shift (LOS)**, which is checked in the mass offset workflows.
4) Optionally, set **Diagnostic ion minimum intensity** (in the **Labile search settings**) above 0 so that only spectra containing the diagnostic ions are searched for the offsets.

See the [labile search tutorial](https://fragpipe.nesvilab.org/docs/tutorial_labile.html#msfragger-settings-for-labile-search) for the other labile search settings.

To check how often a list of diagnostic ions is found in the spectra, before or after the search, open the results in **FragViz** (**Open FragViz** on the **Downstream** tab) and use the **Diagnostic ions** mode of its **Explore** tab, which looks up each ion in every MS2 spectrum of a raw file. After the labile search, the **Labile ions** mode of the same tab counts how often each remainder ion is found in the PSMs carrying the modification. PTM-Shepherd can also measure known ions in the identified spectra: enter them under **Extract known diagnostic ions from spectra** on the PTM-Shepherd tab.
