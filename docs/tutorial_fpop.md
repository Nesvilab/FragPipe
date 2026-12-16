# Fast photochemical oxidation of proteins (FPOP) data analysis with FragPipe

Structural information about proteins can be obtained by labeling their solvent-accessible regions under different conditions.
In FPOP, hydroxyl radicals (OH) irreversibly oxidize the solvent-exposed residues of proteins, so a change in a protein's structure, such as from ligand binding or a mutation, changes how much each region is labeled.
FragPipe searches the most common FPOP modifications as variable modifications and the rest as [mass offsets](https://fragpipe.nesvilab.org/docs/tutorial_offset.html), controls the FDR of the modified peptides separately from the unmodified ones,
and then reports the **extent of modification (EOM)** of every peptide and modified site in every sample.
See the **[publication](https://doi.org/10.1021/acs.analchem.3c02388)** for more details.

An FPOP analysis uses the following tools, each set up on its own tab of FragPipe:

| Step | Tool | FragPipe tab |
|---|---|---|
| Search | **MSFragger**: hybrid search, with the most common FPOP modifications as variable modifications and the rest as mass offsets | MSFragger |
| Validation | **PeptideProphet**, **ProteinProphet**, and **Philosopher**: PSM/protein FDR, with group-based FDR for modified peptides | Validation |
| Site localization (optional) | **PTMProphet-rs**: localization probabilities for every FPOP modification | Validation |
| Quantification | **IonQuant** (label-free), **TMT-Integrator** (TMT), or **FragDIA** (DIA) | Quant |
| Extent of modification | **FPOP-Reporter**: peptide- and site-level EOM tables, with optional background (control) subtraction | Special Reports |
| Visualization | **FragViz**: interactive viewer for the results, with a dedicated FPOP tab | Run, Downstream |

This tutorial walks through an example FPOP analysis of a small dataset, explains the key search parameters, and describes how to interpret the results.

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **FPOP-Reporter** replaces the *FPOP Quant* and *FPOP coADAPTr prep* sections of the Downstream tab: it computes the EOM itself, so the results no longer need to be exported to coADAPTr. It reports the EOM of every peptide and modified site for label-free, TMT, and DIA data, with optional background subtraction, and supports trifluoromethyl (TFM) labeling as well as hydroxyl radical labeling. It is set up on the new **Special Reports** tab and is enabled in the FPOP workflow. See [Extent of modification with FPOP-Reporter](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#extent-of-modification-with-fpop-reporter).
> * **MSFragger mass offsets** are now edited in a table, where each offset has its own allowed residues. This replaces the *Mass offsets* text box and the *Restrict delta mass to* and *Use detailed mass offsets* settings. See [Search settings in MSFragger](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#search-settings-in-msfragger).
> * **Site localization**: **PTMProphet-rs** can now localize the FPOP modifications (both the variable modifications and the mass offsets) and report a localization probability for each site, which FPOP-Reporter can use to filter its site table. See [Site localization with PTMProphet-rs](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#site-localization-with-ptmprophet-rs-optional).
> * **FDR filtering**: the PSM, ion, peptide, and protein FDR levels and the group-based FDR for FPOP are now set with their own boxes on the Validation tab, in place of options typed in the *Filter* box. The groups also apply to ions and peptides, not only to PSMs. See [Validation and group-based FDR](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#validation-and-group-based-fdr).
> * **FragViz** replaces the FragPipe-PDV viewer, with an FPOP tab for browsing the EOM tables. See [Visualizing results in FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#visualizing-results-in-fragviz).

## Example FPOP dataset
The dataset used for this tutorial is available from ProteomeXchange with identifier PXD019290.
In this [study](https://pubs.acs.org/doi/10.1021/acs.jproteome.0c00245), FPOP was performed inside live *C. elegans* nematodes.
To increase the efficiency of in vivo FPOP labeling, chemical compounds that make the nematodes more permeable to OH radicals were used.
Oxidation is already present at background levels in cells, so it is important to use controls to confirm that the oxidation increases.
FPOP experiments typically include several replicates and types of controls to ensure that an increase in oxidation is due to a structural change of proteins and not to oxidation from other sources.

For training purposes, the tutorial uses a fraction of the original dataset: experiments with and without the chemical enhancer 1pAZ, each with (FPOP, laser) or without (no FPOP, no laser) irradiation, in three replicates.

#### Ways to obtain the tutorial dataset
The dataset can be accessed from [ProteomeXchange](https://dx.doi.org/10.6019/PXD019290) or directly from [PRIDE](https://www.ebi.ac.uk/pride/archive/projects/PXD019290)
(project [FTP](https://ftp.pride.ebi.ac.uk/pride/data/archive/2020/06/PXD019290/)). Only the following 12 files are needed, where # stands for the replicates (1–3).
The Experiment and Bioreplicate columns are used when loading the files into FragPipe (next section):

| File | Experiment | Bioreplicate | Sample |
|---|---|---|---|
| 1pAZ_sample_BR1_L#.mzML | Sample_1pAZ | # | with 1pAZ, laser (FPOP) |
| 1pAZ_sample_BR1_NL#.mzML | Control_1pAZ | # | with 1pAZ, no laser (control) |
| 1pAZ_Control_BR1_L#.mzML | Sample_no1pAZ | # | without 1pAZ, laser (FPOP) |
| 1pAZ_Control_BR1_NL#.mzML | Control_no1pAZ | # | without 1pAZ, no laser (control) |

Note that in the file names, *1pAZ_Control* means the samples without the 1pAZ enhancer, while *L* and *NL* mean laser (FPOP) and no laser.

FragPipe can read Thermo .raw files directly. Alternatively, convert them to mzML with MSConvert using the [recommended parameters](https://fragpipe.nesvilab.org/docs/tutorial_convert.html), as was done for this tutorial.
A protein sequence database is also needed: this tutorial used the *C. elegans* reference proteome (UniProt UP000001940) with decoys and common contaminants added, which can be downloaded from the **Database** tab
(see [Specify a protein sequence database](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#specify-a-protein-sequence-database)).

## Load the data and the FPOP workflow
Follow the [FragPipe tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html) for FragPipe configuration and the general steps of loading data and selecting a workflow. On the **Workflow** tab:

1. Select the **FPOP** workflow from the dropdown menu. Loading a workflow sets the parameters of every tab to good base settings for an FPOP analysis, but individual parameters may need to be updated for your data (described in the sections below).
2. Add the 12 files (drag and drop, **Add files**, or **Add folder recursively**).
3. Set the Experiment and Bioreplicate of each file as in the table above. The quantitative results are reported for each experiment and bioreplicate (as *Experiment_Bioreplicate*, e.g. *Sample_1pAZ_1*), and FPOP-Reporter uses these names to find the FPOP and control samples for background subtraction, so choose names that make the two groups easy to tell apart.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-workflow-tab.png)

## Search settings in MSFragger
The FPOP workflow has been optimized for the tutorial dataset, but you are encouraged to check the parameters for your own data, in particular the enzyme (default: stricttrypsin), the mass tolerances, and any oxidation modifications you expect that are not already searched.
For a full explanation of all parameters, see the [MSFragger parameter page](https://github.com/Nesvilab/MSFragger/wiki/Setting-the-Parameters).

**Variable modifications** (in the **Modifications** card): the most common FPOP modification, oxidation (+15.9949) of M, F, H, I, L, V, W, and Y, is searched as a variable modification, together with protein N-terminal acetylation (+42.0106). Up to 3 variable modifications are allowed per peptide.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-msfragger-modifications.png)

**Mass offsets** (in the **Advanced options** card): the less common FPOP modifications are searched as mass offsets. Since a peptide can carry only one mass offset, the hybrid search considers a peptide with up to 3 variable oxidations and one of the other FPOP modifications.
The summary under **Mass offsets and labile modifications** shows how many offsets are searched and on how many sites. The FPOP workflow also sets these options in the same card:

* **Report mass shift as a variable mod**: *Yes, remove delta mass*. A PSM matched with a mass offset reports the offset as a modification at its localized site in the Assigned Modifications column (and removes it from the Delta Mass), so the quantification tools and FPOP-Reporter can use it like any other modification.
* **Localize mass shift (LOS)**: checked, so that MSFragger localizes each mass offset to a residue.
* **Delta mass exclude range**: delta masses within this range are not localized. The FPOP workflow uses a very narrow range, (-0.00001, 0.00001), which excludes only the zero offset (unmodified peptides), so that every FPOP mass offset is localized.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-msfragger-mass-offsets.png)

Click **Edit mass offsets...** to see and edit the offsets in a table, where each row is a mass with the residues (*Sites*) it is allowed on:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-mass-offsets-editor.png)

The FPOP workflow searches these modifications:

| Mass (Da) | Residues | FPOP modification |
|---|---|---|
| +15.9949 | M F H I L V W Y as a variable modification, and any residue except C as a mass offset | Oxidation (+O) |
| +31.9898 | F M W Y | Dioxidation (+2O) |
| +47.9847 | F W Y | Trioxidation (+3O) |
| +13.9793 | E I K L P Q R V | Oxidation to carbonyl |
| -43.0534 | R | Arg deguanidination |
| -22.0320 | H | His to Asp |
| -23.0160 | H | His to Asn |
| -10.0320 | H | His -10 Da |
| +4.9735 | H | His +5 Da |
| -30.0106 | D E | Decarboxylation |
| -27.9949 | D E | Loss of CO |
| -43.9898 | D E | Loss of CO<sub>2</sub> |
| -41.0266, -25.0317, -9.0368 | C | Cys oxidation (+O, +2O, +3O) |

The +15.9949 mass offset allows one more oxidation, on any residue, in addition to the variable oxidations.
The cysteine offsets are written relative to the fixed carbamidomethylation of C (+57.02146): for example, -41.0266 is an oxidized cysteine that was not carbamidomethylated (15.9949 - 57.02146).

To add a modification, click **Add row** (or **Paste masses...**) and enter its mass and the residues it can occur on. Each additional offset increases the search time, so only add modifications that are expected in your data.
Use **Save...** and **Load...** to reuse a set of offsets. The editor checks the table as you edit and explains any problems below it; click the **?** button for a complete description.
**If you change the FPOP modifications, also update the FPOP modifications in FPOP-Reporter** (see [below](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#extent-of-modification-with-fpop-reporter)), so that the new modifications are counted in the EOM.

## Validation and group-based FDR
PSM validation (PeptideProphet), protein inference (ProteinProphet), and FDR filtering (Philosopher) are set up on the **Validation** tab.
The FDR levels (1% PSM, ion, peptide, and protein FDR by default) are set with the **FDR** boxes of the **FDR filter and report** card.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-validation-tab.png)

Because there are many more unmodified than modified peptides (see [Expected results](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#expected-results)), a single global FDR threshold would not be appropriate for both.
The FPOP workflow therefore uses group-based FDR: **Group FDR** is set to **Modifications**, and the field at the end of its row lists the common modifications, `M:15.9949,n:42.0106`. The PSMs are divided into 3 groups, each filtered to the FDR set above:

1. unmodified peptides,
2. peptides with only the common modifications: by default, the artifacts methionine oxidation (`M:15.9949`) and N-terminal acetylation (`n:42.0106`),
3. peptides with any other (rare) modification, which includes the FPOP modifications.

This allows the FPOP modifications to be FDR controlled separately from peptides with very common modifications that have a smaller search space.
If a modification is very frequent in your data (present in more than 5-10% of the PSMs), or is present at much higher levels than the FPOP modifications, it should likely be counted as common too:
click **Choose mods...**, and move it from the **Rare** list to the **Common** list. A modification can be common on one residue and rare on others, as the oxidation of M is here (see [Group by modifications](https://fragpipe.nesvilab.org/docs/tutorial_group_fdr.html#group-by-modifications)).
N-terminal acetylation is common in the FPOP workflow due to its moderate abundance and relatively limited expansion of the search space.
See the **[publication](https://doi.org/10.1021/acs.analchem.3c02388)** for more details on group-based FDR.

## Site localization with PTMProphet-rs (optional)
MSFragger places each FPOP modification on the best site it finds in the spectrum, but there may not be enough evidence in every spectrum to tell neighboring sites apart.
For site-level analyses, check **PTM site localization** on the Validation tab (it is off in the FPOP workflow) to run **PTMProphet-rs**, which reports a localization probability for every possible site of each modification.
The modifications to localize are filled in automatically from the variable modifications and mass offsets on the MSFragger tab, so the default settings do not need to be changed for FPOP; check **Override defaults** only to change PTMProphet-rs's own options.
**Mods affecting cleavage** sets whether a modification can be placed on the K or R where trypsin cut the peptide: by default (*Block unless confident (soft)*), only with a probability of 0.9 or more.
PTMProphet-rs was enabled for this tutorial.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-ptmprophet-rs-card.png)

The localization probabilities are written to the PSM table (see [FPOP modifications in the PSM table](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#fpop-modifications-in-the-psm-table)), and FPOP-Reporter can use them to report only confidently localized sites (**Min site probability**, below).

## Quantification
Quantification is set up on the **Quant** tab, as for other FragPipe workflows. FPOP-Reporter computes the EOM from the quantities of the modified and unmodified forms of each peptide, so **quantification is required for the EOM tables**.

- **Label-free (IonQuant)**: the FPOP workflow uses IonQuant with match-between-runs (MBR), which reduces the number of missing values. See the [LFQ tutorial](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html) for details.

  ![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-ionquant-card.png)

- **TMT (TMT-Integrator)**: for TMT-labeled FPOP samples, add the TMT label modifications on the MSFragger tab and check **Run TMT-Integrator**, as in the built-in TMT workflows. See the [TMT tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html) for the TMT-Integrator settings and annotation files.
- **DIA**: keep the FPOP search settings, then, as in the DIA-EmpLib workflow, build a spectral library from the search (**Library Builder** tab) and quantify the DIA runs with FragDIA (Quant tab) in place of IonQuant. See the [DIA tutorial](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html) for details.

FPOP-Reporter detects the type of quantification from the quant tool that is enabled (TMT-Integrator for TMT, FragDIA for DIA, otherwise IonQuant for label-free), so no change is needed on the Special Reports tab.

## Extent of modification with FPOP-Reporter
**FPOP-Reporter** computes the extent of modification (EOM) of every peptide and of every modified site, in every sample:

```
EOM = intensity of the FPOP-modified forms / (intensity of the modified + unmodified forms)
```

At the **peptide level**, all forms of a peptide sequence (every combination of modifications and charge states) are grouped together, and any form carrying an FPOP modification counts as modified. Peptides with missed cleavages are reported separately.
At the **site level**, each residue where an FPOP modification was found is reported, and every form of every peptide covering that residue (including peptides with missed cleavages) is used: the forms modified at that residue are the modified ones, and all other forms are the unmodified ones.
Non-FPOP modifications, such as carbamidomethylation, are not counted as modified.

FPOP-Reporter runs after the quantification tools have finished, and is set up in the **FPOP report generation (FPOP-Reporter)** card on the **FPOP** sub-tab of the **Special Reports** tab. It is enabled in the FPOP workflow.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-reporter-card.png)

**General**
- **FPOP modifications**: which modifications count as FPOP labels.
  - *Hydroxyl radical (OH)* (default): a built-in list of hydroxyl radical modifications, which includes all of the FPOP modifications searched by the FPOP workflow (see the [table above](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#search-settings-in-msfragger)).
  - *Trifluoromethyl (TFM)*: +67.98739 on every residue except C and P, and +10.965925 on C (where it takes the place of the fixed carbamidomethylation), for trifluoromethyl radical (•CF<sub>3</sub>) labeling. The search must also include this modification with these masses (add it on the MSFragger tab).
  - *Hydroxyl radical + TFM*: both labels, for samples labeled with both chemistries. Each is reported separately, in its own set of columns (prefixed *OH* and *TFM*).
  - *Custom*: the modifications listed in **Custom modifications**.
- **Custom modifications** (used with *Custom* only): the FPOP modifications as `mass@residues`, separated by commas, e.g. `15.9949@MWYFHILV,-30.0106@DE` (`@*` allows any residue). This can also be the path of a file with one `mass@residues` per line, or a list in the format of the [custom modifications](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html#custom-modifications) of FragCast, e.g. `CF3@*,C(1)F(3),,67.98739`.
  To report several labels separately, separate them with `;` and optionally name each one, e.g. `OH=hydroxyl-radical;CF3=67.98739@*`.
- **Report metric**: *Extent of modification (EOM)* (default), or *Proportion unmodified (1 - EOM)*.

**Site localization filtering** (all quantification types)
- **Min site probability**: the minimum localization probability for a modification to be counted at a site, e.g. 0.75. A modification below this probability is counted as unmodified for that site. 0 (default) turns the filter off. Requires PTMProphet-rs (or, for DIA, FragDIA's site localization) and only affects the site table.
- **Runs must agree**: how the probabilities of the same modification in different runs are combined: the best run (*Any run*, default), every run (*All runs*), each run on its own (*Per-run*), or at least a **Fraction** of the runs (*Fraction of runs*).
- **Unlocalized modifications**: whether modifications without a localization probability are counted (*Include*, default) or not (*Exclude*).

**LFQ options**
- **Top N observations**: sum only the N most intense observations of each precursor. 0 (default) sums all observations. IonQuant reports a single row per ion, so this only changes the results when a precursor has several observations, such as several PSMs.
- **Charge states**: sum all charge states of each precursor (default), or use only its most intense charge state.

**TMT options**
- **Min PSM probability**, **Min purity**, and **Min channel intensity**: filters for the PSMs and reporter ion intensities that are used. 0 (default) applies no filter.

**Background subtraction (optional)**  
FPOP labeling has to be compared to the oxidation already present without irradiation. To subtract this background, enter the names of the FPOP samples in **Sample labels** and of the control (no laser) samples in **Background labels**,
for example *Sample_1pAZ* and *Control_1pAZ* for the 1pAZ samples of this tutorial. Each label is matched to the sample names (*Experiment_Bioreplicate*, or the TMT channel or DIA run names) exactly, or else as part of a name, so *Sample_1pAZ* selects *Sample_1pAZ_1*, *Sample_1pAZ_2*, and *Sample_1pAZ_3*. Several labels can be separated by commas.
The tables then also report the pooled EOM of the sample and background groups and their difference (*Subtracted EOM*). Leave both empty for no background subtraction.
- **Subtract only these mod sets**: when several labels are reported (e.g., *Hydroxyl radical + TFM*), subtract the background only from these (e.g., *OH*). Leave empty to subtract it from all.

**Advanced Options**: additional FPOP-Reporter command-line options, which override the settings above.

The EOM tables are written to the `fpop-reports` folder of the output folder, described in [EOM tables](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#eom-tables).

## Set the output location and run
On the **Run** tab, choose a folder for the output files. To view the results in FragViz on another computer or to share them, check **Save FragViz project** (and **Include raw data** to embed the spectra; see [FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#visualizing-results-in-fragviz)).
Then click **RUN** and wait for the analysis to finish. When the run is finished, 'ALL JOBS DONE' will be printed at the end of the text in the console, and FragPipe writes a PDF summary of the run (fragpipe-report.pdf) to the output folder.
For general instructions on running a FragPipe workflow, see [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-run-tab.png)

## Examine the results
To understand FragPipe outputs in general, see [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).
The output folder holds a folder for each experiment with its psm.tsv table, the combined quantification tables (e.g., combined_modified_peptide.tsv), and the `fpop-reports` folder with the EOM tables.

### Visualizing results in FragViz
**FragViz** is an interactive viewer for FragPipe results that replaces the FragPipe-PDV viewer of earlier versions. To open the results of the current run, click **Open FragViz** on the **Downstream** tab
(this opens the output folder set on the Run tab), or click the FragViz logo of a finished run in the run queue on the Run tab. To view results from an earlier analysis, set the output folder on the Run tab to that folder first, or use **File ▸ Open Result Folder…** in FragViz.
For an overview of FragViz, see [Viewing results with FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html), and for a complete guide, **Help ▸ Tutorial & guide** in FragViz.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-downstream-fragviz.png)

The **FPOP** tab of FragViz shows the EOM tables of FPOP-Reporter together with the evidence behind them:

1. **Samples and conditions**, at the top, lists the samples and the condition (experiment) each one belongs to. Uncheck **Use** to leave a sample out of the charts.
2. Select a peptide in the **Peptide EOM** table. The **Protein coverage** map draws every peptide of its protein colored by EOM, with the FPOP sites marked above their residues, and the chart below it plots the EOM of the peptide in every sample.
3. The **Site EOM** table lists the modified sites of the selected peptide (click **All** to list every site). Select a site to plot its EOM in every sample.
4. Check **Combine replicates** to plot one bar per condition (the mean of its replicates, with the standard deviation and CV). With background subtraction, the pooled Sample, Background, and Subtracted EOM are drawn next to the samples.
5. Select a PSM in the **PSMs** list to see its annotated spectrum and its MS1 chromatogram, with the FPOP modification marked on the peptide sequence.

In the example below, the eft-3 peptide NMITGTSQADCAVLVVACGTGEFEAGISK was found with the search box of the **Peptide EOM** table, and its site D110 (decarboxylation, -30.0106) was selected in the **Site EOM** table.
With **Combine replicates** checked, the site chart shows that this site is more modified in the FPOP (laser) samples of both groups than in their no-laser controls, with the pooled Sample, Background, and Subtracted EOM of the 1pAZ samples at right.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-fragviz-fpop-tab.png)

Below the charts, the **PSMs** list shows the PSMs with an FPOP modification at the selected site (or, for a peptide, all of its PSMs). Selecting one shows its MS1 chromatogram and its annotated spectrum, with the modified residues highlighted in the sequence:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fpop-fragviz-evidence.png)

Note that FragViz names each sample by a shortened form of its raw file name, and shows its experiment as the condition. In this dataset, *sample_L1* is 1pAZ_sample_BR1_L1 (condition Sample_1pAZ), while *Control_L1* is 1pAZ_Control_BR1_L1, an FPOP sample without 1pAZ (condition Sample_no1pAZ).
The short names can be edited in the **Experiment design** table of the Summary tab.

The other tabs of FragViz work the same as for any FragPipe result: the **Results** tab lists the proteins, peptides, and PSMs (with their spectra), the **Summary** tab gives an overview of the run's identifications and quality metrics, and the **Analyst** tab can run a statistical comparison of the EOM between conditions.

### FPOP modifications in the PSM table
In the FPOP workflow, both the variable modifications and the mass offsets are reported as modifications. To see whether a PSM contains an FPOP modification, look at the **Assigned Modifications** column of psm.tsv, or the **Modified Peptide** column. These modifications are also carried into the quantification tables (e.g., combined_modified_peptide.tsv).

With PTMProphet-rs enabled, psm.tsv also has two columns for each modification (named by its residues and mass, e.g. *DE:-30.0106*): the localization probability of every possible site in the peptide, and the probability of the best site (**Best Localization**).
For example, the PSM of the FragViz example above (scan 51489 of 1pAZ_sample_BR1_L1) has these values:

| Column | Value |
|---|---|
| Modified Peptide | NMITG[73]T[117]SQAD[85]C[160]AVLVVAC[160]GTGEFEAGISK |
| Assigned Modifications | 10D(-30.0106),11C(57.0215),18C(57.0215),5G(15.9949),6T(15.9949) |
| DE:-30.0106 | NMITGTSQAD(0.7272)CAVLVVACGTGE(0.1482)FE(0.1246)AGISK |
| DE:-30.0106 Best Localization | 0.727 |
| MFHILVWYGASTRKPDEQN:15.9949 Best Localization | 0.194 |

The decarboxylation is most likely on D10 of the peptide (D110 of the protein), while the two oxidations could be on any of several residues: Assigned Modifications places them on G5 and T6, but their best localization probability is only 0.194.
Use **Min site probability** in FPOP-Reporter to count only confidently localized modifications in the site table. With a threshold of 0.75, the site table of this tutorial has 2120 sites instead of 8007. Site D110 is still reported, but only from the 4 of its 8 modified forms that were localized at D110 with a probability of at least 0.75 in at least one run.

### EOM tables
FPOP-Reporter writes two tables to the `fpop-reports` folder, which can be opened in Excel or any other spreadsheet program, or browsed on the FPOP tab of FragViz:

- **fpop_eom_peptides.tsv**: one row per peptide sequence, with its protein, its position in the protein (**Start**, **End**), the charge states observed (**Charges**), and the FPOP and other modifications found on it (**FPOP Mods**, **Other Mods**).
- **fpop_eom_sites.tsv**: one row per modified residue, named by protein and position in the **Index** column (e.g. `P02790_M12`), with the residue and its **Protein Position**, the FPOP modifications found at that residue (**FPOP Mods**), and the peptides that cover it (**Peptides**) or are modified at it (**Modified Peptides**).

Both tables then report, for every sample (*Experiment_Bioreplicate* for label-free data, the channel for TMT, or the run for DIA):

| Column | Description |
|---|---|
| Modified Forms, Unmodified Forms | Number of distinct modified and unmodified forms (modified sequence and charge) of the peptide or site |
| Modified Observations, Unmodified Observations | Number of rows of the quantification table behind those forms (ions for label-free data, PSMs for TMT, precursors for DIA) |
| *sample* EOM | Extent of modification in that sample |
| *sample* Modified Intensity, *sample* Unmodified Intensity | The summed intensities the EOM was computed from |
| Sample EOM, Background EOM, Subtracted EOM | With background subtraction only: the EOM of all sample runs and of all background runs (summing their intensities before taking the ratio), and their difference |
| Sample/Background Modified/Unmodified Intensity | With background subtraction only: the summed intensities of the sample and background groups |

A few things to keep in mind when reading the EOM values:
- **Check the intensities behind an EOM.** An EOM of 0 means either that no modified form was found in that sample, or that the peptide had no quantity at all in that sample; the two are told apart by the Unmodified Intensity column (0 if the peptide was not quantified). Similarly, an EOM of 1 means that no unmodified form was quantified, which should be treated with caution.
- **Subtracted EOM can be negative**, meaning that the control was more oxidized than the sample for that peptide or site.
- Most EOM values are small (often well below 0.1), so compare the EOM of the same peptide or site between conditions rather than between peptides.
- A peptide modified at two sites counts toward the EOM of both sites, so the site EOMs of a peptide do not necessarily add up to its peptide EOM.
- When several labels are reported (e.g., *Hydroxyl radical + TFM*), each label has its own set of quantitative columns, prefixed with the label name (e.g., *OH Sample EOM*, *TFM Sample EOM*).
- With *Proportion unmodified (1 - EOM)* as the **Report metric**, the EOM columns are named *Unmodified Fraction* instead.

## Expected results
The table below shows the number of PSMs (summed over the 12 psm.tsv files) expected for this small tutorial dataset, divided into the 3 groups used for group-based FDR:

| PSMs | Number | % |
|---|---|---|
| Total | 336,106 | 100 |
| Unmodified (fixed carbamidomethylation only) | 305,235 | 90.8 |
| Methionine oxidation and/or N-terminal acetylation only | 18,673 | 5.6 |
| Other modifications (FPOP) | 12,198 | 3.6 |

The FPOP-modified PSMs carry mostly oxidation (+15.9949) of residues other than methionine, followed by decarboxylation (-30.0106), oxidation to carbonyl (+13.9793), and the His +5 Da modification (+4.9735).
The search is slower than a typical closed search, because every spectrum is searched with all 15 mass offsets: MSFragger took about 2 hours for the 12 files on a 16-core workstation.

FPOP-Reporter reported 34,606 peptides in fpop_eom_peptides.tsv and 8,007 sites in fpop_eom_sites.tsv. For example, the site D110 of eft-3 (from the FragViz example above) has these values in fpop_eom_sites.tsv, with background subtraction of the 1pAZ samples:

| Column | Value |
|---|---|
| Index | P53013_D110 |
| FPOP Mods | D(-30.0106) |
| Modified Forms, Unmodified Forms | 8, 13 |
| Sample_1pAZ_1, \_2, \_3 EOM | 0.131, 0.000, 0.066 |
| Control_1pAZ_1, \_2, \_3 EOM | 0.018, 0.034, 0.000 |
| Sample EOM, Background EOM, Subtracted EOM | 0.067, 0.017, 0.050 |

The EOM of 0 in Sample_1pAZ_2 and Control_1pAZ_3 means that no modified form was quantified in those samples: their Unmodified Intensity is not 0.
In this small subset, the background oxidation of many peptides and sites is about as high as their FPOP labeling, so their Subtracted EOM is close to 0 or negative.
It is recommended to repeat this tutorial with the whole dataset and compare to the results in the **[publication](https://doi.org/10.1021/acs.analchem.3c02388)**.

###### **NOTE**: Tutorial results were produced using FragPipe 25.0 (build 11) with MSFragger 4.5-rc25, Philosopher 5.1.3-RC17, PTMProphet-rs 0.1.3, IonQuant 1.16.2, FPOP-Reporter 0.2.1, and FragViz 0.5.4. Results with other versions may differ slightly.
