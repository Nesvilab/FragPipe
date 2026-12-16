# Detailed mass offset search for histone PTMs (HiP-Frag)

This example shows a detailed mass offset (DMO) search for rare post-translational modifications (PTMs) of histones with HiP-Frag (histone PTM analysis with FragPipe), the method of [Vai et al. (2025)](https://doi.org/10.1016/j.mcpro.2025.101080).
Common histone modifications and the chemical derivatization of the samples are searched as variable modifications, while rare modifications are searched as mass offsets, each only on the residues given as its sites. Group FDR then filters unmodified peptides, peptides with common modifications, and peptides with rare modifications separately.
The built-in **HiP-Frag** workflow sets up the analysis, so this page shows how to load it and what its settings do. For mass offset searches in general, see the [mass offset tutorial](https://fragpipe.nesvilab.org/docs/tutorial_offset.html).

| Step | Tool | FragPipe tab |
|---|---|---|
| Search | **MSFragger**: common histone modifications as variable modifications, rare ones as mass offsets | MSFragger |
| Validation | **Percolator**, **ProteinProphet**, and **Philosopher**, with group FDR | Validation |
| Quantification | **IonQuant**: label-free quantification | Quant (DDA MS1) |
| Visualization | **FragViz**: interactive viewer for the results | Downstream |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **HiP-Frag is a built-in workflow**: choose it from the *Select a workflow* list instead of loading `histones-dmo-example.workflow` with **Custom**. It has the search, FDR, and quantification settings of that workflow, with two changes that give different results from it and from the analysis published in the paper. The common modifications of the group FDR now also include the labels on peptide N-termini (propionyl and phenyl isocyanate) and protein N-terminal acetylation, so a PSM with these labels and otherwise only common modifications is no longer filtered with the PSMs with rare modifications. IonQuant's **Intensity mode** is auto, as in the other built-in workflows, instead of apex.
> * **The mass offsets editor**: each mass offset now carries its own sites. See [The mass offsets editor](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#the-mass-offsets-editor).
> * **FDR filter and report** on the Validation tab has its own rows for the filter method, the FDR thresholds, and group FDR, and its *Filter* field is now named **Cmd line opts**. A workflow saved with an earlier version, such as `histones-dmo-example.workflow`, is converted when it is loaded: its `--sequential --prot 0.01 --mods ...` becomes **Method** Sequential, **Protein** FDR 0.01, and **Group FDR** Modifications with the listed modifications as the common ones. See [Group FDR and protein FDR](https://fragpipe.nesvilab.org/docs/tutorial_DMO_histones_example.html#group-fdr-and-protein-fdr).
> * **FragViz** replaces the FragPipe-PDV viewer.

## Example data and files
The data are from [Vai et al. (2025)](https://doi.org/10.1016/j.mcpro.2025.101080), ProteomeXchange dataset [PXD061934](https://proteomecentral.proteomexchange.org/cgi/GetDataset?ID=PXD061934), which can be downloaded from [PRIDE](https://www.ebi.ac.uk/pride/archive/projects/PXD061934). This example uses three of its raw files:
* QEP220103_RN_A2780_13.raw
* QEP220103_RN_A2780_14.raw
* QEP220103_RN_A2780_15.raw

Also download the protein database, [HumanHistones-contam-decoys.fasta](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/files/HumanHistones-contam-decoys.fasta) (use "save link as"), with the sequences of human histones, common contaminants, and decoys.

**Note:** FragPipe 24.0 and earlier do not include the HiP-Frag workflow. With them, download [histones-dmo-example.workflow](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/files/histones-dmo-example.workflow), the custom workflow with the settings of this analysis, and load it by choosing **Custom** from the *Select a workflow* list. Its group FDR does not count the labels on peptide N-termini (propionyl and phenyl isocyanate) or protein N-terminal acetylation as common modifications, so PSMs with these labels are filtered with the PSMs with rare modifications. To count them as common, as HiP-Frag does, add `,n:42.0106,n:56.0262,n:119.0371` to the end of the `--mods` list in the **Filter** field of **FDR filter and report** on the Validation tab.

This analysis differs in a few ways from the one published in the paper. To reproduce the published analysis exactly, use the workflow and FASTA files of the [ProteomeXchange dataset](https://proteomecentral.proteomexchange.org/cgi/GetDataset?ID=PXD061934).

## Set up the analysis
FragPipe 25.0 includes all the tools this analysis needs (see [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html)). On the **Workflow** tab:

1. Choose **HiP-Frag** from the *Select a workflow* list. It is loaded at once, and its description is shown below the list.
2. Add the three .raw files with **Add files**, or drag and drop them onto the file table. Check that their data type is DDA.
3. Assign experiments and bioreplicates: select the three files, click **Custom** next to *Set experiments* and enter `A2780`, then click **Consecutive** next to *Set bioreplicates*. Experiments are needed for the reports of label-free quantification, but not for a qualitative PTM search.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dmo-histones-workflow-tab.png)

Then, on the **Database** tab, click **Browse** and select `HumanHistones-contam-decoys.fasta`. Its decoys are marked with `rev_`, the **Decoy protein prefix**.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dmo-histones-database-tab.png)

## The workflow's settings
The workflow is set up for this analysis, so nothing needs to be changed to run it. For your own data, these are the settings to review.

### Modifications
On the **MSFragger** tab, the variable modifications are the common histone modifications, such as acetylation and methylation of lysine, and the chemical labels added in sample preparation, such as the propionylation of lysines and peptide N-termini (+56.0262).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dmo-histones-modifications.png)

### Mass offsets
The rare modifications are searched as 20 mass offsets, each on its own sites, for example formylation (27.9949) of K, S, and T, or phosphorylation (79.96633) of S, T, and Y. To see or change them, click **Edit mass offsets...** in the **Mass offsets and labile modifications** section of the MSFragger **Advanced options**. This opens the mass offsets editor (see [The mass offsets editor](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#the-mass-offsets-editor)):

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dmo-histones-mass-offsets-editor.png)

In the **Open search** section of the Advanced options, **Report mass shift as a variable mod** is set to **Yes, remove delta mass**, so the offsets are reported with the variable modifications, in the *Assigned Modifications* column, and are quantified like them (see [Options for reporting mass offsets](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#options-for-reporting-mass-offsets)). **Localize mass shift (LOS)** localizes each offset to a site of the peptide.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dmo-histones-advanced.png)

### Group FDR and protein FDR
On the **Validation** tab, **Group FDR** in **FDR filter and report** is set to **Modifications**, and the field at the end of its row lists the common modifications, such as methionine oxidation, the acetylation, methylation, and propionylation of lysine, and the labels on peptide N-termini (propionyl and phenyl isocyanate). Philosopher then filters three groups of PSMs separately: unmodified PSMs, PSMs with only the common modifications, and PSMs with any other modification, such as the rare modifications searched as mass offsets. To see or change which modifications count as common, click **Choose mods...**, which splits the variable modifications and mass offsets of the MSFragger tab between Common and Rare. See [Group by modifications](https://fragpipe.nesvilab.org/docs/tutorial_group_fdr.html#group-by-modifications).

Group FDR filters with the Sequential method only, so **Method** is Sequential and greyed out. The **FDR** row filters PSMs, ions, peptides, and proteins at 1% FDR (0.01), and **Cmd line opts** is empty.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dmo-histones-validation.png)

### Quantification
On the **DDA MS1** sub-tab of the **Quant** tab, IonQuant quantifies the peptides in each run (label-free, with **Add MaxLFQ**). **Match between runs (MBR)** is off: check it to transfer identifications between the runs and reduce missing values.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dmo-histones-quant-tab.png)

To view the results in Skyline, or to quantify them there, check **Skyline** on the **Skyline** tab (see the [Skyline tutorial](https://fragpipe.nesvilab.org/docs/tutorial_skyline.html)).

## Run the analysis
On the **Run** tab, set the **Output dir** to a new folder for the results, and click **RUN**. The console shows the progress of each step.

## Examine the results
The output folder holds a folder of reports for each run (A2780_1, A2780_2, and A2780_3) and the combined reports of label-free quantification (see the [guide to FragPipe results](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html)):
* **combined_modified_peptide.tsv** has the intensity of each modified peptide in each run (see [its columns](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#combined_modified_peptidetsv)).
* **psm.tsv**, in the folder of each run, has the match and score information of each PSM. The rare modifications are in the **Assigned Modifications** column with the common ones, and the **MSFragger Localization** column shows the site each offset was localized to in lower case.
* **FragViz** shows the annotated spectrum of each PSM: click **Open FragViz** on the **Downstream** tab (see [Examine the results](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#examine-the-results) in the mass offset tutorial).

The three runs are replicates of one condition, so a differential analysis is not useful here. For experiments that compare conditions, see [Differential analysis](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#differential-analysis) in the label-free quantification tutorial.

## Key reference
Vai, A., Noberini, R., Graziadei, A., Polasky, D. A., Yu, F., Nesvizhskii, A. I., & Bonaldi, T. (2025). [Breaking Boundaries in Histone Modification MS-Based Detection: A Tailored Search Strategy for Unrestricted Identification of Novel Epigenetic Marks](https://doi.org/10.1016/j.mcpro.2025.101080). Molecular & Cellular Proteomics, 24(11), 101080.
