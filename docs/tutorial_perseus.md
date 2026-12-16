# Analyzing FragPipe results in Perseus

[Perseus](https://maxquant.org/perseus/) is a Windows program for the statistical analysis of quantitative proteomics tables. It transforms, filters, and imputes the values of a table, tests for differences between groups of samples, and plots the results.
This tutorial shows how to load the protein table of a FragPipe label-free analysis, `combined_protein.tsv`, into Perseus, and outlines a comparison of two groups of samples.
The examples use the results of the [label-free quantification tutorial](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html), with six samples: IDHmut_1 to IDHmut_3, and IDHwt_4 to IDHwt_6.

The same kind of analysis can also be run without leaving FragPipe, on the **Analyst** tab of FragViz, or in FragPipe-Analyst (see [Differential analysis](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#differential-analysis) in the label-free quantification tutorial).

## Choose a FragPipe table
Perseus reads tab-separated tables, such as the reports of FragPipe. In the reports that compare samples, each sample has its own columns, named after its experiment folder (such as *IDHmut_1*):

| Data | FragPipe table | Columns with the quantities |
|---|---|---|
| Label-free, proteins | `combined_protein.tsv`, in the output folder | `[experiment] MaxLFQ Intensity` (if **Add MaxLFQ** was checked on the Quant tab), or `[experiment] Intensity` |
| Label-free, peptides | `combined_peptide.tsv` and `combined_modified_peptide.tsv`, in the output folder | `[experiment] MaxLFQ Intensity` or `[experiment] Intensity` |
| TMT and iTRAQ | The TMT-Integrator reports, in the `tmt-report` folder, such as `abundance_protein_MD.tsv` | The sample columns, named as in the annotation file |

The columns of each table are described in the [output files guide](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#combined_proteintsv).

## Install and open Perseus
1. Download Perseus from the [Perseus page of maxquant.org](https://maxquant.org/perseus/), and unzip `Perseus.zip`. Perseus needs 64-bit Windows 10 or 11 (or Windows Server 2016, 2019, or 2022) and .NET Framework 4.7.2 or later.
2. Double-click `Perseus.exe` in the Perseus folder.
3. On the **Matrix** tab, click the green arrow at the top left, in the *Load* group, to open the *Generic matrix upload* dialog.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/perseus_home.png)

The installation and the activities of Perseus are described in the [Perseus documentation](https://cox-labs.github.io/coxdocs/perseus_download_guide.html).

## Load combined_protein.tsv
In the *Generic matrix upload* dialog:

1. Click **Select**, and choose `combined_protein.tsv` in the FragPipe output folder. The columns of the table are listed on the left.
2. Select the *MaxLFQ Intensity* columns of the samples (here, *IDHmut_1 MaxLFQ Intensity* to *IDHwt_6 MaxLFQ Intensity*), and click the **>** button next to the **Main** box to move them there.
3. Move the columns that name the proteins, such as *Protein*, *Protein ID*, *Gene*, and *Description*, to the **Text** box in the same way. Columns of numbers that you want to keep, such as *Combined Total Peptides*, go to the **Numerical** box.
4. Click **OK**. The table is loaded as a new matrix.

The screenshot below is from an earlier version of this tutorial: it shows the *Razor Intensity* columns of an older version of FragPipe in the **Main** box. With FragPipe 25.0, use the *MaxLFQ Intensity* (or *Intensity*) columns instead.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/perseus_load-combined-protein.png)

In `combined_protein.tsv`, a protein that was not quantified in a sample has an intensity of 0. In the tutorial, 3717 of the 8186 proteins have a MaxLFQ intensity in all six samples, and 1523 have none.

## Compare two groups of samples
A comparison of two groups of samples typically uses the activities below, from the menus of the **Matrix** tab. Each processing step adds a new matrix, and the steps are drawn as a tree in the middle of the Perseus window.

1. **Basic > Transform**, with the default formula, `log2(x)`: log2-transforms the intensities. Intensities of 0 become missing values (NaN).
2. **Annot. rows > Categorical annotation rows**: adds a row that assigns each sample to its group (here, IDHmut or IDHwt).
3. **Filter rows > Filter rows based on valid values**: keeps the proteins with enough valid values. For example, *Min. number of values* 3 with the *Mode* **In at least one group** keeps the proteins quantified in all three samples of at least one group.
4. **Imputation > Replace missing values from normal distribution**: replaces the remaining missing values with random numbers drawn from a normal distribution that is narrower than that of the measured values, and shifted down from it.
5. **Tests > Two-sample tests**: tests each protein for a difference between the two groups (a t-test by default), adds the p-value and the difference of the means as new columns, and marks the significant proteins (at a permutation-based FDR of 0.05 by default).
6. **Misc. > Volcano plot**, in the *Analysis* part of the menus: plots the differences of the proteins between two groups against their p-values, with the significant proteins marked.

The screenshot below shows the matrix and the tree of such an analysis, made with an earlier version of FragPipe and Perseus 1.6.15.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/perseus_example-analysis.png)

Each activity and its parameters are described in the [Perseus documentation](https://cox-labs.github.io/coxdocs/perseus_activities.html).

## TMT data
TMT-Integrator writes its reports to the `tmt-report` folder of the output folder (see [TMT-Integrator reports](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#tmt-integrator-reports) in the TMT tutorial).
To load a report, such as `abundance_protein_MD.tsv` or `abundance_gene_MD.tsv`, move the columns of the samples (named as in the annotation file, such as *sample-01* to *sample-10*) to the **Main** box, and *Index*, *Gene*, *Protein*, and *Protein ID* to the **Text** box.
The values of these reports are log2 ratios, or log2 abundances, so skip the log2 transformation.
