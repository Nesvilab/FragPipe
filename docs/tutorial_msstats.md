# Statistical analysis with MSstats

[MSstats](https://msstats.org/) is an R package, distributed by [Bioconductor](https://bioconductor.org/packages/release/bioc/html/MSstats.html), that finds the proteins whose abundance differs between conditions.
In label-free DDA analyses, IonQuant writes the input file of MSstats, `msstats.csv`, to the output folder of every run whose spectral files have experiments. FragPipe can also write MSstats input for DIA and TMT data.
This tutorial shows how to describe the design of the experiment in FragPipe, so that `msstats.csv` names the conditions and replicates correctly, and how to analyze the file with MSstats in R.
The examples use the results of the [label-free quantification tutorial](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html): six samples from two conditions, IDHmut (IDHmut_1 to IDHmut_3) and IDHwt (IDHwt_4 to IDHwt_6).

| Step | Tool | FragPipe tab |
|---|---|---|
| Annotation of the samples | Experiment and bioreplicate of each spectral file | Workflow |
| MSstats input | **IonQuant** writes `msstats.csv` | Quant (DDA MS1) |
| Statistical analysis | **MSstats**, in R | None (outside FragPipe) |

To compare the conditions without R, use the **Analyst** tab of FragViz, or FragPipe-Analyst, as shown in the [label-free quantification tutorial](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#differential-analysis).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **The Quant tab**: the TMT-Integrator settings, with **Generate MSstats files (using Philosopher)**, are now on the **DDA Isobaric** sub-tab of the **Quant** tab (previously the *Quant (Isobaric)* tab).
> * **The MSstats options for DIA and TMT data are now unchecked** in all built-in workflows: check them when you need MSstats input for these data (see [MSstats input for DIA and TMT data](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html#msstats-input-for-dia-and-tmt-data)). The label-free `msstats.csv` is written as before.
> * `experiment_annotation.tsv`, the sample annotation for FragPipe-Analyst, now takes the conditions and replicates from the names of the experiment folders, as `msstats.csv` does (see [Annotate the samples](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html#annotate-the-samples)).

## Annotate the samples
MSstats needs the condition and the biological replicate of each run. IonQuant takes them from the **Experiment** and **Bioreplicate** columns of the file table on the **Workflow** tab:

* **Experiment**: the condition, such as `IDHmut` or `IDHwt`.
* **Bioreplicate**: the number of the biological replicate (the sample).

In the tutorial, the three IDHmut files are bioreplicates 1 to 3, and the three IDHwt files are bioreplicates 4 to 6:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-workflow-tab.png)

To fill in the table, select the files of one condition, click **Custom** next to *Set experiments*, and enter the name of the condition. Repeat this for each condition.
Then click **Consecutive** next to *Set bioreplicates*, which numbers the files from 1 in the order of the table, or double-click a cell of the table to edit it.

* **Do not reuse a bioreplicate number in another condition**, unless the samples come from the same subject. MSstats treats runs of different conditions with the same bioreplicate number as samples of one subject (a paired, or repeated-measures, design), such as the tumor and the normal tissue of one patient. For such a design, give the samples of each subject the same number in every condition. **Consecutive by experiment** numbers the files of each experiment from 1. See also [this note in the FragPipe tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#multi-experiment-report).
* **Set a bioreplicate for every file.** IonQuant reads the condition and bioreplicate from the name of the report folder of each run, `<experiment>_<bioreplicate>` (such as `IDHmut_1`). Without a bioreplicate, the folder is named after the experiment alone, and all the runs of the experiment become a single bioreplicate, which leaves MSstats no replicates to compare. An experiment name that ends in an underscore and a number, such as `day_7`, is then split too (condition `day`, bioreplicate 7).

## The msstats.csv file
IonQuant writes `msstats.csv` to the output folder in every label-free quantification run whose spectral files have experiments (see [Annotate the samples](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html#annotate-the-samples)). It needs no option, and the **DDA MS1** sub-tab of the **Quant** tab has none for it.

Each row holds the intensity of one peptide ion (a peptide, with its modifications, at one charge state) in one run, with the condition and bioreplicate of the run.
Every ion that was quantified in at least one run has a row for each run, with `NA` as the intensity in the runs where it was not found. Each ion is listed under a single protein (*ProteinName*).
For example, these are the six rows of the doubly charged ion of IQVLVEPDHFK, a peptide of galectin-3:

```
ProteinName,PeptideSequence,Protein.Start,Protein.End,PrecursorCharge,FragmentIon,ProductCharge,IsotopeLabelType,Condition,BioReplicate,Run,Intensity
sp|P17931|LEG3_HUMAN,IQVLVEPDHFK,200,210,2,NA,NA,L,IDHwt,4,20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample03,2.30104352E8
sp|P17931|LEG3_HUMAN,IQVLVEPDHFK,200,210,2,NA,NA,L,IDHwt,5,20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample06,2.53352736E8
sp|P17931|LEG3_HUMAN,IQVLVEPDHFK,200,210,2,NA,NA,L,IDHwt,6,20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample09,1.39555632E8
sp|P17931|LEG3_HUMAN,IQVLVEPDHFK,200,210,2,NA,NA,L,IDHmut,1,20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample11,2.7464228E7
sp|P17931|LEG3_HUMAN,IQVLVEPDHFK,200,210,2,NA,NA,L,IDHmut,2,20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample12,2.4527512E7
sp|P17931|LEG3_HUMAN,IQVLVEPDHFK,200,210,2,NA,NA,L,IDHmut,3,20170612_QEP8_JaBA_SA_LT01_V1_LC12_8_2FX2D1mS123fM2_sample13,3.4773568E7
```

In the tutorial, `msstats.csv` holds 115,908 peptide ions of 7,917 proteins, in 695,448 rows (six per ion), and 45% of the intensities are `NA`.
The columns are described in the [output files guide](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#msstatscsv).

## Install MSstats
MSstats runs in [R](https://www.r-project.org/). To install it, run the following in R (or RStudio):

```r
if (!requireNamespace("BiocManager", quietly = TRUE))
    install.packages("BiocManager")
BiocManager::install("MSstats")
```

## Analyze msstats.csv in R
The script below compares the IDHmut and IDHwt samples of the tutorial. For your own data, change the folder in `setwd` to the output folder of your FragPipe run, and the names of the conditions to the names of your experiments. MSstats writes its log files and plots to the same folder.

```r
library(MSstats)

# The FragPipe output folder, which holds msstats.csv
setwd("C:/path/to/fragpipe_output")

# Read msstats.csv, and convert it to the format of MSstats
raw <- data.table::fread("msstats.csv")
input <- FragPipetoMSstatsFormat(raw)

# Normalize the runs, summarize the peptide ions into protein abundances,
# and impute missing values (these settings are the defaults)
processed <- dataProcess(input,
                         normalization = "equalizeMedians",
                         summaryMethod = "TMP",
                         MBimpute = TRUE)

# Quality control plot of all the runs (a PDF file)
dataProcessPlots(processed, type = "QCPlot", which.Protein = "allonly")

# Compare IDHmut with IDHwt
comparison <- matrix(c(1, -1), nrow = 1,
                     dimnames = list("IDHmut vs IDHwt", c("IDHmut", "IDHwt")))
results <- groupComparison(contrast.matrix = comparison, data = processed)

# Save the results, and draw a volcano plot (VolcanoPlot.pdf)
write.csv(results$ComparisonResult, "msstats_comparison.csv", row.names = FALSE)
groupComparisonPlots(results$ComparisonResult, type = "VolcanoPlot")
```

The script runs these steps:

1. **FragPipetoMSstatsFormat** checks the data and prepares it for MSstats. By default, it removes the ions with only one or two measurements across the runs.
2. **dataProcess** log2-transforms the intensities, equalizes the median intensities of the runs (`normalization = "equalizeMedians"`), and summarizes the ions of each protein into one abundance per run by Tukey's median polish (`summaryMethod = "TMP"`). It treats the `NA` intensities of `msstats.csv` as values too low to be detected, and imputes them (`MBimpute = TRUE`).
3. **groupComparison** tests each protein for a difference between the conditions, as defined by the contrast matrix. The matrix has a row for each comparison, named after it, and a column for each condition, in alphabetical order: 1 for the condition in the numerator of the fold change, and -1 for the condition in the denominator. Here, a positive log2 fold change means that the protein is more abundant in IDHmut than in IDHwt. For more comparisons, add rows to the matrix.
4. **groupComparisonPlots** draws the volcano plot of the fold changes and adjusted p-values. With `type = "Heatmap"` or `type = "ComparisonPlot"`, it draws a heatmap of several comparisons, or the fold changes of each protein in all comparisons.

The results table, `msstats_comparison.csv`, has a row for each protein and comparison, with the log2 fold change (*log2FC*), its standard error (*SE*), the t statistic (*Tvalue*) and its degrees of freedom (*DF*), the p-value (*pvalue*), and the p-value adjusted for multiple testing by the Benjamini-Hochberg method (*adj.pvalue*).
The *issue* column reports problems, such as *oneConditionMissing* for a protein that was not measured in one of the two conditions (its log2FC is then Inf or -Inf).
The options of each function are described in the MSstats documentation, which can be found on its [Bioconductor page](https://bioconductor.org/packages/release/bioc/html/MSstats.html).

## Site-level analysis with MSstatsPTM
When the peptides carry modifications, IonQuant also writes `msstats_ptm.csv`, the input of [MSstatsPTM](https://bioconductor.org/packages/release/bioc/html/MSstatsPTM.html) for the analysis of modified sites.
It has the columns of `msstats.csv`, plus a column for each modification, named after its residues and mass, which shows the peptide with the sites of that modification marked.
In the tutorial, these columns are *C:57.0215* (carbamidomethylated cysteine) and *M:15.9949* (oxidized methionine), with values such as `AKIYEGSILEVDC(1)DILIPAASEK`.
For phosphorylation and other modifications whose sites have to be localized, use a workflow that localizes them, such as **LFQ-phospho**, which runs PTMProphet-rs.

In R, the `FragPipetoMSstatsPTMFormat` function of MSstatsPTM reads `msstats_ptm.csv` with `label_type = "LF"`, `protein_id_col = "ProteinName"`, `peptide_id_col = "PeptideSequence"`, and `mod_id_col` set to the name of the column of the modification to analyze.
See the MSstatsPTM documentation for the rest of the analysis.

## MSstats input for DIA and TMT data
For DIA and TMT data, FragPipe writes the MSstats input only when its option is checked. These options are unchecked in all built-in workflows.

| Data | Option | Files written | R package |
|---|---|---|---|
| Label-free DDA, quantified by IonQuant | None: always written | `msstats.csv` and `msstats_ptm.csv`, in the output folder | MSstats, MSstatsPTM |
| DIA | **Generate MSstats input**, where the DIA quantification tool offers it, on the **DIA** sub-tab of the **Quant** tab (see the [DIA tutorial](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html)) | `msstats.csv`, in the `dia-quant-output` folder | MSstats |
| TMT and iTRAQ, quantified by TMT-Integrator | **Generate MSstats files (using Philosopher)** on the **DDA Isobaric** sub-tab of the **Quant** tab, with **Philosopher** as the *Intensity extraction tool* | `MSstatsTMT_annotation.csv`, in the output folder, and `msstats.csv`, written by Philosopher (see below) | [MSstatsTMT](https://bioconductor.org/packages/release/bioc/html/MSstatsTMT.html) |

* **TMT**: the built-in TMT and iTRAQ workflows use IonQuant as the *Intensity extraction tool*, so select **Philosopher** before checking the option. With a single plex, Philosopher writes `msstats.csv` to the report folder of the plex (the output folder itself, if the plex has no experiment name); with several plexes, to the output folder. `MSstatsTMT_annotation.csv` lists the channels of each spectral file, with the sample names of the annotation files in its *BioReplicate* column. Its *Condition* column holds the conditions that FragPipe reads from the sample names, the same as in `experiment_annotation.tsv`: `WT` for `WT_2` or `plex1_WT_2`, and the whole name for a sample whose name has no underscore. Check this column, and correct it if needed, before reading both files with the `PhilosophertoMSstatsTMTFormat` function of MSstatsTMT.
