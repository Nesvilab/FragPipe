# Example Glycoproteomics Analysis with FragPipe

This example will show a complete glycoproteomics workflow analyzing a real dataset, from loading the data to glycoform-level differential analysis. The data is from the paper [*Integrated N-glycoproteomics Analysis of Human Saliva for Lung Cancer*](https://pubs.acs.org/doi/10.1021/acs.jproteome.1c00701), which can be referenced as a guide.
This example uses FragPipe 25.0 or newer. For details on any of the settings, see the [glyco settings tutorial](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html).

### Preparation
**Install FragPipe** if you have not done so already (instructions can be found [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-fragpipe))  

**Download the raw data** from ProteomeXchange (https://proteomecentral.proteomexchange.org/cgi/GetDataset?ID=PXD030670) or PRIDE (https://www.ebi.ac.uk/pride/archive/projects/PXD030670). These 6 raw files need to be downloaded:

  - HILIC-normal-Intact_glycopeptides-1.raw
  - HILIC-normal-Intact_glycopeptides-2.raw
  - HILIC-normal-Intact_glycopeptides-3.raw
  - HILIC-cancer-Intact_glycopeptides-1.raw
  - HILIC-cancer-Intact_glycopeptides-2.raw
  - HILIC-cancer-Intact_glycopeptides-3.raw

### Set up the FragPipe Run

1) **Load the glyco-N-HCD workflow** from the workflows menu at the top of the Workflow tab. This workflow performs the glyco search, glycan composition assignment with GlycoShepherd, label-free quantification with IonQuant, and glyco reports with GlycoReporter.
2) **Load the .raw files** to the Input LC-MS files table (using the **Add files** button) and set the experiments and bioreplicates as shown in the screenshot to distinguish the cancer and normal samples. These names are used as the sample names in the results: here, cancer_1 to cancer_3 and normal_1 to normal_3.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-workflow-tab.png)

3) **Load a protein FASTA** on the Database tab. You can use a previous human FASTA, or use the Download button to download a new one. If downloading, use the default settings (Human, reviewed sequences only, add decoys, and add common contaminants).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-database-tab.png)

4) (optional) Adjust any parameters. The default glyco-N-HCD parameters are a good starting point for this analysis, so nothing needs to be changed prior to running. However, for other analyses, common areas to adjust are listed below (see the [glyco settings tutorial](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html) for details):

   - Load a different glycan database on the Glyco tab (the workflow comes with a default set of human N-glycans).
   - Enable Match Between Runs (MBR) on the Quant tab. This will reduce the number of missing values in the output using the MBR algorithm.
   - Generate a Skyline document to view the results in a different way or to use for alternative quantification. To do so, check the "Skyline" box on the Skyline tab, and set the "Special modifications mode" to "N-glyco".
   - Change the ion types for a different activation method on the MSFragger tab. For example, if analyzing EThcD data, the fragment ion series should be b,y,c,z,Y instead of b,y,Y (or start from the glyco-N-Hybrid workflow).

5) **Run the Search** by going to the Run tab, setting the output directory (where the results will be saved), and clicking "RUN". To save the results as a FragViz project, check "Save FragViz project" before running. A PDF summary of the run (fragpipe-report.pdf) is written to the output directory at the end of every run. The progress of the search will be displayed as it proceeds. For the default parameters, the search should take about 5-15 minutes (depending on the speed of your computer).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-run-tab-fragviz.png)

### Analyze the Results
The results are written to the output directory:

 + **glycoreporter-output**: the glyco reports from GlycoReporter. Quantified glycoforms (peptide + glycan) are in **combined_glycoform.tsv**, glycosylation sites in **combined_glycosite.tsv**, and glycans in **combined_glycan.tsv**, with glycopeptide, glycoprotein, gene, and glycan type tables as well. Each table has the intensity, MaxLFQ intensity, and spectral count of each sample.
 + **psm.tsv** tables inside each experiment folder (cancer_1, cancer_2, ...) have all the match and score information for the peptide and glycan of each PSM, including the assigned glycan composition (Total Glycan Composition) and its score and q-value.
 + The IonQuant tables (e.g., **combined_modified_peptide.tsv** and **combined_protein.tsv**) have the peptide- and protein-level quantification, as in other FragPipe workflows.

**View the results in FragViz**: on the Downstream tab, click **Open FragViz** to open the results in FragViz.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-downstream-fragviz.png)

 + The **Summary** tab shows an overview of the run. The **Glyco results** section summarizes the glyco identifications: in our analysis, about 6,000 glycoPSMs, 160 glycopeptides, 140 glycosites, and 90 glycoproteins (exact numbers may differ slightly between versions), along with the glycan types, masses, and scores identified, and counts in each run.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-fragviz-summary.png)

 + The **Glyco** tab shows the glyco reports. Click a glycoprotein, such as PIGR (polymeric immunoglobulin receptor), to see its glycosites on its sequence (coverage map), and its glycosites, glycopeptides, and glycoforms in the tables below. Each glycosite's glycan type pie chart and occupancy show which glycans were found at that site. Selecting a glycoform shows its MS1 chromatogram over its annotated MS2 spectrum.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-fragviz-glyco-tab.png)

 + The **Results** tab shows the protein, modification site, peptide, and PSM tables of each experiment, with the annotated MS2 spectrum of the selected PSM. For glycoPSMs, Y ions (peptide + part of the glycan) are drawn with their glycan symbols, as in this oligomannose glycan, HexNAc(2)Hex(6), on the N391 glycosite of MPO (myeloperoxidase) (peptide ALLPFDNLHDDPCLLTNR, scan 15319 of cancer-1).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-fragviz-psm.png)

**Differential analysis of glycoforms**: to find glycoforms whose abundance differs between the cancer and normal samples, we will use the **Analyst** tab of FragViz. Since a glycoform's abundance also changes with the abundance of its protein, we will normalize each glycoform to its glycoprotein, so that the analysis finds changes in glycosylation rather than in protein abundance.

 + Go to the Analyst tab.
 + In the Setup card, set **Source** to "Glyco tab", **Table** to "Glyco · Glycoform", and **Normalize to** to "Glyco · Glycoprotein".
 + In the **Samples and conditions** card, check that the samples are assigned to the cancer and normal conditions, which are taken from the experiment names. If they are not, click **Auto-group**. Then click **Run analysis**, below the two cards.
 + The Volcano view shows the glycoforms that differ between the cancer and normal samples (here, 125 significant of 408 glycoforms tested). Click a glycoform in the Features table or the volcano plot to highlight it; the **Feature**, **PCA / MDS**, **Heatmap**, and other views show the selected glycoforms and the samples in other ways. Use the **Export...** button to save the results tables and figures.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-fragviz-analyst.png)

Protein-level plots, similar to figures S9 and S10 in the paper, can be made in the same way using the Results tab's protein table (or the combined_protein.tsv report file) as the source, or with [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/) in a web browser: click **Open FragPipe-Analyst** on the Downstream tab, set the mode to "LFQ", and upload the combined_protein.tsv and experiment_annotation.tsv files from your results folder.
