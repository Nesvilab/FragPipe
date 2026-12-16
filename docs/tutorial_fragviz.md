# Viewing results with FragViz

**FragViz** is the results viewer that comes with FragPipe, starting with FragPipe 25.0, where it replaces FragPipe-PDV. It opens a FragPipe output folder and shows the evidence behind the results: the identified proteins, peptides, and PSMs as linked tables, the annotated spectrum of each PSM, and the chromatograms of its precursor, read from the raw files. FragViz is a desktop program for Windows and Linux. Everything it needs, its help included, is built in, so it works without an internet connection.

This page gives a short overview of FragViz: what it shows, how to open it, and a few examples. FragViz documents itself in detail: see [FragViz's own documentation](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html#fragvizs-own-documentation).

## What FragViz shows
FragViz arranges a result in tabs. **Summary** and **Explore** are always there. **Glyco** and **FPOP** appear for glyco and FPOP searches, and the other tabs when the result holds what they show.

| Tab | What it shows |
|---|---|
| Summary | What was run, on which files and with which settings, how long each step took, and how many identifications came out, with quality plots |
| Results | The proteins, peptides, and PSMs as linked tables (and the modification sites, for a localization search), with the sequence coverage, the MS1 chromatogram, and the annotated spectrum of the selected PSM. The tab's name says which search they are from, e.g. *Results (DDA)*. For DIA data quantified with FragDIA, the tab appears only if DDA runs were searched too, as *DDA Library* |
| Glyco | GlycoReporter's glyco reports, from glycoproteins down to glycans, with intensities across samples, site occupancy, and the spectra of each glycoform |
| FPOP | FPOP-Reporter's extent of modification per peptide and per site, across samples |
| DIA Results | FragDIA's protein groups and precursors (and the modification sites, when FragDIA localized them), with their MS1 and fragment chromatograms and the spectral library mirror plot, and ion mobility views for timsTOF data |
| Analyst | Differential abundance, QC plots, and pathway enrichment |
| Explore | Peptides you name, traced in one raw file or in all of them; any scan annotated with a peptide you type; diagnostic ions looked up in every MS2 spectrum; how many of the PSMs show each backbone or labile ion |

Across the tabs:
* **The spectrum viewer** labels the matched fragment ions, including glycan, labile modification, and diagnostic ions, and plots their mass errors. It can mirror a spectrum against the predicted spectrum of its peptide, or against another peptide you type, and you can move or change a PSM's modifications to see how well another site or modification explains the spectrum. The result files never change.
* **Intensities and chromatograms across samples**: for any protein, peptide, or precursor, one click shows its values or chromatograms in every sample.
* **Panels in windows of their own**: the button with an arrow in the header of a panel, such as the spectrum or the sequence coverage, opens the panel in a window that you can move and resize.
* **Figures** can be exported as PNG or SVG (right-click a plot), and tables as TSV. **File ▸ Export Spectra (images)…** draws the annotated spectra of many PSMs at once.

FragViz also takes part in every FragPipe run, without a window:
* At the end of the run it writes `fragpipe-report.pdf`, a PDF summary of the run, to the output folder (see [Interpreting output files](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html)).
* With **Save FragViz project** checked on the **Run** tab, it packs the results into one `.fragviz` file (see [Share the results as a FragViz project](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html#share-the-results-as-a-fragviz-project)).
* With **Export matched fragments** checked on the **Run** tab, it writes the matched fragment ions of each PSM into the psm.tsv files.

## Opening results in FragViz
FragViz is installed with FragPipe (`tools/supporting/fragviz` in the FragPipe folder), and opens a result in several ways:

* **From FragPipe**: when a run has finished, click **Open FragViz** on the **Downstream** tab to open the output folder set on the **Run** tab, or click the FragViz logo of a finished run in the run queue on the **Run** tab.

  ![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/glyco-downstream-fragviz.png)

* **On its own**: on Windows, the FragPipe installer adds **FragViz (FragPipe 25.0)** to the Start menu (see [FragPipe setup](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html)). On the start screen, or in the **File** menu, choose **Open Result Folder** for a FragPipe output folder (the one holding psm.tsv), or **Open Project** for a saved project (a `.fragviz` file).

  <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragviz-start-screen.png" width="830"/>

* **From a command line**: `fragviz <output folder>` or `fragviz <project.fragviz>`.

FragViz loads the reports from the output folder, and reads spectra and chromatograms from the raw files: mzML (including the `_uncalibrated.mzML` that MSFragger writes beside a Thermo .raw file), mzBIN, or Bruker .d. It finds the raw files through the file list FragPipe saved with the results. If they have moved, a banner says so, and **File ▸ Relink Raw Data…** points FragViz at their new location. The tables work without the raw files.

On Linux, the FragViz window needs the WebKitGTK 4.1 libraries, which some distributions do not provide (see [Running FragPipe on Linux](https://fragpipe.nesvilab.org/docs/tutorial_linux.html#requirements)).

## Examples
The screenshots below show a label-free N-glycoproteomics analysis of five saliva runs from the [glycoproteomics example](https://fragpipe.nesvilab.org/docs/tutorial_glyco_example.html): two from cancer samples and three from normal samples.

### Check the spectrum of a PSM
On the **Results** tab, click a protein (1) to list its peptides (2), and a peptide to list its PSMs (3). For a search that localized modifications, as here, a **Sites** table between the proteins and peptides lists every modification site of the protein. Clicking a PSM shows the peptide's place in the protein sequence (4), the MS1 chromatogram of its precursor's isotopes (5, and in 3D in 6), and its annotated spectrum (7), with the fragment ladder above it and the mass errors below. The **Ions**, **Loss**, and **Charge** menus above the spectrum choose the ions to label, and **Ion table** lists them.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragviz-results-tab.png)

### Compare a peptide across samples
**⧉ samples** in the header of a table or a chromatogram compares the selection across all samples. In the header of the MS1 chromatogram, it opens the chromatogram of the precursor in every raw file, on one retention time axis. A dashed line marks where the peptide was identified in each file, and the table on the left gives its retention time and peak area there. A peak in a file without that line is an identification the search missed.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragviz-xic-samples.png)

### Find the proteins that differ between conditions
The **Analyst** tab compares the quantities of the result between conditions. In **Setup** (1), choose the report to analyze, such as the protein intensities, and the settings of the analysis. In **Samples and conditions** (2), group the samples into conditions (**Auto-group** groups cancer_1 and cancer_2 as cancer, for example). **Run analysis** fills the **Features** table (3) and the plots (4): volcano plot, PCA, correlation, heatmap, QC, and pathway enrichment. Select a protein in the table or on the volcano plot, then switch to the Results tab to see its peptides and spectra. See the [label-free quantification tutorial](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#differential-analysis) for an example.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragviz-analyst-tab.png)

When you use the Analyst tab in a publication, please cite FragPipe-Analyst: Hsiao Y, et al. [Analysis and Visualization of Quantitative Proteomics Data Using FragPipe-Analyst](https://doi.org/10.1021/acs.jproteome.4c00294). *J Proteome Res* (2024).

### Look for peptides and diagnostic ions in the raw files
The **Explore** tab looks in the raw files past what the search reported. Type or paste peptides into its list (1), with their modifications and, optionally, a scan number. A peptide with a scan is annotated on that spectrum (3), with the MS1 chromatogram of its precursor (2). A peptide without one is traced in the raw file chosen above the list, or in every raw file with **Trace in all files**, and a click on its trace annotates the nearest MS2 spectrum that isolated it. The **Diagnostic ions** mode looks up a list of ions, such as oxonium ions, in every MS2 spectrum of a run, and the **Backbone ions** and **Labile ions** modes count how often each ion is found in the PSMs of the result.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragviz-explore-tab.png)

### Share the results as a FragViz project
A FragViz project is one `.fragviz` file that holds the reports of a result and, optionally, the view on screen (columns, filters, viewer settings) and the raw data. It opens on any computer with FragViz, without the original output folder. **File ▸ Save Project As…** first asks how to handle the raw data:
* **Link raw data** records where each raw file is. The project stays small, and shows spectra wherever those files can be reached.
* **Embed raw data (mzBIN)** stores the spectra of each run in the project, in the compact mzBIN format (and the whole .d folder of a timsTOF run). The project is larger, but needs nothing else.

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragviz-save-project.png" width="784"/>

FragPipe can also write a project at the end of a run: check **Save FragViz project** (and **Include raw data** to embed the spectra) on the **Run** tab. The project is named after the output folder.

## FragViz's own documentation
FragViz carries its full documentation inside the program:
* **Help ▸ Tutorial & guide** (also on the start screen) is an illustrated guide for new users: opening results and projects, raw data, one page for each tab, and the features that are easy to miss, such as editing modifications, mirror plots, chromatograms across samples, and figure export.
* **?** on each panel explains what the panel shows, where its numbers come from, what you can do on it, and what to watch out for. Hovering a setting explains it too.
* **F1** (or **?** in the title bar) opens a help drawer that searches the help of every panel.
* **Help ▸ Keyboard shortcuts** lists the shortcuts, and **Help ▸ Projects & raw data** explains projects and how FragViz finds the raw files.
* `fragviz --help` lists the command-line options, for example to pack a project or convert an mzML file to mzBIN without opening the window.

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragviz-help-card.png" width="760"/>

Several FragPipe tutorials show FragViz on their own data:
* [Label-free quantification](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#visualizing-results-in-fragviz): the Summary and Results tabs, intensities across samples, and differential analysis on the Analyst tab
* [Glycoproteomics search](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html#visualizing-results-in-fragviz) and the [glycoproteomics example](https://fragpipe.nesvilab.org/docs/tutorial_glyco_example.html): the Glyco tab and glycopeptide spectra
* [FPOP](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html#visualizing-results-in-fragviz): the FPOP tab
* [Labile PTM search](https://fragpipe.nesvilab.org/docs/tutorial_labile.html#labile-ptm-visualization): labile ions in the spectrum viewer and the Explore tab
* [Custom mass offset workflow](https://fragpipe.nesvilab.org/docs/tutorial_custom_mass_offset.html#visualize-the-results-in-fragviz): trying an adduct on different residues of a peptide

For questions and bug reports, use the [FragPipe issue tracker](https://github.com/Nesvilab/FragPipe/issues).
