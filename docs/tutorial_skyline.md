# Exporting FragPipe results to Skyline

[Skyline](https://skyline.ms/project/home/software/Skyline/begin.view) is a Windows application for targeted mass spectrometry, which also extracts and quantifies the chromatograms of peptides in DDA and DIA data.
At the end of a run, FragPipe can build a Skyline document from its results: the peptides identified by FragPipe, a spectral library of their PSMs, and their chromatograms in each spectral file.
Open the document in Skyline to inspect the chromatograms, peak boundaries, and peak areas of any peptide in every run, or let Skyline quantify the peptides and export a report.
This tutorial shows how to set up the Skyline step, what the document contains, and how to open it.

| Step | Tool | FragPipe tab |
|---|---|---|
| Identification and validation | Any FragPipe workflow, such as **LFQ-MBR** or **DIA-EmpLib** | Workflow, MSFragger, Validation |
| Skyline document | **Skyline** or **Skyline-daily**, installed separately and run by FragPipe | Skyline |
| Quantification in Skyline (optional) | **Skyline**, with mProphet scoring for DIA data, and **FragReporter** | Skyline |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **Choose mods...** next to *Mod tag* lists the variable modifications and mass offsets of the MSFragger tab, and writes the mod tag for the modifications you pick. See [Quantify with Skyline](https://fragpipe.nesvilab.org/docs/tutorial_skyline.html#quantify-with-skyline).
> * **FragViz** replaces the FragPipe-PDV viewer. It shows the MS1 chromatogram and the annotated spectrum of each peptide without leaving FragPipe (**Open FragViz** on the **Downstream** tab), which can be enough for a quick look at the results. See [Visualizing results in FragViz](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html#visualizing-results-in-fragviz).

## Requirements
* **Windows.** Skyline is a Windows application, and FragPipe runs the Skyline step only on Windows.
* **Skyline or Skyline-daily**, installed from the [Skyline website](https://skyline.ms/project/home/software/Skyline/begin.view). Use a current version: FragPipe passes some settings only to recent versions of Skyline.

FragPipe comes with the programs that run the installed Skyline and Skyline-daily from the command line (`SkylineRunner.exe` and `SkylineDailyRunner.exe`, in the `tools/third-party/skyline` folder of FragPipe), so nothing has to be set up on the Config tab.

## Generate a Skyline document
1. Set up the analysis as usual: choose a workflow, add the spectral files, and set the database (see the [FragPipe tutorial](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html)).
2. On the **Skyline** tab, check **Skyline**.
3. In *Basic settings*, choose the Skyline to run: **Skyline** or **Skyline Daily** (only the versions installed on the computer can be chosen), or **Custom**, and click **Browse** to choose a Skyline executable.
4. Set the mass analyzer of the **Precursor** and **Product** ions, and their mass accuracy or resolution, to suit the data (see the table below).
5. Leave **Build library, quantify, extract report** unchecked to only view the results in Skyline (see [Quantify with Skyline](https://fragpipe.nesvilab.org/docs/tutorial_skyline.html#quantify-with-skyline)).
6. Click **RUN** on the **Run** tab.

When the run is finished, the Skyline document is `skyline_files/fragpipe.sky` in the output folder.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragpipe-skyline-tab.png)

| Setting | What it does |
|---|---|
| **Skyline**, **Skyline Daily**, **Custom** | The Skyline that builds the document: the installed Skyline or Skyline-daily, or the executable whose path is given next to **Custom** |
| *Mass analyzer*: **Precursor** and **Product** | How Skyline extracts the chromatograms of the precursor (MS1) and fragment (MS/MS) ions: **Centroided**, with a *Mass accuracy* in ppm (1 to 1000, 10 by default), or **QIT**, with a *Resolution* in m/z (0.1 to 2.0, 0.7 by default) |
| **RT tolerance (min)** | Skyline extracts the chromatograms of each peptide only within this many minutes of the times where the peptide was identified (2 by default) |
| **Library product ions** | The number of fragment ions of each precursor that are taken from the spectral library (12 by default) |
| **Special modifications mode** | **Default**, or **N-glyco** or **O-glyco** for glycoproteomics results (see [Glycoproteomics data](https://fragpipe.nesvilab.org/docs/tutorial_skyline.html#glycoproteomics-data)) |

## What the document contains
FragPipe builds the document from the `psm.tsv` files of the run, which hold the PSMs that passed FDR filtering, and from the settings of the search. It does not use the results of FragDIA or DIA-NN, so an analysis that only quantifies DIA data with an existing spectral library has nothing to build the document from.

* **Targets**: the peptides of the `psm.tsv` files, with their modifications, under their proteins (from the protein with the most peptides to the protein with the fewest).
* **Spectral library**: Skyline builds it from the PSMs, with their retention times, and their ion mobilities (timsTOF data) or compensation voltages (FAIMS data).
* **Digestion and transition settings**: the enzyme, missed cleavages, peptide lengths, and maximum number of variable modifications of the MSFragger tab (with recent versions of Skyline); precursor charges 2 to 6; and b, y, and precursor fragment ions at charges 1 and 2.
* **Chromatograms** from the spectral files: all the files of a DDA analysis, or the files with a DIA data type when the analysis includes DIA data.
* **Peak boundaries**: when the `psm.tsv` files give the start and end of each peak, as they do after quantification with IonQuant, the document uses these boundaries.

The `skyline_files` folder also holds `psm.ssl` and `peptide_list.txt`, the PSMs and the list of peptides that FragPipe wrote for Skyline.

## Open the document in Skyline
Double-click `fragpipe.sky` in the `skyline_files` folder, or open it with **File > Open** in Skyline. The document refers to the spectral files where FragPipe read them, so leave them in place.

* The **Targets** panel lists the proteins, their peptides, and their precursors. Select a peptide to show its chromatogram in each run (each *replicate*), with the times of its MS/MS identifications marked *ID*.
* The **Library Match** panel shows the library spectrum of the selected precursor.
* **View > Peak Areas > Replicate Comparison** compares the peak areas of the selected peptide between the runs.

The screenshots of this section were taken with an earlier version of Skyline, from timsTOF PASEF data.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/Skyline_PASEF_12.png)

For timsTOF data, click on the apex of a chromatogram to see the full scan at that time, with the ion mobility against m/z:

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/Skyline_PASEF_13.png" width="593">

## Quantify with Skyline
Check **Build library, quantify, extract report** to have Skyline quantify the peptides. As the note on the tab says, do not check it if you only want to view the results: Skyline then builds a new library and modifies the traced peak boundaries.

* **Peak picking**: for DIA data, Skyline adds reversed decoy peptides to the document, trains an mProphet model, and picks the peaks again with it, which gives each peak a q-value. For DDA data, it adds no decoys and does not pick the peaks again.
* **Report**: Skyline exports `fragpipe_skyline_quant.csv` to the `skyline_files` folder, with a row for each precursor in each run: its protein, modified sequence, and charge, whether it is a decoy, its best retention time, its detection z-score and q-value, the spectral file, the abundance of the protein, and the MS1 and fragment peak areas with their backgrounds.
* **Run FragReporter to generate additional reports** (checked by default): FragReporter writes more reports from Skyline's report to the `skyline_files` folder, for DIA data only. It keeps the precursors within the **FDR** threshold. With a **Mod tag**, such as `STY:79.9663` for phosphorylation or `K:114.0429` for ubiquitination, it also writes modification-specific reports, with **Min site probability** as the threshold for site localization. **Choose mods...** builds the mod tag from the modifications of the MSFragger tab. For DDA data, FragReporter is skipped with a warning, because Skyline scores no decoys for DDA data; Skyline's report is still written.
* **Use existing Skyline document**: skips building a new document (and the peak picking above), and exports the report from the `skyline_files/fragpipe.sky` of an earlier run in the same output folder.

## Glycoproteomics data
DDA and DIA glycoproteomics results can be exported to Skyline too. Set **Special modifications mode** to **N-glyco** or **O-glyco**. The glycans then come from the glycan database of the glycan composition assignment (N-glyco) or of O-Pair (O-glyco), instead of the list of mass offsets.
See the [glycoproteomics tutorial](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html) for the analysis of glycoproteomics data.

## Troubleshooting
* **"Skyline was requested but no installed version could be found!"**: FragPipe found no Skyline to run. Install Skyline or Skyline-daily, or check the path of the executable next to **Custom**. FragPipe runs Skyline only on Windows.
* **"Skyline builds its document from the search results (psm.tsv), but this run writes none…"**: the run does not start. Turn on the search (MSFragger) and **FDR filter and report** on the Validation tab, or uncheck **Skyline** on the Skyline tab.
* **The Skyline step fails**: the console of the Run tab shows the messages of Skyline. The commands that FragPipe passed to Skyline are printed there too, and saved as `filelist_skyline.txt` in the output folder.
* **Runs with and without ion mobility**: do not export runs with and without ion mobility (timsTOF) together, or runs with ion mobility together with runs with FAIMS compensation voltages. The export can stop with an error.
