# FragDIA

**FragDIA** is FragPipe's engine for the identification and quantification of DIA data, starting with FragPipe 25.0. It is peptide-centric: it looks for every precursor of a spectral library in each DIA run, scores the matches against decoys, controls the FDR at the precursor, peptide, and protein levels, and quantifies the precursors, peptides, proteins, and genes across the runs.
FragDIA comes with FragPipe, for Windows and Linux, and is run from the **DIA** sub-tab of the **Quant** tab. It reads Thermo .raw files, Bruker timsTOF .d folders (diaPASEF), and mzML files.

In one run, FragDIA performs:
* the search of each DIA run against the spectral library, with retention time and mass calibration;
* target-decoy FDR estimation, with an ensemble of neural networks trained on the data;
* two-pass library refinement, which searches every run again against the precursors found across all runs;
* protein inference based on parsimony;
* quantification, with MaxLFQ intensities for the peptides, proteins, and genes, and normalization across runs;
* site localization of chosen modifications, with site-level reports;
* quantification of multiplexed DIA channels.

This page describes FragDIA's settings and output files. For running the DIA workflows from start to finish, see the [DIA tutorial](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html).

## Spectral libraries
FragDIA searches the library that the **Library Builder** tab builds in the same run:
* the **predicted library**, `fragpipe-predicted-speclib.parquet`, when **Predicted Library** is checked: predicted by [FragCast](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html) for every peptide of the FASTA database (*All FASTA-derived peptides*, as in the DIA-PredLib workflow) or only for the candidates of an MSFragger search (*MSFragger-screened peptides*, as in the Nonspecific-HLA_DIA workflow);
* otherwise the **empirical library**, `library.parquet`, built by FragSpecLib from the peptides identified by MSFragger (DIA-EmpLib).

It can also search an existing library, named in **Spectral library (optional)**: a .parquet or .tsv library, such as one from an earlier FragPipe run. FragPipe refuses a run that names a library while the Library Builder steps, or search and validation steps that no other step needs, are checked, as FragDIA would not use their results.
A parquet library built by FragPipe records the digestion rule of the MSFragger tab (enzymes, enzymatic termini, and clipping of the initial methionine). FragDIA searches every precursor of the library whatever the rule: it uses the rule to describe the peptides in the reports (the residues before and after them, their enzymatic termini, and their missed cleavages) and to find the cleavage site for *Mods affecting cleavage*. A TSV library, or a parquet library that records no rule, is taken as strict trypsin; a parquet library that records only part of the rule is refused.

Which files FragDIA searches and reports depends on their data type on the Workflow tab:
* **DIA** and **DIA-Quant** files are searched and quantified.
* **DIA-Lib** files are searched in the first pass of two-pass library refinement only: they refine the library, and are neither quantified nor reported. Without two-pass library refinement, or with *Multiplexed DIA* checked, FragDIA does not search them.
* **DDA**, **DDA+**, and **GPF-DIA** files are not searched by FragDIA; they can only help to build an empirical library.

## Settings
The settings are on the **DIA** sub-tab of the **Quant** tab. **Run DIA Analysis** turns the step on, and the **FragDIA** card, selected by default, holds FragDIA's settings: the *Search* and *Multiplexed DIA* groups at the left, the *Quantification*, *FDR filters*, *PTM site reporting*, and *Reports* groups at the right, and **Additional command-line options** at the bottom. **Reuse existing precursor.parquet**, beside the card's title, writes the reports again without searching (see [Writing the reports again](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html#writing-the-reports-again)). The built-in DIA workflows set the settings for their experiments; hover over any setting in FragPipe for its full description.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-quant-fragdia.png)

### Search

| Setting | Description |
|---|---|
| Spectral library (optional) | A library to search instead of the one built in the same run (see [Spectral libraries](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html#spectral-libraries)). |
| Precursor tolerance, Fragment tolerance (ppm), Automatic mass tolerance | 10 and 20 ppm in the built-in workflows. With **Automatic mass tolerance** checked (the default), FragDIA calibrates the masses and chooses the precursor and fragment tolerances from the data, with these values as the largest tolerances allowed: they bound what the first search can find, so widen them for an uncalibrated or drifting instrument. With it cleared, they are the final tolerances. |
| Use library decoys | Estimate the FDR with the decoys of the library instead of the decoys FragDIA generates. A precursor is a decoy when all the proteins of its group start with the decoy tag of the Database tab, or when the library's *Decoy* column says so. It is checked automatically when the Predicted Library step keeps decoys (*Keep decoys*), as in the Nonspecific-HLA_DIA workflow; for a library named in *Spectral library (optional)*, set it yourself. With two-pass library refinement, the library decoys that pass the first pass stay in the library of the second pass, FragDIA adds decoys of its own, and the FDR of the second pass uses both. FragPipe refuses it with *Multiplexed DIA* and a predicted library, whose decoys are predicted in several channels: clear *Keep decoys* in the Predicted Library step instead. |
| Two-pass library refinement | Search the runs twice: see [Two-pass library refinement](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html#two-pass-library-refinement). |
| Mods affecting cleavage | Whether FragDIA places a modification on the residue the enzyme cut at: see [Modification sites](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html#modification-sites). |

### Multiplexed DIA
**Multiplexed DIA** quantifies the channels of multiplexed runs, such as SILAC-labeled samples mixed in one run. FragDIA searches each run for the light, medium, and heavy forms of every precursor, and reports each channel as a run of its own: `<file>@L`, `<file>@M`, and `<file>@H`. At least two of the three channels need labels.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/dia-quant-multiplexed-dia.png)

* **Preset** fills the three channels with the labels of a common set: SILAC 2-plex, SILAC 3-plex, mTRAQ, or dimethyl.
* **Light**, **Medium**, **Heavy**: the labels of each channel (see *Labels* below).
* **Channel normalization**: *Channel specific* normalizes each channel of each file on its own, as a sample of its own, for channels that hold independent samples. *Per file* applies one correction per file, shared by its channels, so the ratios between the channels of a file stay as measured, for a dilution series, a spike-in, or protein turnover; the MultiplexedDIA workflows use it. It needs Cross-run normalization.
* **Channel q-value**: the q-value threshold for a precursor to be reported in a channel, where the run-specific precursor threshold decides whether it is in the file; a reported row must pass both. It is not used when the run-specific precursor threshold is 1.

**Labels.** Each of the **Light**, **Medium**, and **Heavy** fields lists the labels of its channel, in groups separated by `;`. A group is the sites of a label followed by the **full** mass the label adds there, not its difference from the light label: `K8.014199;R10.008269` labels K with +8.014199 Da and R with +10.008269 Da. Sites are residues (`A` to `Z`), `n`, the peptide N-terminus, and `c`, the peptide C-terminus, so that `nK28.0313` puts +28.0313 Da on the N-terminus and on every K. SILAC's light channel is still written, as `K0;R0`, to name the labeled residues. A channel left empty is not quantified. The presets fill in these labels:

| Preset | Light | Medium | Heavy |
|---|---|---|---|
| SILAC 2-plex (K8R10) | `K0;R0` | | `K8.014199;R10.008269` |
| SILAC 3-plex (K4R6, K8R10) | `K0;R0` | `K4.025107;R6.020129` | `K8.014199;R10.008269` |
| mTRAQ Δ0/4/8 | `nK140.0949630177` | `nK144.1020624177` | `nK148.1091618309` |
| Dimethyl light/medium/heavy | `nK28.0313` | `nK32.056407` | `nK36.07567` |

**The library.** FragDIA searches the library as it is, the one FragPipe builds or the one named in *Spectral library (optional)*. In a library that holds the precursors of several channels, as the empirical library of the MultiplexedDIA-EmpLib workflow does, FragDIA merges the channels' entries of each peptide form into one, which it searches in every channel at that channel's masses; precursors that mix the labels of two channels are left out, with a warning. An unlabeled library, such as the predicted library of the MultiplexedDIA-TL-PredLib workflow, is searched in every channel. For an empirical library, search every label that adds mass as a variable modification on the MSFragger tab (for SILAC, the medium and heavy labels), so that the peptides identified in any channel are in the library.
FragDIA localizes the sites of the target modifications in each channel. The channels are searched without the modification-form check, which in other searches tests whether the data support each precursor's modifications rather than another modified form of the same peptide, and FragDIA writes no MSstats input for them. The **MultiplexedDIA-EmpLib** and **MultiplexedDIA-TL-PredLib** workflows set all of this up for three-channel SILAC data: see [Multiplexed DIA](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html#multiplexed-dia) in the DIA tutorial.

### Quantification

| Setting | Description |
|---|---|
| Intensity mode | The quantity written to the combined reports and the MSstats input. **MS1+MS2 blend** (the default) blends the quantities of the precursor isotopes (MS1) and of the fragment ions (MS2); when the blend cannot be fitted, with fewer than three runs or too few precursors with both quantities, FragDIA writes the MS2 quantity instead. **MS2** is the fragment quantity alone, and **MS1** the precursor isotope area. |
| Use MaxLFQ | Fill the *MaxLFQ Intensity* columns of the peptide, protein, gene, and site reports with MaxLFQ intensities, computed from the ratios between runs. Cleared, those columns are left blank. A single run gets no MaxLFQ intensities. |
| Cross-run normalization | Normalize the reported quantities across runs: one scale factor per run, then corrections that vary with intensity, retention time, and (for timsTOF data) ion mobility. With target modifications, when a quarter or more of the precursors carry one in most runs, as in phospho-enriched samples, FragDIA normalizes on the modified precursors alone. A single run is never normalized. Clear it to report the quantities as measured, for example when the differences between whole runs are real, as in a two-proteome spike-in experiment. |

### FDR filters
The q-value thresholds of the reports, at three levels, each applied in two ways (1 turns a filter off):
* **Run-specific**: whether a precursor, peptide, or protein is reported in a run. All three blank the cells of each run in the combined reports, and the precursor threshold also decides the rows of precursor.parquet.
* **Global**: whether it is reported at all (the rows of the combined reports), on the q-value computed across all runs together (experiment-wide).

| | Precursor | Peptide | Protein |
|---|---|---|---|
| Run-specific | 0.01 | 0.01 | 0.05 |
| Global | 0.01 | 0.01 | 0.01 |

The table shows the thresholds of the built-in workflows. For immunopeptidomics, where the protein level is not meaningful, set both protein thresholds to 1 (the Nonspecific-HLA_DIA workflow does).

### Modification sites
With **Target modifications** (the *mod tag*) in the *PTM site reporting* group, FragDIA localizes the sites of the chosen modifications itself, from the fragment ions of each modified precursor in the DIA runs, whatever the library, and writes two site reports: `combined_site.tsv`, with one row per site, and `combined_multi_site.tsv`, with one row per combination of sites on a peptide. It records its decisions in `site_localization.tsv`.

**Target modifications.** The mod tag is a comma-separated list of modifications, each written as the residues it is on, in upper case, a colon, and its mass: `STY:79.96633` for phosphorylation, `K:114.04293` for ubiquitination (the GG remnant left on K), or `STY:79.96633,K:114.04293` for both. A mod tag names residues only, never a terminus. Each modification of the tag is matched, on its residues, to a modification of the library within 0.01 Da, so it has to be searched (or, for a predicted library, digested) as a variable modification on the MSFragger tab; a mass that matches no modification of the library gets no rows, with a warning in log.txt. The site reports list the sites of each modification in the order of the tag, with the modification as written in the tag in their *Modification* column. Leave the field empty for no site reports.

**Choose mods...** writes the mod tag for you. It lists the variable modifications and mass offsets of the MSFragger tab, with their masses, likely UniMod names, and sites, and checks the ones already in the tag:

<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/fragdia-mod-tag-editor.png" width="630">

Check the modifications to report, and click **OK** to write the tag. Double-click a **Tag sites** cell to report fewer residues than the MSFragger tab searches, such as `Y` alone for phosphotyrosine. A row that FragDIA cannot take is grey, with the reason in its tooltip: here, acetylation of the protein N-terminus, as a mod tag cannot name a terminus. **On sites** and **Mass** find rows in a long list, and the bottom of the window shows the mod tag now and the one **OK** writes. **?** describes the mod tag and its format.

**Min localization probability** is the localization probability at or above which a site counts as localized (0.75 by default). FragDIA states no probability above 0.999 for a peptide with more than one possible site, so a threshold of 1 keeps only the peptides with a single possible site. A mod tag also changes the precursor report. FragDIA reports each precursor of the tagged modifications as the positional isomer that its localization places, where the library holds that isomer: the one that two or more runs agree on at the precursor's peak, or else the precursor's own localization, at *Min localization probability* or more. And it leaves out a modified precursor whose modifications the data do not support.

**Mods affecting cleavage**, in the *Search* group, sets whether FragDIA places a modification on the residue the enzyme cut at: the last residue of a peptide that the enzyme cuts after (K or R for trypsin), or the first residue of a peptide that it cuts before (D for Asp-N). A modification there blocks the enzyme: trypsin does not cut after a ubiquitinated K, for example, so a tryptic peptide does not end in a GG-modified K. The exceptions are labels that the enzyme still cuts after: SILAC, mTRAQ, iTRAQ, TMT, and TMTpro labels on K, and SILAC labels and monomethylation on R.
* **Block cleavage (hard)**: a modification that blocks the enzyme is not placed on the cleavage site.
* **Block unless confident (soft)**, the default: it is placed there only on near-certain evidence, and never when the residue next to it can carry it.
* **Allow cleavage (off)**: the fragment ions alone decide. The glyco DIA workflows use it.

Whatever the choice, a modification with no other possible site stays on the cleavage site. The enzyme is the library's; a nonspecific digestion, or a peptide that ends at a protein terminus, has no cleavage site. The setting applies to the sites of the mod tag and, under two-pass library refinement without multiplexed DIA, to how FragDIA chooses the modified forms of the second pass's library, with or without a mod tag. It is greyed out with *Reuse existing precursor.parquet*, as the reports then keep the sites of the earlier search. The **PTM site localization** step of the Validation tab (PTMProphet-rs) has the same setting, for the localization of the search results.

### Reports

| Setting | Description |
|---|---|
| Include decoys in reports | Also write the decoy matches that pass the filters to precursor.parquet and the combined precursor, peptide, protein, and gene reports, marked in an *Is Decoy* column and without intensities, so that the FDR can be recomputed at any level (set the FDR filters to 1 to keep every decoy). The site reports and the MSstats input never include decoys. |
| Generate MSstats input | Write `msstats.csv`, the input of [MSstats](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html): one row per precursor and run reported in combined_precursor.tsv, with the same quantity, and with the condition and bioreplicate taken from the experiment and bioreplicate of each file on the Workflow tab (so every DIA and DIA-Quant file needs an experiment). With target modifications, also `msstats_ptm.csv`, the input of MSstatsPTM. Not available with *Multiplexed DIA* checked. |

### Additional command-line options
**Additional command-line options** passes other options to FragDIA (see `fragdia --help`). Do not repeat a setting that FragPipe already passes, such as the thresholds, the tolerances, or the modifications: with two-pass library refinement FragDIA warns and uses your value, and without it FragDIA stops. `--protein-inference 0` keeps the library's own protein groups. The options are ignored with *Reuse existing precursor.parquet*. The log of each run shows FragDIA's command.

## Two-pass library refinement
A spectral library, particularly a predicted library of a whole database, holds many precursors that are not in the samples. With **Two-pass library refinement** (on in all built-in DIA workflows except glyco-N-DIA, glyco-O-DIA-HCD, and glyco-O-DIA-OPair), FragDIA searches the runs twice:
1. **Pass 1** searches every run against the full library. The precursors identified across the runs form a smaller library specific to the experiment, `pass_2_library.tsv`, with each precursor at the retention time (and ion mobility) where it was observed, aligned across runs.
2. **Pass 2** searches all runs again against that library. Each identification comes from that run's own second-pass search and passes that run's FDR: nothing is copied from one run to another. FragDIA picks the peak that each run quantifies in agreement with the other runs, and computes all q-values again.

It helps with empirical as well as predicted libraries. It needs at least two runs (each multiplexed DIA channel and each FAIMS compensation voltage of a file counts as a run), counting DIA-Lib files, which are searched in pass 1 only: with one run, the second pass is skipped.

FragDIA saves the first-pass result of each run as `<file>.fd1` beside the spectra file (or in the `intermediate` folder when it cannot write there). A later two-pass search of the same file, with the same library and settings, reads it instead of searching the first pass again; give `--ignore-fd1` in *Additional command-line options* to search it again.

## Output files
FragDIA writes its results to the `dia-quant-output` folder of the output folder. Each run has its own columns in the combined reports, named after the file. A FAIMS file acquired at several compensation voltages is searched and reported as one run per voltage, such as `<file>@CV-35`, and each multiplexed DIA channel as a run of its own.

| File | Contents |
|---|---|
| combined_protein.tsv | One row per protein group, with its global q-value, its numbers of peptides and precursors, and in each run its *Intensity*, *MaxLFQ Intensity*, and numbers of peptides and precursors |
| combined_gene.tsv | The same, with one row per gene |
| combined_peptide.tsv | One row per peptide sequence, with its protein and gene, its global peptide and protein q-values, and in each run its *Intensity* and *MaxLFQ Intensity* |
| combined_precursor.tsv | One row per precursor (modified peptide and charge), with its global precursor, peptide, and protein q-values, and in each run its retention time (apex, start, and end of the peak) and *Intensity* |
| combined_site.tsv, combined_multi_site.tsv | With target modifications: the intensity of each modification site (or combination of sites) in each run |
| site_localization.tsv | With target modifications: FragDIA's localization of each modified precursor in each run |
| msstats.csv, msstats_ptm.csv | With *Generate MSstats input*: the input of MSstats and MSstatsPTM |
| precursor.parquet | Every precursor identified in each run, with its scores, q-values, and quantities: the source of the other reports |
| pass_2_library.tsv | With two-pass library refinement: the library of the second pass |
| fragdia-report.pdf | Plots of the identifications and their quality in each run |
| log.txt | FragDIA's log, with a summary of the numbers of precursors, peptides, protein groups, and genes identified in all runs, and of the precursors, peptides, and protein groups in each run |
| intermediate | Intermediate files of the search of each run |

The *Intensity* columns hold the quantity chosen by *Intensity mode*, after cross-run normalization. The protein and gene reports also list the proteins (or genes) that are indistinguishable from the group's leading protein.

## Writing the reports again
**Reuse existing precursor.parquet (skip search and quantification)**, beside the title of the FragDIA card, writes the reports again from the `precursor.parquet` that an earlier FragDIA run left in `dia-quant-output`, without searching. Use it to change the FDR thresholds, the intensity mode, MaxLFQ, the decoys, the MSstats input, or the site reports of a finished analysis in seconds:

1. Load the same workflow and files, and set the **Output dir** on the Run tab to the output folder of the earlier run.
2. On the Quant tab, check **Reuse existing precursor.parquet**, and change the settings of the *Quantification*, *FDR filters*, *PTM site reporting*, and *Reports* groups. The *Search* and *Multiplexed DIA* groups, *Cross-run normalization*, and the additional command-line options are greyed out: the reports keep what the earlier search used, including its normalization.
3. Clear the steps before FragDIA (MSFragger, the Validation tab, and the Library Builder steps), so that they do not run again, and click **RUN**.

Some settings can only be made stricter than in the earlier run. The run-specific precursor threshold can only be lowered, as precursor.parquet holds no precursor above the earlier threshold. Decoys can be left out but not added: to report decoys, the earlier run must have reported them too. The target modifications must be those of the earlier run, or some of them, as the site reports are built from the earlier run's site_localization.tsv. FragPipe refuses a precursor.parquet written by an older version of FragDIA.

## Viewing FragDIA results
Click **Open FragViz** on the **Downstream** tab to open the output folder in [FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html). Its **DIA Results** tab lists FragDIA's protein groups and precursors, and shows the MS1 and fragment chromatograms of the selected precursor in each run, the library spectrum as a mirror plot, and ion mobility views for timsTOF data. Its **Analyst** tab compares the protein intensities between conditions.
The `fragpipe-report.pdf` that FragPipe writes at the end of each run summarizes the identifications and quality of the whole analysis.

## Using DIA-NN in FragPipe
DIA-NN is no longer included with FragPipe, but FragPipe can still quantify DIA runs with it, on the same libraries. Select **DIA-NN** instead of **FragDIA** on the DIA sub-tab of the Quant tab, and select the DIA-NN executable, [downloaded separately](https://github.com/vdemichev/DiaNN/releases) (a separate license applies): `DiaNN.exe` on Windows, or the `diann-linux` binary on Linux. For headless runs, see [Edit the workflow file](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#edit-the-workflow-file).

## Key references
A manuscript describing FragDIA is in preparation. Until it is published, please cite [FragPipe 25.0](https://fragpipe.nesvilab.org/).

Yu F, Teo GC, Kong AT, Fröhlich K, Li GX, Demichev V, Nesvizhskii AI. [Analysis of DIA proteomics data using MSFragger-DIA and FragPipe computational platform](https://doi.org/10.1038/s41467-023-39869-5). Nature Communications 14:4154 (2023).
