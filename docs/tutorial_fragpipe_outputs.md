# Guide to FragPipe results

FragPipe writes all the results of an analysis to the output folder chosen on the **Run** tab. Which files are written depends on the [workflow](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html), and the reports are organized by the experiments set on the **Workflow** tab.
This page describes the output files and the contents of each column of the main reports. The reports are tab-separated (.tsv) or comma-separated (.csv) text files, which can be opened in Excel, R, Python, or any text editor.

Also see the [guide to using FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **PDF summary**: every run writes `fragpipe-report.pdf`, a summary of the identifications, the settings, and quality metrics. It replaces the *Generate summary report* button of the Run tab, which needed Python. See [Summary, logs, and settings](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#summary-logs-and-settings).
> * **Resuming a run**: `fragpipe-progress.tsv` records which steps of the run have finished, so that a run that failed or was stopped can be resumed from the first step that did not finish.
> * **One site report**: `combined_site.tsv` lists the modified sites of all modifications, instead of one `combined_site_<modification>.tsv` file per modification. See [combined_site.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#combined_sitetsv).
> * **Whole site masses**: a site with both a fixed and a variable modification is listed once in *Assigned Modifications*, with the sum of their masses. See [psm.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#psmtsv).
> * **Combined reports filtered across experiments**: in label-free and MS1 labeling (SILAC) analyses, the combined reports keep only the peptides that pass the peptide-level FDR (set on the Validation tab) computed across all experiments together.

## Where to start

| To... | Open |
|---|---|
| Get an overview of the run: the numbers of identifications, the settings, and quality metrics | `fragpipe-report.pdf` |
| Browse the identified proteins, peptides, and spectra | The output folder in **FragViz**, from the **Downstream** tab (see [Viewing results with FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html)) |
| Compare protein abundances between samples (label-free) | [combined_protein.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#combined_proteintsv) |
| Compare protein abundances between samples (TMT) | The gene or protein reports in the [tmt-report](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#isobaric-labeling-tmt-and-itraq-reports) folder |
| Compare modified sites between samples | [combined_site.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#combined_sitetsv) (label-free), or the single-site reports in the tmt-report folder (TMT) |
| Run a statistical analysis | [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/), or [MSstats](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html) with [msstats.csv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#msstatscsv) |
| See all the identifications of one experiment | psm.tsv, ion.tsv, peptide.tsv, and protein.tsv in the folder of the experiment |
| Explore the mass shifts of an open or mass-offset search | [global.profile.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#globalprofiletsv) in the ptm-shepherd-output folder |
| Find out why a run failed | The log of the run, `log_<date>_<time>.txt` |

## The output folder
This is the output folder of a label-free analysis of two experiments, *IDHmut_1* and *IDHwt_4*, with the folders that other workflows add:

<div class="file-tree" role="group" aria-label="Output folder of a label-free analysis">
<ul>
<li class="ft-folder"><details open><summary><span class="ft-name">my-results</span><span class="ft-desc">The output folder chosen on the Run tab</span></summary>
<ul>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#summary-logs-and-settings"><span class="ft-name">fragpipe-report.pdf</span><span class="ft-desc">Summary of the run: identifications, settings, and quality metrics</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#summary-logs-and-settings"><span class="ft-name">log_2026-12-04_12-14-17.txt</span><span class="ft-desc">Log of the run</span></a></li>
<li class="ft-group"><a class="ft-group-label" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#label-free-quantification-reports">Reports that combine all the experiments (label-free quantification)</a>
<ul>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#combined_proteintsv"><span class="ft-name">combined_protein.tsv</span><span class="ft-desc">Proteins: the report to start with</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#combined_peptidetsv"><span class="ft-name">combined_peptide.tsv</span><span class="ft-desc">Peptide sequences</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#combined_modified_peptidetsv"><span class="ft-name">combined_modified_peptide.tsv</span><span class="ft-desc">Peptides with a given set of modifications</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#combined_iontsv"><span class="ft-name">combined_ion.tsv</span><span class="ft-desc">Peptide ions</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#combined_sitetsv"><span class="ft-name">combined_site.tsv</span><span class="ft-desc">Modified sites</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#msstatscsv"><span class="ft-name">msstats.csv</span><span class="ft-desc">Input for MSstats</span></a></li>
</ul></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#summary-logs-and-settings"><span class="ft-name">experiment_annotation.tsv</span><span class="ft-desc">Sample annotation for FragPipe-Analyst</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#summary-logs-and-settings"><span class="ft-name">fragpipe.workflow</span><span class="ft-desc">Settings of the run</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#summary-logs-and-settings"><span class="ft-name">fragpipe-files.fp-manifest</span><span class="ft-desc">Input files of the run</span></a></li>
<li class="ft-folder"><details open><summary><span class="ft-name">IDHmut_1</span><span class="ft-desc">Reports of this experiment</span></summary>
<ul>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#psmtsv"><span class="ft-name">psm.tsv</span><span class="ft-desc">Peptide-spectrum matches: each spectrum and its peptide</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#iontsv"><span class="ft-name">ion.tsv</span><span class="ft-desc">Peptide ions: sequence, modifications, and charge</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#peptidetsv"><span class="ft-name">peptide.tsv</span><span class="ft-desc">Peptide sequences</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#proteintsv"><span class="ft-name">protein.tsv</span><span class="ft-desc">Proteins and protein groups</span></a></li>
</ul>
</details></li>
<li class="ft-folder"><details><summary><span class="ft-name">IDHwt_4</span><span class="ft-desc">Reports of this experiment</span></summary>
<ul>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#psmtsv"><span class="ft-name">psm.tsv</span><span class="ft-desc">Peptide-spectrum matches: each spectrum and its peptide</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#iontsv"><span class="ft-name">ion.tsv</span><span class="ft-desc">Peptide ions: sequence, modifications, and charge</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#peptidetsv"><span class="ft-name">peptide.tsv</span><span class="ft-desc">Peptide sequences</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#proteintsv"><span class="ft-name">protein.tsv</span><span class="ft-desc">Proteins and protein groups</span></a></li>
</ul>
</details></li>
<li class="ft-folder ft-other"><details><summary><span class="ft-name">dia-quant-output</span><span class="ft-tag">DIA</span><span class="ft-desc">FragDIA reports</span></summary>
<ul>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html#output-files"><span class="ft-name">combined_protein.tsv</span><span class="ft-desc">Proteins, with the combined gene, peptide, and precursor reports next to it</span></a></li>
</ul>
</details></li>
<li class="ft-folder ft-other"><details><summary><span class="ft-name">tmt-report</span><span class="ft-tag">TMT and iTRAQ</span><span class="ft-desc">TMT-Integrator reports</span></summary>
<ul>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#isobaric-labeling-tmt-and-itraq-reports"><span class="ft-name">&lt;type&gt;_&lt;level&gt;_&lt;normalization&gt;.tsv</span><span class="ft-desc">For example abundance_gene_MD.tsv</span></a></li>
</ul>
</details></li>
<li class="ft-folder ft-other"><details><summary><span class="ft-name">ptm-shepherd-output</span><span class="ft-tag">Open and mass-offset searches</span><span class="ft-desc">PTM-Shepherd reports</span></summary>
<ul>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#globalprofiletsv"><span class="ft-name">global.profile.tsv</span><span class="ft-desc">Mass shifts found in the search</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#globaldiagminetsv"><span class="ft-name">global.diagmine.tsv</span><span class="ft-desc">Diagnostic features of the mass shifts</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#globalmodsummarytsv"><span class="ft-name">global.modsummary.tsv</span><span class="ft-desc">PSMs of each modification</span></a></li>
</ul>
</details></li>
<li class="ft-folder ft-other"><details><summary><span class="ft-name">FragNovo</span><span class="ft-tag">De novo sequencing</span><span class="ft-desc">FragNovo results</span></summary>
<ul>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#the-fragnovo-folder"><span class="ft-name">&lt;run&gt;.denovo.tsv</span><span class="ft-desc">Candidate peptides of each spectrum</span></a></li>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#searching-the-new-peptides"><span class="ft-name">&lt;database&gt;_fragnovo.fasta</span><span class="ft-desc">The database plus the new peptides</span></a></li>
</ul>
</details></li>
<li class="ft-folder ft-other"><details><summary><span class="ft-name">skyline_files</span><span class="ft-tag">Skyline</span><span class="ft-desc">Skyline document</span></summary>
<ul>
<li><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_skyline.html"><span class="ft-name">fragpipe.sky</span><span class="ft-desc">Open it in Skyline</span></a></li>
</ul>
</details></li>
<li class="ft-more"><a class="ft-file" href="https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#intermediate-files"><span class="ft-name">…</span><span class="ft-desc">Configuration and intermediate files</span></a></li>
</ul>
</details></li>
</ul>
<p class="ft-legend">Click a file to read about its contents. Folders marked with a tag are written only by those workflows.</p>
</div>

* Each experiment set on the Workflow tab has a folder of its own, with its psm.tsv, ion.tsv, peptide.tsv, and protein.tsv reports. If neither experiments nor bioreplicates were set, these reports are written directly to the output folder, and label-free and MS1 labeling analyses write no combined reports.
* DIA workflows write the FragDIA reports to the `dia-quant-output` folder (see [FragDIA](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html#output-files)), isobaric labeling workflows write the TMT-Integrator reports to the `tmt-report` folder, PTM-Shepherd writes its reports to the `ptm-shepherd-output` folder, de novo sequencing writes its results to the `FragNovo` folder, and the Skyline step writes `skyline_files/fragpipe.sky`.

## Reports of each experiment
The four reports of each experiment are filtered to the FDR set on the **Validation** tab (1% by default). They are written by Philosopher, and IonQuant adds the quantification.

### psm.tsv
Each row of `psm.tsv` is a peptide-spectrum match (PSM): an MS/MS spectrum and the peptide identified from it.

| Column | Contents |
|---|---|
| Spectrum | Identifier of the spectrum: the name of the spectral file, the scan number (twice), and the charge, separated by periods |
| Spectrum File | The pepXML file the PSM was read from |
| Peptide | Sequence of the peptide, without modifications |
| Modified Peptide | Sequence of the peptide with its variable modifications. Each modified residue is followed by the mass of the residue plus the modification, rounded to an integer, in brackets: `M[147]` for an oxidized methionine. Empty if the peptide has no variable modifications |
| Extended Peptide | The peptide with up to 8 residues before and after it in the protein, separated by periods: `GEVIKESK.QEHKDVM.-` (`-` marks the end of the protein) |
| Prev AA, Next AA | Residues before and after the peptide in the protein (`-` at the end of the protein) |
| Peptide Length | Number of residues of the peptide |
| Charge | Charge of the precursor ion |
| Retention | Retention time of the MS/MS spectrum, in seconds |
| Observed Mass, Observed M/Z | Mass (Da) and m/z of the precursor ion |
| Calibrated Observed Mass, Calibrated Observed M/Z | The same, after mass calibration by MSFragger |
| Calculated Peptide Mass, Calculated M/Z | Theoretical mass and m/z of the peptide with its modifications |
| Delta Mass | Calibrated observed mass minus calculated mass (Da). In open and mass-offset searches, it is the mass of the unknown modification |
| SpectralSim | Similarity of the spectrum to the spectrum predicted by MSBooster for the peptide, from 0 to 1 (higher is better). Only if MSBooster was run |
| RTScore | Difference between the observed retention time and the retention time predicted by MSBooster (lower is better). Only if MSBooster was run |
| Expectation | Expectation value (E-value) of the match from MSFragger (lower is better) |
| Hyperscore | Score of the match from MSFragger (higher is better) |
| Nextscore | Hyperscore of the second-best match of the spectrum |
| BCS | Backbone cleavage score: the number of peptide bonds broken by at least one of the matched fragment ions |
| fI_nterm | Share of the matched fragment ion intensity that comes from N-terminal fragment ions |
| Probability | Probability that the PSM is correct, from PSM validation (Percolator or PeptideProphet) |
| Qvalue | q-value of the PSM |
| Number of Enzymatic Termini | 2 for a fully enzymatic peptide, 1 for a semi-enzymatic peptide, 0 for a non-enzymatic peptide |
| Number of Missed Cleavages | Number of enzymatic cleavage sites within the peptide |
| Protein Start, Protein End | Positions of the first and last residues of the peptide in the protein |
| Intensity | MS1 intensity of the precursor, from IonQuant |
| Assigned Modifications | Modifications of the peptide (fixed and variable), with their positions and masses: `7M(15.9949)`, `N-term(42.0106)`. A site with both a fixed and a variable modification is listed once, with the sum of their masses: `K(343.2059)` for a GlyGly (114.0429) on a TMT-labeled lysine (229.1629) |
| Observed Modifications | In open and mass-offset searches, the [Unimod](https://www.unimod.org/modifications_list.php) modifications that match the delta mass. In glycoproteomics workflows, the assigned glycan composition |
| Purity | In isobaric labeling workflows, the share of the ion intensity in the isolation window that comes from the precursor (from 0 to 1) |
| Is Decoy | Whether the matched protein is a decoy |
| Is Contaminant | Whether the matched protein is a common contaminant |
| Is In-Source Fragmented Peptide, Parent Peptide | Whether the precursor is a fragment, formed in the ion source, of a longer peptide that elutes at the same time, and that longer peptide. Only if such PSMs were found |
| Is Unique | Whether the peptide maps to a single protein |
| Protein | Header of the protein of the peptide. If the peptide maps to several proteins, this is the protein the peptide was assigned to by protein inference (its razor protein), and the others are listed under *Mapped Proteins* |
| Protein ID, Entry Name, Gene, Protein Description | Accession number, entry name, gene name, and name of the protein, taken from the FASTA header |
| Protein Evidence Class | Lowest protein evidence level (the `PE=` number of the FASTA headers) of the proteins the peptide maps to, or NA if none has one |
| Mapped Genes, Mapped Proteins | Other genes and proteins the peptide maps to (including through I/L substitutions) |
| Parent Scan Number | Scan number of the MS1 spectrum the precursor was selected from |
| Apex Retention Time, Apex Scan Number | Retention time (seconds) and MS1 scan of the apex of the precursor's MS1 peak, from IonQuant |
| Retention Time Start, Retention Time End, Retention Time FWHM | Start, end, and full width at half maximum of the precursor's MS1 peak (seconds) |
| Traced Scans | Number of MS1 scans in which the precursor's peak was traced |

Some workflows and data add columns:

| Columns | Added by |
|---|---|
| Ion Mobility, and ion mobility columns of the MS1 peak (1/K<sub>0</sub>) | timsTOF data |
| Compensation Voltage | FAIMS data |
| IMScore | MSBooster's ion mobility prediction (timsTOF data) |
| `<residues>:<mass>` and `<residues>:<mass> Best Localization`, for example `STY:79.9663` | PTM site localization with PTMProphet-rs. The first column lists each possible site of the modification with its localization probability in parentheses: in `GS(0.101)DRT(0.899)PER`, the phosphorylation is more likely on T5 than on S2. The probabilities of a peptide add up to its number of modifications. The second column is the highest localization probability in the peptide |
| MSFragger Localization, and the scores of the localization of the delta mass | Open and mass-offset searches with localization of the delta mass. In *MSFragger Localization*, the residues the delta mass was localized to are in lowercase |
| Assigned Mass Shift | Open and mass-offset searches with **Prepare PSM tables for IonQuant** checked: the delta mass that PTM-Shepherd moved to *Assigned Modifications*, so that IonQuant quantifies the peptide at its modified mass. It is placed on the residue MSFragger localized it to, or on the N-terminus if it was not localized |
| Glycan Score, Glycan q-value, and other glycan columns | Glycan assignment. See the [glycoproteomics tutorial](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html) |
| Class | [Group FDR](https://fragpipe.nesvilab.org/docs/tutorial_group_fdr.html#results): the group of the PSM, such as `Mods=rare` or `PE=1` |
| FragNovo Peptide, FragNovo Score, FragNovo BCS, FragNovo AA Scores, DB vs FragNovo | [De novo sequencing with FragNovo](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html#fragnovo-columns-in-psmtsv), which can also add rows for spectra without a PSM |
| Intensity `<sample>`, Resolution `<sample>`, SNR `<sample>` | Isobaric labeling: the intensity of the reporter ion of each sample, named as in the annotation file, and (from Thermo .raw files) the resolution and signal-to-noise ratio of the reporter ion peak |

### ion.tsv
Each row of `ion.tsv` is a peptide ion: a peptide sequence with a given set of modifications and a given charge. All the PSMs of an ion are combined in one row.

| Column | Contents |
|---|---|
| Peptide Sequence | Sequence of the peptide, without modifications |
| Modified Sequence | Sequence of the peptide with its modifications, each followed by its mass in brackets: `AAADLMAYC[57.0215]EAHAK` |
| Prev AA, Next AA | Residues before and after the peptide in the protein |
| Start, End | Positions of the first and last residues of the peptide in the protein |
| Peptide Length | Number of residues of the peptide |
| M/Z | Theoretical m/z of the ion |
| Charge | Charge of the ion |
| Observed Mass | Mass of the ion (Da) |
| Compensation Voltage | FAIMS compensation voltage (0 for data without FAIMS). Each compensation voltage of an ion has its own row |
| Probability | Highest probability of the PSMs of the ion |
| Expectation | Lowest expectation value of the PSMs of the ion |
| Spectral Count | Number of PSMs of the ion |
| Apex Retention Time, Apex Scan Number, Retention Time Start, Retention Time End, Retention Time FWHM, Traced Scans | MS1 peak of the ion, as in psm.tsv |
| Intensity | MS1 intensity of the ion, from IonQuant |
| Match Type | How the ion was found in this experiment: **MS/MS** (identified from an MS/MS spectrum), **MBC** (match-between-charges: the same peptide was identified with another charge in the same run), or **MBR** (match-between-runs: transferred from another run). MBC and MBR ions have no probability, and a spectral count of 0 |
| Assigned Modifications, Observed Modifications | As in psm.tsv |
| Protein, Protein ID, Entry Name, Gene, Protein Description, Mapped Genes, Mapped Proteins | As in psm.tsv |
| Localization | Localization of each modification of the ion, as the modification followed by the peptide with the localization probability of each possible site: `M:15.9949@AAADLM(1)AYCEAHAK;`. From PTMProphet-rs if it was run, otherwise each modification of a residue has a probability of 1 |

### peptide.tsv
Each row of `peptide.tsv` is a peptide sequence. All the ions of a peptide, with any modifications and charges, are combined in one row.

| Column | Contents |
|---|---|
| Peptide | Sequence of the peptide, without modifications |
| Prev AA, Next AA, Start, End, Peptide Length | As in ion.tsv |
| Charges | Charges of the ions of the peptide |
| Probability | Highest probability of the PSMs of the peptide |
| Spectral Count | Number of PSMs of the peptide |
| Intensity | Sum of the intensities of the three most intense ions of the peptide |
| Match Type | **MS/MS** or **MBR**, as in ion.tsv |
| Assigned Modifications, Observed Modifications | Modifications of all the ions of the peptide |
| Protein, Protein ID, Entry Name, Gene, Protein Description, Mapped Genes, Mapped Proteins | As in psm.tsv |

The tables above are ion.tsv and peptide.tsv as IonQuant writes them. In analyses without IonQuant, such as DIA workflows, both files are as Philosopher writes them: they have *Qvalue*, *Class*, *Is Decoy*, and *Is Contaminant* columns, and no *Match Type*, *Localization*, or MS1 peak columns.

### protein.tsv
Each row of `protein.tsv` is a protein (or a group of proteins that cannot be told apart).

| Column | Contents |
|---|---|
| Protein | Header of the protein |
| Protein ID, Entry Name, Gene | Accession number, entry name, and gene name of the protein |
| Length | Number of residues of the protein |
| Is Decoy, Is Contaminant | Whether the protein is a decoy, and whether it is a common contaminant |
| Organism | Species of the protein |
| Protein Description | Name of the protein |
| Protein Existence | [Evidence](https://www.uniprot.org/help/protein_existence) for the existence of the protein, from the FASTA header |
| Coverage | Percentage of the protein sequence covered by the identified peptides |
| Protein Probability | Probability of the protein, from ProteinProphet |
| Top Peptide Probability | Highest probability of the peptides of the protein |
| Protein Qvalue | q-value of the protein |
| Total Peptides | Number of peptides (sequences) that map to the protein, including peptides that protein inference assigned to another protein |
| Unique Peptides | Number of peptides that map only to this protein |
| Razor Peptides | Number of peptides that support the protein: the unique peptides, and the shared peptides that protein inference assigned to this protein |
| Total Spectral Count, Unique Spectral Count, Razor Spectral Count | Number of PSMs of the total, unique, and razor peptides |
| Total Intensity, Unique Intensity, Razor Intensity | Intensity of the protein, from the total, unique, and razor peptides |
| Razor Assigned Modifications, Razor Observed Modifications | Modifications of the razor peptides |
| Indistinguishable Proteins | Other proteins that are supported by the same peptides, and cannot be told apart from the protein |

## Label-free quantification reports
IonQuant combines the experiments of a label-free analysis in the reports below, which are written to the output folder. Each report has a set of columns for each experiment, named after the experiment: for an experiment named *IDHmut_1*, the columns *IDHmut_1 Spectral Count*, *IDHmut_1 Intensity*, and so on. The intensities are normalized between the runs, unless *Normalize intensity across runs* is unchecked on the Quant tab.

### combined_ion.tsv
Each row is a peptide ion (a peptide sequence with a given set of modifications and a given charge).

| Column | Contents |
|---|---|
| Peptide Sequence, Modified Sequence, Prev AA, Next AA, Start, End, Peptide Length, M/Z, Charge, Compensation Voltage | As in [ion.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#iontsv) |
| Assigned Modifications | Modifications of the ion |
| Protein, Protein ID, Entry Name, Gene, Protein Description, Mapped Genes, Mapped Proteins | As in psm.tsv |
| [experiment] Spectral Count | Number of PSMs of the ion in the experiment |
| [experiment] Apex Retention Time, Apex Scan Number, Retention Time Start, Retention Time End, Retention Time FWHM, Traced Scans | MS1 peak of the ion in the experiment |
| [experiment] Intensity | Intensity of the ion in the experiment |
| [experiment] Match Type | **MS/MS**, **MBC**, or **MBR** as in ion.tsv, or **unmatched** if the ion was not found in the experiment |
| [experiment] Localization | Localization of the modifications of the ion in the experiment, as in ion.tsv |

### combined_modified_peptide.tsv
Each row is a peptide with a given set of modifications. The ions of the peptide with different charges are combined.

| Column | Contents |
|---|---|
| Peptide Sequence, Modified Sequence, Prev AA, Next AA, Start, End, Peptide Length | As in ion.tsv |
| Charges | Charges of the ions of the modified peptide |
| Assigned Modifications | Modifications of the peptide |
| Protein, Protein ID, Entry Name, Gene, Protein Description, Mapped Genes, Mapped Proteins | As in psm.tsv |
| [experiment] Spectral Count | Number of PSMs of the modified peptide in the experiment |
| [experiment] Intensity | Intensity of the modified peptide in the experiment |
| [experiment] MaxLFQ Intensity | Intensity of the modified peptide from the MaxLFQ algorithm. Only if *Add MaxLFQ* is checked on the Quant tab |
| [experiment] Match Type | **MS/MS**, **MBR**, or **unmatched** |
| [experiment] Localization | Best localization of the modifications among the ions of the peptide in the experiment |

### combined_peptide.tsv
Each row is a peptide sequence. All the forms of the peptide, with any modifications and charges, are combined.

| Column | Contents |
|---|---|
| Peptide Sequence, Prev AA, Next AA, Start, End, Peptide Length | As in ion.tsv |
| Charges | Charges of the ions of the peptide |
| Protein, Protein ID, Entry Name, Gene, Protein Description, Mapped Genes, Mapped Proteins | As in psm.tsv |
| [experiment] Spectral Count | Number of PSMs of the peptide in the experiment |
| [experiment] Intensity | Intensity of the peptide in the experiment |
| [experiment] MaxLFQ Intensity | Intensity of the peptide from the MaxLFQ algorithm. Only if *Add MaxLFQ* is checked |
| [experiment] Match Type | **MS/MS**, **MBR**, or **unmatched** |

### combined_protein.tsv
Each row is a protein (or a group of proteins that cannot be told apart). For most analyses, this is the report to start with: open it in [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/), together with experiment_annotation.tsv, for a statistical comparison of the samples.

| Column | Contents |
|---|---|
| Protein, Protein ID, Entry Name, Gene | As in protein.tsv |
| Protein Length | Number of residues of the protein |
| Organism, Protein Existence | As in protein.tsv |
| Description | Name of the protein |
| Protein Probability | Probability of the protein, from ProteinProphet, with the evidence of all the experiments combined |
| Top Peptide Probability | Highest probability of the peptides of the protein |
| Combined Total Peptides | Number of peptides (sequences) that map to the protein, in all experiments |
| Combined Spectral Count, Combined Unique Spectral Count, Combined Total Spectral Count | Number of PSMs of the razor, unique, and total peptides of the protein, in all experiments (see [protein.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#proteintsv) for razor, unique, and total peptides) |
| [experiment] Spectral Count, [experiment] Unique Spectral Count, [experiment] Total Spectral Count | The same, in the experiment |
| [experiment] Intensity | Intensity of the protein in the experiment, from the intensities of its ions. Which peptides are used is set by *Peptide-protein uniqueness* on the Quant tab (unique and razor peptides by default) |
| [experiment] MaxLFQ Intensity | Intensity of the protein from the MaxLFQ algorithm, from the same ions. Only if *Add MaxLFQ* is checked |
| Indistinguishable Proteins | Other proteins that are supported by the same peptides |

### combined_site.tsv
Each row is a modified site: a residue of a protein that carries a given modification. The report covers the modifications localized by PTMProphet-rs if it was run, otherwise all the modifications of residues. Sites with a localization probability below the *Min site probability* of the Quant tab are left out.

| Column | Contents |
|---|---|
| Index | The protein accession number, the residue, and its position in the protein: `A0A0C4DH31_C115` (`_n` and `_c` mark protein termini). Sites with different modifications can have the same index |
| Modification | The modification of the site, as residues and mass: `C:57.0215` |
| Gene, Protein, Protein ID | As in psm.tsv |
| Peptide | The peptides that carry the site, separated by semicolons, with the site in lowercase: `SDDTAVYYcAR` |
| Best Localization Probability | Highest localization probability of the site in any experiment |
| [experiment] Localization Probability | Highest localization probability of the site in the experiment (0 if it was not found there) |
| [experiment] Intensity | Intensity of the site in the experiment |
| [experiment] MaxLFQ Intensity | Intensity of the site from the MaxLFQ algorithm. Only if *Add MaxLFQ* is checked |

### msstats.csv
`msstats.csv` is the input file for statistical analysis with [MSstats](https://msstats.org/) (see the [MSstats tutorial](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html)). Each row is the intensity of a peptide ion in a run.

| Column | Contents |
|---|---|
| ProteinName | Header of the protein of the peptide |
| PeptideSequence | Sequence of the peptide with its modifications |
| Protein.Start, Protein.End | Positions of the peptide in the protein |
| PrecursorCharge | Charge of the ion |
| FragmentIon, ProductCharge | NA (precursor-level data) |
| IsotopeLabelType | L |
| Condition, BioReplicate | Condition and replicate of the run, from the name of its experiment, if it has the form `<condition>_<replicate>` (for example, *IDHwt_4*) |
| Run | Name of the run (spectral file) |
| Intensity | Intensity of the ion in the run (NA if it was not found) |

When the peptides carry modifications, IonQuant also writes `msstats_ptm.csv`, the input for [MSstatsPTM](https://www.bioconductor.org/packages/release/bioc/html/MSstatsPTM.html), which adds a column for each modification with the localized peptide.

## Isobaric labeling (TMT and iTRAQ) reports
TMT-Integrator combines the reporter ion intensities of all the plexes and writes its reports to the `tmt-report` folder. The name of each report gives its type, its level, and its normalization: `<type>_<level>_<normalization>.tsv`, for example `abundance_gene_MD.tsv`. See the [TMT tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html) for the settings.

| Part of the name | Values |
|---|---|
| Type | **ratio**: log2 ratio of each sample to the reference of its plex (the reference sample, or the average of all the channels of the plex with a virtual reference). **abundance**: the ratio plus the log2 intensity of the reference (the *ReferenceIntensity* column), an estimate of the log2 abundance in each sample |
| Level | **gene**, **protein**, **peptide**, and **modified-peptide**, or, for modified sites, **multi-site** and **single-site** (see below) |
| Normalization | **None**, **MD** (median centering), or **GN** (median centering and variance scaling), as set by *Normalization* on the Quant tab (*All* writes all three) |

The levels that are written are set by *Group by* on the Quant tab. *All* writes the gene, protein, and peptide reports, and:
* without a *Mod tag* (*none*, with *Min site probability* -1): the modified-peptide report;
* with a *Mod tag*, such as `S(79.9663),T(79.9663),Y(79.9663)` for phosphorylation: the multi-site and single-site reports of that modification.

Each report has a column for each sample, named as in the annotation files, with the normalized log2 ratio or abundance of the sample. The reference channels are not listed. The other columns are:

| Column | Reports | Contents |
|---|---|---|
| Index | All | Identifier of the row: the gene name (gene), the protein accession number (protein), the protein accession number and the peptide (peptide and modified-peptide), or the protein accession number and the sites (multi-site and single-site, see below) |
| NumberPSM | gene, protein | Number of PSMs used for the quantification |
| Gene, ProteinID | Gene (all but gene), ProteinID (all but protein) | Gene and accession number of the protein |
| Protein, Protein ID, Entry Name, Protein Description, Organism, Indistinguishable Proteins | protein | As in protein.tsv |
| Peptide | peptide, modified-peptide, sites | Sequence of the peptide. In the site reports, the localized sites are in lowercase, and the peptides of the row are separated by semicolons |
| Assigned Modification | modified-peptide | Modifications of the peptide |
| SequenceWindow | peptide, modified-peptide, sites | The peptide with the 7 residues before and after it, separated by periods. In the single-site report, the 15 residues centered on the site |
| Start, End | peptide, modified-peptide, sites | Positions in the protein |
| MaxPepProb | All | Highest probability of the PSMs used for the quantification |
| Spectrum Number | peptide, modified-peptide, sites | Number of PSMs used for the quantification of the row |
| Mapped Genes, Mapped Proteins | peptide, modified-peptide, sites | As in psm.tsv |
| ReferenceIntensity | All | log2 intensity of the reference: the reference sample if one was defined, otherwise the average of all the channels of the plex. With several plexes, the average over the plexes |

In the **multi-site** report, each row is a peptide region with a given number of modifications. Its index gives the positions of the first and last residues that could carry the modification, the number of modifications, the number of those that were localized, and the localized sites: `P07910_253_260_2_2_S253S260` is the region from S253 to S260 of HNRNPC with two phosphorylations, both localized, at S253 and S260. In the **single-site** report, each row is a localized site (`P07910_S253`). In workflows with a *Mod tag*, the index, *Start*, and *End* of the peptide report also give the region of the residues that could carry the modification. See [Multi-site and single-site reports](https://fragpipe.nesvilab.org/docs/tutorial_tmt-2plexes.html#multi-site-and-single-site-reports) in the multiple-plex TMT tutorial for an example.

## MS1 labeling (SILAC and dimethyl) reports
In MS1 labeling workflows, psm.tsv, ion.tsv, peptide.tsv, and protein.tsv treat each labeled form of a peptide as a separate peptide, with the labels as modifications. IonQuant pairs the labeled forms and writes their intensities and ratios to the reports below. See the [SILAC tutorial](https://fragpipe.nesvilab.org/docs/tutorial_silac.html).

Each run has its own reports, in the folder of its experiment: `<run>_ion_label_quant.tsv`, `<run>_modified_peptide_label_quant.tsv`, and `<run>_protein_label_quant.tsv`. When experiments are set on the Workflow tab, the output folder also has `combined_ion_label_quant.tsv`, `combined_modified_peptide_label_quant.tsv`, and `combined_protein_label_quant.tsv`, which combine all the experiments, with the intensity, ratio, and match type columns repeated for each experiment.

The label columns are named after the labels used: *Light* (L), *Medium* (M), and *Heavy* (H). With only light and heavy labels, there are no medium columns.

### ion_label_quant.tsv
Each row is a peptide ion, with its labeled forms.

| Column | Contents |
|---|---|
| Peptide Sequence, Modified Peptide, Prev AA, Next AA, Start, End, Peptide Length, Charge, Compensation Voltage | As in ion.tsv |
| Label Count | Number of labeled sites of the peptide |
| [label] Modified Peptide | The peptide with its modifications and labels. Empty if the labeled form was not found |
| [label] Intensity | Intensity of the labeled form |
| Log2 Ratio ML, Log2 Ratio HL, Log2 Ratio HM | log2 ratios between the labeled forms (medium to light, heavy to light, heavy to medium), median-centered |
| Pearson Correlation LM, Pearson Correlation LH, Pearson Correlation MH | Similarity of the elution profiles of the labeled forms |
| [label] Apex Retention Time | Retention time of the apex of the labeled form's MS1 peak |
| [label] Apex Ion Mobility | Ion mobility of the apex (timsTOF data) |
| [label] Match Type | How the labeled form was found: as in ion.tsv, or **requantify** if it was not identified, but quantified at the mass expected from the identified form with another label |
| Protein, Protein ID, Entry Name, Gene, Protein Description, Mapped Genes, Mapped Proteins | As in psm.tsv |

### modified_peptide_label_quant.tsv
Each row is a peptide with a given set of modifications (other than the labels), with its labeled forms. The ions of the peptide with different charges are combined.

| Column | Contents |
|---|---|
| Peptide Sequence, Modified Peptide, Prev AA, Next AA, Start, End, Peptide Length | As in ion.tsv |
| Charges, Compensation Voltages | Charges and FAIMS compensation voltages of the ions of the peptide |
| Label Count, [label] Modified Peptide | As in ion_label_quant.tsv |
| Log2 Ratio ML, Log2 Ratio HL, Log2 Ratio HM | log2 ratios between the labeled forms, median-centered |
| Best Pearson Correlation LM, LH, MH | Highest similarity of the elution profiles of the labeled forms among the ions of the peptide |
| [label] Match Type | As in ion_label_quant.tsv |
| Protein, Protein ID, Entry Name, Gene, Protein Description, Mapped Genes, Mapped Proteins | As in psm.tsv |

### protein_label_quant.tsv
Each row is a protein.

| Column | Contents |
|---|---|
| Protein, Protein ID, Entry Name, Gene, Protein Description | As in protein.tsv |
| Ratios ML, Ratios HL, Ratios HM | Number of ratios used for the protein |
| Median Log2 Ratios ML, Median Log2 Ratios HL, Median Log2 Ratios HM | Median of the log2 ratios of the ions of the protein |

## PTM-Shepherd reports
In open and mass-offset searches, [PTM-Shepherd](https://github.com/Nesvilab/PTM-Shepherd) summarizes the mass shifts (delta masses) of the PSMs, and writes its reports to the `ptm-shepherd-output` folder. The mass shifts are annotated with the [Unimod](https://www.unimod.org/modifications_list.php) modifications of the same mass. These annotations are not definitive chemical identities: use them as a starting point, together with the localization and amino acid enrichment information. Unless stated otherwise, values are summed over all the experiments. In glycoproteomics workflows, PTM-Shepherd writes the assigned glycans to psm.tsv instead.

### global.profile.tsv
Each row of `global.profile.tsv` is a mass shift detected as a peak in the delta mass histogram. Not all PSMs are in this table.

| Column | Contents |
|---|---|
| peak_apex | Apex of the mass shift peak (Da) |
| peak_lower, peak_upper | Lower and upper bounds of the peak (Da), from the precursor tolerance or an adjacent peak |
| PSMs | Number of PSMs in the peak |
| peak_signal | Prominence of the peak. Peaks in noisy regions of the histogram get lower values |
| percent_also_in_unmodified | Percentage of the PSMs of the peak whose peptide was also found unmodified (with a mass shift of 0) |
| mapped_mass_1 | Unimod modifications of this mass, separated by "/" |
| mapped_mass_2 | If the mass shift is the sum of two modifications, the Unimod modifications of the second |
| similarity | Average similarity of the spectra of the modified peptides to the spectra of the same peptides unmodified (same charge) |
| rt_shift | Average retention time shift of the modified peptides relative to the same peptides unmodified (in the same run). Usually in seconds |
| int_log2fc | log2 fold change of the intensity of the modified peptides relative to the same peptides unmodified. Artifacts of sample preparation tend to have low values |
| localized_PSMs | Number of PSMs whose mass shift could be localized to a residue (at least one more matched fragment ion) |
| n-term_localization_rate | Percentage of the PSMs with the mass shift localized at the N-terminus |
| AA1, AA1_enrichment_score, AA1_psm_count | The residue most enriched in localizations of the mass shift, its enrichment score (the odds of the mass shift being localized to it rather than to other residues), and the estimated number of PSMs with the mass shift on it |
| AA2..., AA3... | The same, for the second and third most enriched residues |
| [experiment]_PSMs | Number of PSMs in the peak, in the experiment |
| [experiment]_percent_PSMs | The same, as a percentage of all the PSMs of the experiment |
| [experiment]_peptides | Number of peptide sequences in the peak, in the experiment |
| [experiment]_percent_also_in_unmodified | Percentage of the peptides of the peak that were also found unmodified, in the experiment |

### global.diagmine.tsv
If diagnostic feature mining is turned on, each row of `global.diagmine.tsv` is a diagnostic feature of a mass shift. Only mass shifts with diagnostic features are listed. See the [diagnostic feature discovery tutorial](https://fragpipe.nesvilab.org/docs/tutorial_diagnostic_mining.html).

| Column | Contents |
|---|---|
| peak_apex | Apex of the mass shift peak (Da), as in global.profile.tsv |
| mod_annotation | Unimod annotation of the mass shift. If it is the sum of two modifications, both are listed, separated by a semicolon |
| ion_type | **diagnostic** (a diagnostic ion, found at a fixed m/z in the spectra), **peptide** (a peptide remainder mass: the peptide plus part of the mass shift), or an ion series (such as **b** or **y**: fragment remainder masses, fragment ions shifted by part of the mass shift) |
| mass | m/z of a diagnostic ion, or the remainder mass of a peptide or fragment remainder |
| delta_mod_mass | Mass lost from the mass shift to give the remainder mass (remainder masses only) |
| remainder_propensity | Average percentage of the ions of the series that carry the remainder mass (fragment remainder masses only) |
| percent_mod, percent_unmod | Percentage of the spectra of modified and unmodified peptides in which the feature is found |
| avg_charge | Average charge of the modified peptides |
| avg_intensity_mod, avg_intensity_unmod | Average intensity of the feature in the spectra of modified and unmodified peptides in which it is found |
| intensity_fold_change | Fold change of the intensity of the feature in modified relative to unmodified peptides, over all spectra |
| auc | Area under the ROC curve of the feature's intensity as a classifier of modified and unmodified spectra |

### global.modsummary.tsv
Each row of `global.modsummary.tsv` is a modification (Unimod annotation), with the PSMs of all the mass shifts annotated with it.

| Column | Contents |
|---|---|
| Modification | Name of the modification, as in global.profile.tsv |
| Mass Shift | Mass of the modification (Da) from Unimod, or the peak apex of an unannotated mass shift |
| [experiment]_PSMs | Number of PSMs with the modification in the experiment, from all the rows of global.profile.tsv where it appears (for example, *Methylation* includes the PSMs of *Methylation* and of *Methylation + First isotopic peak*) |
| [experiment]_percent_PSMs | The same, as a percentage of all the PSMs of the experiment |

## Summary, logs, and settings

| File | Contents |
|---|---|
| fragpipe-report.pdf | Summary of the run, written by FragViz when the run has finished: the numbers of identifications, the experiment design, the settings, the time taken by each step, the distributions of the PSM scores and errors, mass calibration, PSM validation, and a page for each run |
| log_\<date\>_\<time\>.txt | Log of the run, with every command and its output. Saved when the run ends (a [headless run](https://fragpipe.nesvilab.org/docs/tutorial_headless.html) writes it as the run goes); use **Export log** on the Run tab to save it at any other time, for example to report a problem |
| filter.log | Numbers of PSMs, ions, peptides, and proteins that passed the FDR filter, in each experiment folder |
| fragpipe.workflow | All the settings of the run. Load it on the Workflow tab to repeat the analysis |
| fragpipe-files.fp-manifest | The input files of the run, with their experiments, bioreplicates, and data types. Load it on the Workflow tab with **Load manifest** |
| fragpipe.job | The run as a job of the Run tab's queue, or for a [batch run](https://fragpipe.nesvilab.org/docs/tutorial_batch.html) |
| fragpipe-progress.tsv | The steps of the run, and whether each has finished. A run that failed or was stopped can be resumed from its first unfinished step (`--resume` in [headless mode](https://fragpipe.nesvilab.org/docs/tutorial_headless.html), or **Resume** in the Run tab's queue) |
| experiment_annotation.tsv | The samples and conditions of the experiments, for [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/) |
| sdrf.tsv | The experiment design in the [SDRF](https://github.com/bigbio/proteomics-sample-metadata) format |
| annotation.txt | Sample of each channel of a plex, in isobaric labeling workflows (in the folder of the plex's spectral files) |
| fragger.params, tmt-integrator-conf.yml, shepherd.config, msbooster_params.txt | Parameter files of MSFragger, TMT-Integrator, PTM-Shepherd, and MSBooster |
| protein.fas | Sequences of the identified proteins, in FASTA format |
| reprint.int.tsv, reprint.spc.tsv | Protein intensities and spectral counts for [REPRINT](https://reprint-apms.org/) (affinity purification data) |

## Intermediate files
When a run has finished, FragPipe deletes the files that nothing else needs, such as the calibrated spectra. Check **Delete temp files** on the Run tab to delete the .pepXML and .pin files as well.

| File | Contents |
|---|---|
| \<run\>.pepXML | PSMs from the MSFragger search |
| \<run\>.pin, \<run\>_edited.pin | PSMs from the MSFragger search for Percolator, and with the MSBooster features added |
| \<run\>_uncalibrated.mzML | Spectra of a Thermo .raw file, converted by MSFragger for the other tools (next to the .raw file) |
| MSBooster folder | Spectra and retention times predicted by MSBooster |
| interact-\<run\>.pep.xml, interact-\<run\>.mod.pep.xml | PSMs with the probabilities from PSM validation, and with the PTMProphet-rs localization (.mod.pep.xml) |
| combined.prot.xml | Proteins inferred by ProteinProphet |
| peptide_target_decoy.parquet | Target and decoy peptides of an experiment, used by IonQuant for the peptide-level FDR across experiments |
| filelist_proteinprophet.txt, filelist_ionquant.txt, filelist_ptmprophet-rs.txt, modmasses_ionquant.txt | Lists of input files and modification masses passed to ProteinProphet, IonQuant, and PTMProphet-rs |
