# SILAC and dimethyl labeling quantification with FragPipe

In MS1 labeling experiments, each sample is labeled with a different isotopic form (light, medium, or heavy) of the same label, and the labeled samples are combined and analyzed together. Each peptide then appears in the MS1 scans as a set of peaks, one for each sample, separated by the mass differences of the labels. The intensities of these peaks give the relative abundance of the peptide in the samples.
In SILAC (stable isotope labeling by amino acids in cell culture), cells are grown with light or heavy lysine and arginine. In dimethyl labeling, the peptide N-termini and lysines are labeled chemically after digestion.

FragPipe identifies the labeled peptides with MSFragger, which searches the labels as variable modifications. **IonQuant** then finds the light, medium, and heavy forms of each peptide in each run, and reports their intensities and ratios at the ion, peptide, and protein levels.
This page describes the settings of the **SILAC3** workflow, and how to change them for other labels, such as dimethyl labeling. It has no example dataset.

An MS1 labeling analysis uses the following tools, each set up on its own tab of FragPipe:

| Step | Tool | FragPipe tab |
|---|---|---|
| Search | **MSFragger**: closed database search, with the labels as variable modifications | MSFragger |
| Validation | **MSBooster** (rescoring), **Percolator**, **ProteinProphet**, and **Philosopher**: 1% FDR at the PSM, ion, peptide, and protein levels | Validation |
| Quantification | **IonQuant**: intensities and ratios of the labeled forms of each peptide | Quant (DDA MS1) |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **Nothing to install or configure.** MSFragger, IonQuant, and Philosopher come with FragPipe, so they no longer have to be downloaded on the Config tab. See [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html).
> * **The Quant tab**: the IonQuant settings are now on the **DDA MS1** sub-tab of the **Quant** tab (previously the *Quant (MS1)* tab). See [Quantification settings](https://fragpipe.nesvilab.org/docs/tutorial_silac.html#quantification-settings).
> * **Label masses are checked before the run**: when **RUN** is clicked, FragPipe checks that each light, medium, and heavy mass matches a modification on the MSFragger tab, and names any mass that does not, so that the run does not fail at the quantification step.
> * **Combined reports filtered across experiments**: the combined label quantification reports keep only the peptides that pass the peptide-level FDR (set on the Validation tab) computed across all experiments together.
> * **PDF summary**: every run writes `fragpipe-report.pdf`, a summary of the identifications and quality metrics, to the output folder.

## Load the SILAC3 workflow and the data
FragPipe 25.0 includes all the tools this analysis needs, so nothing has to be set up on the Config tab. On the **Workflow** tab:

1. Choose **SILAC3** from the *Select a workflow* list. It is loaded at once, and its description is shown below the list. The workflow sets up a closed search with MSFragger with the medium and heavy SILAC labels as variable modifications, rescoring with MSBooster and Percolator, protein inference with ProteinProphet, FDR filtering with Philosopher, and quantification of the light, medium, and heavy forms of the peptides with IonQuant. For phosphopeptide-enriched samples, choose **SILAC3-phospho** instead.
2. Add the spectral files with **Add files** or **Add folder recursively**, or drag and drop them onto the file table. Thermo .raw and Bruker .d files are read directly (see [spectral file formats](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#before-you-start-spectral-file-formats)).
3. Give each file its own experiment, as the workflow description recommends for replicates and LC fractions: click **By file name** next to *Set experiments* to name the experiment of each file after the file, or **Consecutive** to number the experiments 1, 2, 3, and so on.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/silac-workflow-tab.png)

IonQuant pairs the labeled forms of each peptide within each run, and writes the reports of each run to the folder of its experiment. The combined reports, which put all the experiments side by side, are only written when the files have experiment names (see [Output files](https://fragpipe.nesvilab.org/docs/tutorial_silac.html#output-files)).

## Fetch a sequence database
On the **Database** tab, click **Download** to fetch a UniProt proteome with decoys and common contaminants added, or **Browse** to select a FASTA file from an earlier FragPipe analysis. A FASTA file of your own needs decoy sequences, which **Add decoys** adds. See [Specify a protein sequence database](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#specify-a-protein-sequence-database).

## Search and validation settings
The **MSFragger** tab shows the search settings loaded by the workflow: a closed search with ±20 ppm precursor and 20 ppm fragment mass tolerances (refined by mass calibration and parameter optimization), and fully tryptic peptides (*stricttrypsin*) of 7 to 40 residues with up to 2 missed cleavages. Carbamidomethylation of cysteine is a fixed modification.

The medium and heavy SILAC labels are variable modifications, so that a peptide can be identified in any of its labeled forms. The light forms carry no added mass, so they need no modification:

| Site | Mass delta | Label |
|---|---|---|
| K | 4.025107 | Medium lysine (K4) |
| R | 6.020129 | Medium arginine (R6) |
| K | 8.014199 | Heavy lysine (K8) |
| R | 10.008269 | Heavy arginine (R10) |

Methionine oxidation and protein N-terminal acetylation are the other variable modifications, with at most 5 variable modifications per peptide (*Max variable mods*).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/silac-msfragger-modifications.png)

The **SILAC3-phospho** workflow has the same settings, with phosphorylation of S, T, and Y (+79.96633) also enabled, and *Calibration and optimization* set to *Mass calibration* only. To change other search settings, see [Configure MSFragger search](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-msfragger-search).

The **Validation** tab shows the steps that score and filter the search results: rescoring with MSBooster, PSM validation with Percolator, protein inference with ProteinProphet, and filtering to 1% FDR at the PSM, ion, peptide, and protein levels. **PTM site localization** (PTMProphet-rs) is turned off in both workflows. To add the localization probabilities of the phosphorylation sites to psm.tsv with SILAC3-phospho, check it.

## Quantification settings
MS1 labeling quantification is set up on the **DDA MS1** sub-tab of the **Quant** tab, the same sub-tab as label-free quantification. The SILAC3 workflow turns on **Run IonQuant**, with **Labeling** selected instead of LFQ:

* **Light**, **Medium**, and **Heavy** describe the labels, as residues followed by their mass deltas, separated by semicolons: `K0;R0`, `K4.025107;R6.020129`, and `K8.014199;R10.008269`. `K0;R0` marks lysine and arginine as the labeled residues, with no added mass in the light form. Besides the amino acid letters, `n` stands for the peptide N-terminus, `c` for the C-terminus, and `*` for any amino acid.
* Each label mass other than 0 must match a modification on the MSFragger tab (a variable or fixed modification, or a mass offset) to within 0.001 Da. If one does not, FragPipe names it when **RUN** is clicked, and the run does not start.
* **Re-quantify**: when a peptide was identified in only some of its labeled forms, IonQuant also quantifies the other forms, at the masses expected from the labels. These forms are marked *requantify* in the match type columns of the reports.
* **Normalize intensity across runs** is checked, and **Match between runs (MBR)** is off.

The other settings, such as the m/z and retention time tolerances, are the same as for label-free quantification. Hover over a setting in FragPipe to see its description.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/silac-quant-tab.png)

## Other labels

### Light and heavy SILAC
For SILAC experiments with only light and heavy samples, load the SILAC3 workflow and remove the medium label:

1. On the **MSFragger** tab, uncheck the K 4.025107 and R 6.020129 rows of the variable modifications.
2. On the **DDA MS1** sub-tab of the **Quant** tab, clear the **Medium** field.

The reports then have light and heavy columns, and the heavy-to-light ratio only. For other labeled amino acids, enter their masses in both places.

### Dimethyl labeling
FragPipe has no built-in workflow for dimethyl labeling, but the SILAC3 workflow can be changed for it. The light and heavy dimethyl labels add 28.0313 and 36.07567 Da to the peptide N-terminus and to lysines:

1. On the **MSFragger** tab, uncheck the four SILAC labels in the variable modifications, and enter the two dimethyl labels in their place (edit the *Site* and *Mass delta* cells of a row) or in empty rows. The site `n^K` stands for the peptide N-terminus (`n^`) and lysine:

   | Site | Mass delta | Label |
   |---|---|---|
   | n^K | 28.0313 | Light dimethyl |
   | n^K | 36.07567 | Heavy dimethyl |

   ![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/silac-dimethyl-modifications.png)

2. On the **DDA MS1** sub-tab of the **Quant** tab, set **Light** to `Kn28.0313` and **Heavy** to `Kn36.07567`, and clear **Medium**.

   ![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/silac-dimethyl-quant-tab.png)

For triple dimethyl labeling, also add the medium label as a third variable modification (site `n^K`, mass delta 32.056407), and set **Medium** to `Kn32.056407`.
To reuse the changed settings, save them as a new workflow with **Save to built-in folder** or **Save to custom folder** on the Workflow tab.

### Other labels and workflows
* If a labeled residue also carries a fixed modification, enter the whole mass that psm.tsv reports for the residue: the fixed modification plus the label. For example, the **chemprot-ABPP-isoTOP** workflow quantifies light and heavy probes on carbamidomethylated cysteines with **Light** `C521.30742` and **Heavy** `C527.32123`.
* The chemoproteomics workflows **chemprot-ABPP-isoTOP**, **chemprot-ABPP-isoDTB**, **chemprot-ABPP-ipIAA**, and **chemprot-PAL** quantify light and heavy probes with IonQuant in the same way. See the [list of built-in workflows](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#chemoproteomics).
* For SILAC data acquired with DIA, use the [MultiplexedDIA-EmpLib](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html#multiplexeddia-emplib) workflow.
* Experiments that combine SILAC with TMT labeling are quantified by TMT-Integrator, set up in the *Hyperplexing* section of the DDA Isobaric sub-tab of the Quant tab (see the [TMT tutorial](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#tmt-integrator-settings)).

## Set the output location and run
On the **Run** tab, set the **Output dir** to a new folder for the results (its path must not contain spaces), and click **RUN**. When the run is finished, FragPipe writes a PDF summary of the run (fragpipe-report.pdf) to the output folder.
For more on the Run tab, see [Run FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#run-fragpipe).

## Output files
The output folder holds a folder for each experiment, with its psm.tsv, ion.tsv, peptide.tsv, and protein.tsv reports. In these reports, the labels are shown as modifications, like any other variable modification. To compare the labeled samples, use the label quantification reports of IonQuant:

| File | Contents |
|---|---|
| `<run>_ion_label_quant.tsv` | One row per peptide ion, with the intensity of each labeled form and the log2 ratios between them (medium to light, heavy to light, and heavy to medium), median-centered |
| `<run>_modified_peptide_label_quant.tsv` | The same for each modified peptide, combining its ions of different charges |
| `<run>_protein_label_quant.tsv` | One row per protein, with the median log2 ratios of its ions |
| combined_ion_label_quant.tsv, combined_modified_peptide_label_quant.tsv, combined_protein_label_quant.tsv | The same reports for all the experiments, side by side, in the output folder. They are only written when the files have experiment names |
| fragpipe-report.pdf | A summary of the identifications and quality metrics of the run |

`<run>` is the name of each spectral file, and its reports are in the folder of its experiment. With only light and heavy labels, the reports have no medium columns.
The columns of these reports are described in the output files guide: [ion_label_quant.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#ion_label_quanttsv), [modified_peptide_label_quant.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#modified_peptide_label_quanttsv), and [protein_label_quant.tsv](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#protein_label_quanttsv).

To browse the identified proteins, peptides, and their annotated spectra, open the results in FragViz with **Open FragViz** on the **Downstream** tab.
