# Mass offset search for PTMs with FragPipe

Traditional closed search requires that precursor masses match the identified peptide within a small mass tolerance (e.g., +/-20 ppm), often with variable modifications allowed on only one or a few amino acid residues. In contrast, the open search strategy allows precursor masses to differ from the identified peptide by any mass within a large range (e.g., -150 to +500 Da). Mass offset search is an intermediate strategy, allowing selected mass differences (each within the precursor tolerance, e.g. 20 ppm) on any peptide match (far right, below).

<div align="center">
<img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/closed-open-offset_search.png" width="600px" align="middle"/>
</div>

The key difference between mass offset (and open) searches vs closed search is that only one mass offset is allowed per peptide, whereas multiple variable modifications
can be searched on a peptide. This prevents combinatorial expansion of the search space and allows searching for many masses (e.g., PTMs) at once. Mass offsets are a good fit for modifications that are too large, too varied, or too labile to search as variable modifications, such as glycans, ADP-ribosylation, chemical probes, or crosslinked RNA.

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **One mass offset list, edited in a table.** Each mass offset now carries its own allowed sites, diagnostic ions, peptide remainders (Y ions), and fragment remainders. The new mass offsets editor replaces the *Mass Offsets* and *Restrict delta mass to* boxes, the *Use Detailed Mass Offsets* option, and the global diagnostic, Y ion, and remainder boxes. See [The mass offsets editor](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#the-mass-offsets-editor).
> * **Labile search mode is set automatically** from the ions of the offsets, so different labile modifications can be searched together, each with its own ions. See the [labile search tutorial](https://fragpipe.nesvilab.org/docs/tutorial_labile.html).
> * **Faster entry of many offsets**: *Add common offset(s)*, *Paste masses*, and *Set sites and ions* in the editor, and .tsv/.csv tables that can be loaded and saved. See [Adding many offsets at once](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#adding-many-offsets-at-once).
> * **Adjust offset masses for fixed modifications**: offsets can be entered as the full modification of the unmodified residue, even on residues with a fixed modification (e.g., carbamidomethyl C). See [Fixed modifications](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#fixed-modifications-and-offset-masses).
> * **PTM-Shepherd** has moved to the **Open Search** sub-tab of the **Special Reports** tab (the PTMs tab is gone), and it now also summarizes searches that report mass offsets as variable modifications.
> * **FragViz** replaces the FragPipe-PDV viewer. See [Examine the results](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#examine-the-results).
> * Workflows, parameter files, and offset lists from earlier versions are converted automatically when loaded.

## Setting up mass offsets
FragPipe has several built-in workflows that search mass offsets (load them from the **Workflow** tab):

| Workflow | Searches |
|---|---|
| *Mass-Offset-CommonPTMs* | 86 common modifications and artifacts, each on its own sites (listed [here](https://fragpipe.nesvilab.org/docs/common_mass_offsets.html)). A good starting point for a custom mass offset search |
| *Labile_phospho*, *Labile_ADP-ribosylation* | Labile modifications, with their diagnostic and remainder ions (see the [labile search tutorial](https://fragpipe.nesvilab.org/docs/tutorial_labile.html)) |
| *XRNAX-MassOffset* | RNA-crosslinked peptides (see the [RNA crosslinking tutorial](https://fragpipe.nesvilab.org/docs/tutorial_custom_mass_offset.html)) |
| *glyco-...* | Glycans, loaded from a glycan database on the Glyco tab (see the [glyco tutorial](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html)) |

The mass offsets are set in the **Mass offsets and labile modifications** section of the **Advanced options** card of the **MSFragger** tab:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/offset-msfragger-mass-offsets.png)

* **Edit mass offsets...** opens the [mass offsets editor](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#the-mass-offsets-editor), where offsets are added, removed, and given their sites and ions.
* **Load...** and **Save...** read and write the offsets as a file (see [below](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#adding-many-offsets-at-once)). **Clear** removes all offsets, so that only unmodified peptides (or, in an open search, any delta mass) are searched. The **?** button opens a help page with examples.
* The summary under the buttons shows how many offsets are searched, on which sites, and the **labile search** mode (see [below](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#the-mass-offsets-editor)). Problems with the offsets, such as a fragment remainder that requires *Localize mass shift*, are listed in red under the panel.
* **Labile search settings** are only used, and only enabled, when at least one offset has diagnostic or remainder ions. They are described in the [labile search tutorial](https://fragpipe.nesvilab.org/docs/tutorial_labile.html#msfragger-settings-for-labile-search).
* **Localize mass shift (LOS)**, in the **Open search** section below, matches fragment ions shifted by the offset mass, which localizes the offset to a site in the peptide. It is recommended for all mass offset searches, and required for offsets with fragment remainders.

**NOTE:** the precursor mass tolerance (on the **Common options** card) must be a closed window (within 3 Da or 3000 ppm) to search non-zero mass offsets. A wider window is an open search, where every delta mass is searched and only the zero offset can be set (see the [open search tutorial](https://fragpipe.nesvilab.org/docs/tutorial_open.html#inspect-the-search-settings)).

### The mass offsets editor
Each row of the editor is one mass offset: a precursor mass shift that MSFragger searches for in addition to unmodified peptides (the **zero offset**, which is always searched).
Hover over a column header for a description of what goes in it, and over a highlighted cell for what is wrong with it. The editor checks the table as you edit and lists any problems (or notes) at the bottom; click a note to go to its cell.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/offset-mass-offsets-editor.png)

| Column | What it is |
|---|---|
| **Mass (Da)** | Required. The shift of the precursor mass. |
| **Sites** | Optional. Where the offset can be placed (see [Sites](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#sites)). Blank allows the offset anywhere. |
| **Diagnostic ions (m/z)** | Optional. Fragment ions (1+) of the modification itself, e.g. the 204.0867 oxonium ion of HexNAc. With a *Diagnostic ion minimum intensity* above 0, a spectrum is only searched for this offset if its diagnostic ions are found. |
| **Peptide remainders (Da)** | Optional. The parts of the modification that can stay on the intact peptide, matched as Y ions (peptide + remainder). Include 0 for the bare peptide. |
| **Fragment remainders (Da)** | Optional. The parts of the modification that stay on fragment ions (b, y, ...) containing the site, for the ion types in the *Labile fragment ion series*. 0 alone means the modification is lost from fragments entirely. Values other than 0 require *Localize mass shift (LOS)*. |
| **Searched as** | How the offset is searched, when the [fixed modification adjustment](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#fixed-modifications-and-offset-masses) changes it. |

An offset with only a mass (and, optionally, sites) is a regular mass offset: fragments containing the site are matched with the full offset mass. An offset with **diagnostic or remainder ions is labile**: it is scored with its own ions, and fragments containing the site are matched with its fragment remainders instead of the full mass. MSFragger's labile search mode is set from the offsets automatically and shown at the bottom of the editor and on the MSFragger tab:

* **off**: no offset has diagnostic or remainder ions.
* **labile**: every offset has them.
* **partial labile**: only some offsets have them, and each offset is searched as labile or not according to its own ions (as in the Mass-Offset-CommonPTMs workflow above, where ADP-ribosylation, glycans, and phosphorylation are labile and the other offsets are not).

Because every offset has its own ions, different labile modifications (or the same modification on different residues, where it fragments differently) can be searched together. See the [labile search tutorial](https://fragpipe.nesvilab.org/docs/tutorial_labile.html) for examples.

The buttons at the top add, duplicate, remove, and reorder rows. **Sort by mass** puts the zero offset first and the others in order of mass, and **Clear** removes every offset except the zero offset. Click **OK** to keep the changes.

### Sites
The **Sites** column limits where an offset can be placed. Blank allows the offset anywhere (on any residue, or not localized at all).

| Sites | Meaning |
|---|---|
| `STY` | Residues: S, T, or Y |
| `*` | Any residue (the offset must be localized to one) |
| `n^` &nbsp; `c^` | Any peptide N-terminus / C-terminus |
| `[^` &nbsp; `]^` | Any protein N-terminus / C-terminus |
| `nQ` &nbsp; `[M` &nbsp; `cK` | A residue at a terminus: Q at a peptide N-terminus, M at a protein N-terminus, K at a peptide C-terminus |
| `{N[^P][ST]}` | A **sequon**: a regular expression in braces, matched to the protein sequence around the peptide. The offset goes on the first residue of the match (here, N of N-X-S/T), or on the residue matched by the first capture group, e.g. `{[A-Z](T)P[A-Z]P}` |
| `-` | Added to other sites (e.g. `ST-`): also allow matches with the offset not localized to any site |
| `(name)` | An extended amino acid defined on the MSFragger tab under **Non-natural Amino Acids** |

Sites can be combined, e.g. `ST{N[^P][ST]}` or `K[^`. Offsets with diagnostic or remainder ions are always allowed to be unlocalized. Sequons cannot use the `^` or `$` anchors (use `n`, `c`, `[`, or `]` for termini) and are at most 64 characters long. The **?** button in the editor has more sequon examples.

### Adding many offsets at once
* **Add common offset(s)...**: choose one of the named offsets of the Mass-Offset-CommonPTMs workflow (listed [here](https://fragpipe.nesvilab.org/docs/common_mass_offsets.html)) to add it with its sites and ions. An offset that is already in the table is not added again.
* **Paste masses...** (or Ctrl+V in the table): paste or type a list of masses, e.g. a column copied from a spreadsheet. Rows of tab-separated columns, in the order of the table, keep their sites and ions. The new offsets can be added to the table or replace it, and can be given sites and ions as they are added:

   ![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/offset-paste-masses.png)

* **Set sites and ions...**: set the sites or any of the ion lists of the selected rows, or of all rows, at once. Each field can replace what the offsets have, be added to it, or be cleared, and fields left unchecked are not changed:

   ![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/offset-set-sites-and-ions.png)

* **Load...** and **Save...**: offsets can be saved to a tab- or comma-separated table (.tsv or .csv), edited in a spreadsheet, and loaded again, or loaded from a plain list of masses (.txt). A table has the columns in the order of the editor (mass, sites, diagnostic ions, peptide remainders, fragment remainders), or named in a header row; lines starting with `#` are ignored and several ions in a cell are separated by commas. An example table can be downloaded [here](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/files/mass_offsets_example.tsv) (use "save link as"):

| mass | sites | diagnostic ions | peptide remainders | fragment remainders |
|---|---|---|---|---|
| 0 | | | | |
| 15.9949 | M | | | |
| 79.96633 | ST | | | -18.01056 |
| 79.96633 | Y | 216.043 | | 79.96633 |
| 892.3172 | `{N[^P][ST]}` | 204.08667,366.13949 | 0,203.07937,406.15874 | 203.07937 |

Glycan databases loaded on the Glyco tab are also put in the mass offset list, with their sites and ions.

### Fixed modifications and offset masses
MSFragger searches peptides with the fixed modifications already applied, e.g. carbamidomethylated C (+57.02146). With **Adjust offset masses for fixed modifications** checked (the default), enter each offset as the full modification of the *unmodified* residue, and FragPipe works out what to search: for example, an offset of +100 on A and C, with C +57.02146 fixed, is searched as +100 on A and +42.97854 on C (shown in the **Searched as** column). Peptide and fragment remainders on those residues are shifted the same way; diagnostic ions are not.
Only residue sites are adjusted: terminal sites, sequons, offsets allowed anywhere, and the zero offset are searched as entered.

Uncheck the box if the masses are already shifts from the residues with their fixed modifications. The Mass-Offset-CommonPTMs workflow has it unchecked, so its offsets on C are shifts from carbamidomethyl C (e.g., -91.0092 on C is dehydroalanine).

## Options for reporting mass offsets
The **Report mass shift as a variable mod** option, in the **Open search** section of the MSFragger **Advanced options**, sets where the mass offsets are written in the result files.
This determines whether the offsets can be quantified and site-localized like variable modifications, and how they are handled by the validation tools, so choosing the correct setting is important:

| Setting | Where the offset is reported in psm.tsv | PeptideProphet extended mass model | Quantification and site localization of offsets |
|---|---|---|---|
| **No** | *Delta Mass* column only | Yes | No, unless PTM-Shepherd prepares the PSM tables for quantification (see below) |
| **Yes, remove delta mass** | *Assigned Modifications* (with the variable modifications); subtracted from *Delta Mass* | No | Yes |
| **Yes, keep delta mass** | Both *Assigned Modifications* and *Delta Mass* (reported twice) | Yes | Yes |

PTM-Shepherd can summarize the results with any of the three settings, as long as **Localize mass shift (LOS)** is enabled for the Yes settings.

For discovery searches (e.g., looking for many modifications as mass offsets), **No** is the simplest choice, since quantification is not required and the extended mass model in PeptideProphet models each mass shift separately.
With **No**, IonQuant quantifies a mass-shifted peptide as the unmodified peptide. To quantify it with its mass shift, check **Prepare PSM tables for IonQuant** at the top of the **Open Search** sub-tab of the **Special Reports** tab (the XRNAX-MassOffset workflow has it checked): PTM-Shepherd then moves each mass shift to *Assigned Modifications*, at the residue where MSFragger localized it, before IonQuant runs.
For searches considering a small number of offsets, or if quantification or site localization (e.g., by PTMProphet-rs on the Validation tab) of the offsets is desired, use one of the **Yes** options: keep delta mass if the extended mass model of PeptideProphet is needed, or remove delta mass if not (e.g., with Percolator, as in the Mass-Offset-CommonPTMs workflow).
The extended mass model is important if there is a wide range of abundances of the offsets (e.g., in glyco searches, where some glycans are extremely rare while others are quite common).

**NOTE:** FragViz annotates the labile ions of an offset in the spectrum viewer only for offsets reported in *Assigned Modifications* (one of the **Yes** settings).

## Example mass offset search
An example walking through a mass offset search is shown here. Parthenolide is a protein-reactive compound frequently used by cytoskeleton researchers to inhibit tubulin detyrosinases, but it is suspected to hit more than just those enzymes. Labeled peptides should have a +248.14125 Da mass shift, and we want to allow modification of any amino acid so we can learn more about parthenolide's specificity. This is a case for mass offset search.

The samples we will use for this tutorial are purified tubulin treated with either DMSO (control) or parthenolide, download `PRF_Q_2019_R_OHI_51_47069.mzML` and `PRF_Q_2019_R_OHI_51_47070.mzML` from [PRIDE](https://www.ebi.ac.uk/pride/archive/projects/PXD020113). Citation: Hotta, Takashi, et al. "Parthenolide Destabilizes Microtubules by Covalently Modifying Tubulin." Current Biology 31.4 (2021): 900-907.

### Example contents
* [Open FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#open-fragpipe)
* [Add the data and load the workflow](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#add-the-data-and-load-the-workflow)
* [Fetch a sequence database](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#fetch-a-sequence-database)
* [Customize the search settings](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#customize-the-search-settings)
* [Set the output location and run](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#set-the-output-location-and-run)
* [Examine the results](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#examine-the-results)

### Open FragPipe
When you launch FragPipe, check on the **Config** tab that the tools are set up. Please see the tutorials [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-fragpipe) and [here](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html) for more help. Python is not needed for this exercise.

### Add the data and load the workflow
1) On the **Workflow** tab, select the **Mass-Offset-CommonPTMs** workflow from the dropdown menu to load it.
2) Add the two mzML files (drag and drop, or **Add files**), and set the experiments: "DMSO" for the file ending 69, "PTL" (short for parthenolide) for the one ending 70.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/offset-workflow-tab.png)

### Fetch a sequence database
3) Now we need to select a protein sequence database. You can download a human database [using FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#specify-a-protein-sequence-database): on the **Database** tab, click **Download** and follow the prompts to use the default settings (reviewed human sequences with common contaminants and decoys). When it's finished, the `FASTA file path` points to the new database.

### Customize the search settings
4) On the **MSFragger** tab, in the **Modifications** card, methionine oxidation is already a variable modification. Because we want to allow parthenolide to label any residue (and because cysteines were alkylated after parthenolide was added), cysteine carbamidomethylation must be a variable modification instead of a fixed one. In an empty row of the **Variable modifications** table, check the box and enter site `C` and mass delta `57.02146`. Then, in the **Fixed modifications** table, set the mass delta of **C (cysteine)** to 0:

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/offset-parthenolide-modifications.png)

5) The Mass-Offset-CommonPTMs workflow searches 86 [common modifications](https://fragpipe.nesvilab.org/docs/common_mass_offsets.html), more than we need for this analysis. In the **Advanced options** card, click **Edit mass offsets...**, then **Clear** to remove all offsets except the zero offset (unmodified peptides). Click **Add row** and enter `248.14125` as the mass, leaving **Sites** blank to allow the parthenolide adduct on any residue (or use **Paste masses...**). Click **OK**. The summary on the MSFragger tab should now read "1 mass offset on any site".

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/offset-parthenolide-editor.png)

Please note: only peptides with the mass shifts in the list are searched (combinations of the offsets are not generated), along with unmodified peptides (or peptides modified only by variable modifications). Identification of mass-shifted peptides does not depend on identification of a corresponding unshifted peptide.

The workflow reports the offsets as variable modifications (**Report mass shift as a variable mod**: *Yes, remove delta mass*), so the parthenolide sites will be written to the Assigned Modifications column of the results, and validates PSMs with Percolator. PTM-Shepherd, on the **Open Search** sub-tab of the **Special Reports** tab, is set up to summarize the mass shifts, annotated with the **Common mass shifts** list; no changes are needed there.

### Set the output location and run
6) On the **Run** tab, choose a new folder for the output files, then click **RUN** and wait for the analysis to finish. When the run is finished, 'ALL JOBS DONE' will be printed at the end of the text in the console.

## Examine the results
In the output location, you will see subfolders containing individual results for DMSO and PTL (each with its psm.tsv, peptide.tsv, and protein.tsv), and a `ptm-shepherd-output` folder with PTM-Shepherd output files that summarize the mass shifts from both experimental conditions together. A guide to all the output files can be found [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).

* **PTM-Shepherd**: `global.profile.tsv` lists each mass shift found with its PSM counts in each experiment and the residues it localizes to; `global.modsummary.tsv` summarizes the counts by modification. See [this page](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#globalprofiletsv) for a description of the columns.
* **The PSM table**: with *Yes, remove delta mass*, the parthenolide adducts are in the **Assigned Modifications** column (e.g., `15C(248.1413)`), and the **MSFragger Localization** column shows the localized site in lower case. With *No*, the offset is only reported in the **Delta Mass** column.
* **FragViz**: click **Open FragViz** on the **Downstream** tab to open the results of the run. In FragViz, the PSMs table of the **Results** tab has the **ΔMass** and **Mods** (Assigned Modifications) columns, which can be filtered with the funnel button in their headers, e.g. to the PSMs with a 248.14 modification, and the annotated spectrum of the selected PSM shows the fragment ions that carry the modification. The **Summary** tab has a histogram of the delta masses of all PSMs. See the [RNA crosslinking example](https://fragpipe.nesvilab.org/docs/tutorial_custom_mass_offset.html#visualize-the-results-in-fragviz) for a walkthrough of FragViz with a mass offset search.
