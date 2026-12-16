# Using a custom mass offset workflow with FragPipe: RNA crosslinking analysis
[XRNAX](https://xrnax.net/) is a method for "unbiased" purification of protein-crosslinked RNA, which can be used to help probe and understand protein-RNA interactions. For this analysis, we will load a built-in workflow that searches the database with mass offsets that correspond to crosslinked RNA fragments. One can alternatively perform a fully open search (with the mass window set to -150, +1000 Da) as was done in the publication (citation below). However, mass offset searches are faster and more sensitive than performing a full open search, with the limitation that you can only find peptides with mass shifts specified in the offset list.

This tutorial will use the 'XRNAX-MassOffset' workflow to search a single .mzML spectral file of RNA-crosslinked tryptic peptides from an MCF7 cell line, acquired on a QExactive HF. Original publication: Trendel, Jakob, et al. "The human RNA-binding proteome and its dynamics during translational arrest." Cell 176.1-2 (2019): 391-403. The `20160530_QE1_JT_XRNAXpep_Trp_hydro.mzML` file you will need for this tutorial can be found from [PRIDE](https://www.ebi.ac.uk/pride/archive/projects/PXD010520).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * The RNA adduct masses are edited in the [mass offsets editor](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#the-mass-offsets-editor) (**Edit mass offsets...** on the MSFragger tab), where each offset can also be limited to certain residues.
> * The workflow validates the PSMs with **Percolator** instead of PeptideProphet, and quantifies the crosslinked peptides (label-free) with **IonQuant**.
> * **PTM-Shepherd** has moved to the **Open Search** sub-tab of the **Special Reports** tab, and the RNA adduct annotation file now comes with FragPipe. PTM-Shepherd also moves each RNA adduct from the *Delta Mass* column of psm.tsv to *Assigned Modifications*, so that IonQuant quantifies the peptide with its adduct (see [Quantify the crosslinked peptides](https://fragpipe.nesvilab.org/docs/tutorial_custom_mass_offset.html#quantify-the-crosslinked-peptides)).
> * **FragViz** shows the crosslinked peptides with their RNA adducts and annotated spectra, and lets you try an adduct on different residues of the peptide (see [Visualize the results in FragViz](https://fragpipe.nesvilab.org/docs/tutorial_custom_mass_offset.html#visualize-the-results-in-fragviz)).

### Centroid the data file
The MS1 scans of the mzML file on PRIDE are in profile mode, but FragPipe requires centroided spectra: with this file as it is, the run stops right away with the message "...has non-centroid scans". Before loading the file into FragPipe, centroid it with MSConvert, part of [ProteoWizard](https://www.proteowizard.org/download.html), following the [Thermo conversion instructions](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-thermo-raw-files-dda-or-dia-data-with-non-staggered-windows), with the downloaded mzML file as the input in place of a .raw file. Use vendor peak picking (the **peakPicking** filter with the default **Vendor** algorithm, applied to all MS levels), and choose a new folder (for example `centroided`) for the output so the original file is not overwritten. To do the same from a command prompt in the folder with the downloaded file, run:

```
msconvert.exe 20160530_QE1_JT_XRNAXpep_Trp_hydro.mzML --mzML --64 --zlib --filter "peakPicking true 1-" -o centroided
```

This writes the centroided file, with the same name, to the `centroided` subfolder. Use that file in the rest of the tutorial.

### Load the workflow
On the **Workflow** tab, select **XRNAX-MassOffset** from the workflow dropdown menu to load it. Drag and drop or use **Add files** to add the centroided file `20160530_QE1_JT_XRNAXpep_Trp_hydro.mzML` (from the `centroided` folder).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/xrnax-workflow-tab.png)

### Get a sequence database
You can download a human protein database file [using FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#specify-a-protein-sequence-database). On the **Database** tab, click the **Download** button and follow the prompts to use the default settings (reviewed human sequences with common contaminants and decoys). When it's finished, you should see that the `FASTA file path` now points to the new database.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/xrnax-database-tab.png)

### Inspect the search parameters
On the **MSFragger** tab, inspect the search parameters. The precursor mass tolerance is narrow (-10 to +10 ppm, with isotope errors 0/1/2), as in any mass offset search. The crosslinked RNA fragment masses are specified in the **Mass offsets and labile modifications** section of the **Advanced options** card: the summary shows that 31 mass offsets are searched, on any site. **Localize mass shift (LOS)** is checked, so MSFragger looks for the residue each RNA adduct is attached to, and **Report mass shift as a variable mod** is *No*, so MSFragger reports the adducts as delta masses. PTM-Shepherd turns them into modifications of the peptides before quantification (see [Quantify the crosslinked peptides](https://fragpipe.nesvilab.org/docs/tutorial_custom_mass_offset.html#quantify-the-crosslinked-peptides)).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/xrnax-msfragger-mass-offsets.png)

Click **Edit mass offsets...** to see the list of masses. These are RNA adducts: uridine monophosphate (324.0359 Da) and its cyclic phosphodiester (306.0253 Da), dinucleotides (611 to 669 Da) and trinucleotides (916 to 1014 Da), with and without water loss, and a cysteine adduct (151.994 Da). Offsets can be added, removed, or limited to certain residues in the **Sites** column. See the [mass offset tutorial](https://fragpipe.nesvilab.org/docs/tutorial_offset.html#the-mass-offsets-editor) for more on the editor.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/xrnax-mass-offsets-editor.png)

On the **Validation** tab, Percolator validates the PSMs, without rescoring by MSBooster, and the results are filtered to 1% FDR.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/xrnax-validation-tab.png)

### Set the custom annotation file
PTM-Shepherd, on the **Open Search** sub-tab of the **Special Reports** tab, summarizes the mass shifts found by the search. To supply names for the RNA adduct masses, we will give it a custom annotation file (a list of name-mass pairs), which comes with FragPipe: select **Custom annotation file**, click **Browse**, and choose `unimod_20191002_RNAadducts.txt` in the `resources\unimod` folder of your FragPipe installation (e.g., `C:\FragPipe\FragPipe-25.0\resources\unimod\unimod_20191002_RNAadducts.txt`).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/xrnax-ptmshepherd-tab.png)

### Quantify the crosslinked peptides
The workflow runs label-free quantification with IonQuant (the **DDA MS1** sub-tab of the **Quant** tab). IonQuant looks for each peptide at the mass of its sequence plus its *Assigned Modifications*. With the RNA adduct only in the *Delta Mass* column, it would look for a crosslinked peptide at the mass of the unmodified one. The workflow therefore has **Prepare PSM tables for IonQuant** checked, at the top of the **Open Search** sub-tab (see the picture above): before IonQuant runs, PTM-Shepherd moves each adduct in psm.tsv from *Delta Mass* to *Assigned Modifications*.

PTM-Shepherd always puts the adduct on a single site:

* the residue where MSFragger localized it, or the first of them if several residues fit equally well
* the next free residue, if that one already carries a modification, such as a carbamidomethylated cysteine
* the N-terminus of the peptide, if MSFragger could not localize the adduct

The site in *Assigned Modifications* is therefore not always a confident crosslinking site. The *MSFragger Localization* column shows all the residues that fit equally well (see [Visualize the results in FragViz](https://fragpipe.nesvilab.org/docs/tutorial_custom_mass_offset.html#visualize-the-results-in-fragviz)).

If you uncheck the box, the adducts stay in *Delta Mass*, and IonQuant quantifies the crosslinked peptides as if they were unmodified.

### Pick an output location and run
Now we can start the analysis from the **Run** tab after specifying an output location (you can make a new folder, e.g. 'fragpipe_RNA-crosslinking_results'). Click **RUN**; when the analysis is finished, 'ALL JOBS DONE' will be printed at the end of the text in the console.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/xrnax-run-tab.png)

## Examine the results
In the output location, you will find the PSM, ion, peptide, and protein tables (psm.tsv, ion.tsv, peptide.tsv, protein.tsv), and a `ptm-shepherd-output` folder with the PTM-Shepherd summary of the mass shifts ('global.profile.tsv' and 'global.modsummary.tsv'). A guide to all the output files can be found [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).

In psm.tsv, the RNA adduct of a PSM is in the *Assigned Modifications* column, with the other modifications of the peptide, and by itself in the *Assigned Mass Shift* column: `12F(306.0254)` is uridine phosphodiester on F12. *Delta Mass* holds only the remaining mass error. In ion.tsv, a peptide has a separate row, with its own intensity, for each adduct, site, and charge it was found with. The intensities in peptide.tsv and protein.tsv include the crosslinked forms.

### PTM-Shepherd summary of mass shifts
Open the 'global.profile.tsv' file (in Excel or similar) to inspect it. Each row is a mass shift found in the FDR-filtered PSMs, sorted from most to least prominent, with its name from the custom annotation file (`mapped_mass_1` and `mapped_mass_2` columns) and the residues it is localized to (`AA1`, `AA1_enrichment_score`, and the following columns). The contents of each column are described [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#globalprofiletsv). The top of the table should look similar to this (the exact PSM counts may differ a little between versions of the tools):

| Mass shift (Da) | Annotation | PSMs | Localized to |
|---|---|---|---|
| 306.0254 | uridine phosphodiester (cyclic U) | 741 | F (and M) |
| 324.0366 | Simulate peptide-RNA conjugates (U, uridine monophosphate) | 771 | Y (and M) |
| 630.0628 | UU | 615 | |
| 0.0002 | (unmodified peptides) | 485 | |
| 653.0902 | AU | 276 | |
| 669.0846 | GU | 264 | |
| 936.0888 | UUU | 230 | |
| 635.0784 | AU-H2O1 | 196 | |
| 959.1162 | AUU | 153 | |
| 612.0540 | UU-H2O1 | 141 | F |

Because XRNAX purifies crosslinked peptides, most PSMs carry an RNA adduct, and unmodified peptides are only the fourth most common entry. Uridine monophosphate (U, 'Simulate peptide-RNA conjugates' in Unimod) and uridine phosphodiester (cyclic U) are the top two entries, as in the [manuscript](https://doi.org/10.1016/j.cell.2018.11.004) (Figure 2B, shown below). The `AA1` and `AA1_enrichment_score` columns show that uridine phosphodiester predominantly localizes to phenylalanine, consistent with the enrichment observed in the manuscript, and uridine monophosphate to tyrosine. The dinucleotide and trinucleotide adducts (600-700 Da and 900-1015 Da) are found in many PSMs but rarely localized (see the `localized_PSMs` column). Further down the table, the adduct masses appear again with *First isotopic peak* in `mapped_mass_1` (e.g., 307.0292 with uridine phosphodiester in `mapped_mass_2`): these are PSMs whose precursor mass is one 13C isotope above the adduct mass.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/custom-offset-histogram.png)

'global.modsummary.tsv' gives the PSM count of each annotated modification, adding up all the rows of 'global.profile.tsv' that were mapped to it.

### Visualize the results in FragViz
To browse the crosslinked peptides and their spectra, click **Open FragViz** on the **Downstream** tab of FragPipe (or the FragViz logo of the run in the **Run queue** on the Run tab). In FragViz's **Results** tab, select a protein, then a peptide, to list its PSMs, or type a peptide sequence or gene into the search box at the top. The example below is the peptide IVGCSVHKGFAFVQYVNER of hnRNP C (HNRNPC), one of the most frequently crosslinked proteins in this dataset.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/xrnax-fragviz-results.png)

* The **Assigned Mass Shift** column of the PSMs table, added here with the **Columns** button, gives the RNA adduct of each PSM and the residue it was put on, which is also marked in the **Peptide** column (as is the carbamidomethylated C4). Here, the same peptide was found with uridine phosphodiester (306.0254), uridine monophosphate (324.0366), and AU dinucleotide (653.0902) adducts, among others. To list the PSMs with a particular adduct, click the funnel button in the header of the column and enter the mass in **Contains**.
* The **MSFragger Localization** column, added in the same way, shows where MSFragger localized the adduct: the residues in lower case. For the selected PSM (scan 28055), uridine phosphodiester is localized to F12, in the KGFAFVQY (RNP1) motif of hnRNP C's RNA recognition motif. Several residues in lower case mean the adduct could not be pinned to one of them. In scan 28155, for example, C4, S5, and V6 fit equally well, and the adduct was put on S5 because C4 is already modified.
* The **Sequence coverage** panel marks every residue that an adduct was put on, and lists the masses of the adducts above the sequence.

The spectrum is annotated with the adduct on the residue it was put on. The title shows the modified peptide, IVGCSVHKGFAF[453]VQYVNER (453 Da is phenylalanine plus the adduct), and the peptide drawn over the spectrum has a marker next to F12. The fragments support this site: y1 to y7 match without the adduct, and y8 to y12, which contain F12, match with it (m/z 1361 to 1764).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/xrnax-fragviz-localized.png)

To see how well the adduct fits another residue, drag its marker there. With the adduct on F10, for example, b10 and b11 no longer match, and the peaks at m/z 1361 and 1432 (y8 and y9 with the adduct) are no longer explained. This is a temporary "what-if" re-annotation (marked **edited**) that does not change the results, and **↺ reset** restores the original annotation.
