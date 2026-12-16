# Open search for PTM discovery with FragPipe

The open search strategy allows large mass differences between unmodified peptide sequences and experimentally observed precursors, enabling discovery of post-translational modifications (PTMs) directly from the data without the need to specify them in the analysis. One common use for open searches is finding experimental artifacts that can be included in subsequent closed searches to increase proteome coverage. Many sample preparation methods can modify peptides and reduce the likelihood of recovering them in a typical search. One such protocol is formalin-fixed paraffin-embedding (FFPE), a widely used tissue preservation method. There are a few different modification palettes that have been suggested in the literature (Metz et al., J. Biol. Chem., 2004; Hood et al., Mol. Cell. Proteom., 2005; Zhang et al., Proteomics, 2015) and we are interested in knowing which of these modifications, if any, are most relevant to our data.

For this tutorial, we will use one run ([`2014-03-14-NSN-38B-2`, download from PRIDE](https://www.ebi.ac.uk/pride/archive/projects/PXD000743)) from an FFPE-preserved sample of amyloid deposits in eye tissues, acquired on a SCIEX TripleTOF, originally in .wiff format that needs to be [converted to .mzML by ProteoWizard](https://fragpipe.nesvilab.org/docs/tutorial_convert.html). (Publication: Nielsen, Nadia Sukusu, et al. "Insight into the protein composition of immunoglobulin light chain deposits of eyelid, orbital and conjunctival amyloidosis." Journal of proteomics & bioinformatics (2014).)

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **PTM-Shepherd** has moved to the **Open Search** sub-tab of the **Special Reports** tab (the PTMs tab is gone).
> * **Quantification of peptides with mass shifts**: PTM-Shepherd can now prepare the results of an open search for IonQuant (see [below](https://fragpipe.nesvilab.org/docs/tutorial_open.html#inspect-the-search-settings)).
> * **MSFragger removes open search artifacts** itself, using the Crystal-C algorithm, so Crystal-C is no longer a separate step.
> * **The mass offsets panel** on the MSFragger tab replaces the *Mass Offsets* box. In an open search it is left empty, or holds only the zero offset (see [below](https://fragpipe.nesvilab.org/docs/tutorial_open.html#inspect-the-search-settings)).
> * **FragViz** replaces the FragPipe-PDV viewer for browsing the results (see [Examine the results](https://fragpipe.nesvilab.org/docs/tutorial_open.html#examine-the-results)).

### Open FragPipe
1) When you launch FragPipe, check on the **Config** tab that the tools are set up. Please see the tutorials [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-fragpipe) and [here](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html) for more help. Python is not needed for this exercise.

### Add the data
2) On the **Workflow** tab, add the `2014-03-14-NSN-38B-2.mzML` file by dragging and dropping it into FragPipe (or with **Add files**). Since we are only analyzing a single file, we don't need to provide experiment or replicate labels.

### Load the Open workflow
3) FragPipe includes built-in workflows for many common analyses. It is recommended to use the default workflows as a starting point for any custom analyses. Since we will be doing an open search, select the **Open** workflow from the dropdown menu at the top of the page to load it. This configures FragPipe to run a complete open search workflow.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/open-workflow-tab.png)

### Fetch a sequence database
4) Now we need to select a protein sequence database. You can download a human database [using FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#specify-a-protein-sequence-database): on the **Database** tab, click **Download** and follow the prompts to use the default settings (reviewed human sequences with common contaminants and decoys).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/share-database-options.png)

Click **OK** to download the database. When it's finished, you should see that the `FASTA file path` now points to the new database.

### Inspect the search settings
5) Loading the workflow has already set up all the tabs for an open search, but let's have a look at the most important settings.

On the **MSFragger** tab, in the **Common options** card, a wide **Precursor mass tolerance** is set, from -150 Da to +500 Da: any peptide whose mass differs from the precursor by a mass in this range is a candidate, and the difference is reported as its delta mass. The isotope error is set to 0, because isotope errors are found as mass shifts of about 1 Da in an open search.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/open-msfragger-common-options.png)

In the **Advanced options** card, the **Mass offsets and labile modifications** section is empty (only the zero offset): every delta mass in the precursor window is searched, so no mass offsets are needed (and non-zero offsets cannot be set with an open precursor window). In the **Open search** section below it, **Localize mass shift (LOS)** is checked, which matches fragment ions shifted by the delta mass to find the residue it is on, and **Report mass shift as a variable mod** is set to *No*, so the mass shifts are reported in the *Delta Mass* column.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/open-msfragger-open-search.png)

> **Tip:** In an open search, the zero offset's sites and ions apply to the observed delta mass. Click **Edit mass offsets...** and give the zero offset sites or ions to limit where the delta mass is localized, or to score labile modifications: for example, the zero offset with sites `STY` and fragment remainders `-18.01056, 79.96633` lets the delta mass of phosphorylated peptides be matched on fragments with the phosphate lost (-H3PO4) or kept. See the [labile search tutorial](https://fragpipe.nesvilab.org/docs/tutorial_labile.html) for more on these ions.

On the **Validation** tab, PeptideProphet is set up for open search (`--masswidth 1000.0`, with the extended mass model that models the different mass shifts separately) and the PSMs, peptides, and proteins are filtered to 1% FDR. **PTM site localization** (PTMProphet-rs) is not used, as it does not work with open searches.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/open-validation-tab.png)

**PTM-Shepherd**, which summarizes the mass shifts found by the search, is on the **Open Search** sub-tab of the **Special Reports** tab. It is set up with the defaults for open search: the mass shifts it finds are annotated with Unimod modifications, and localized using the fragment ions (amino acid propensity analysis).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/open-ptmshepherd-tab.png)

The Open workflow does not quantify the peptides. To do so, check **Prepare PSM tables for IonQuant** at the top of this sub-tab, and **Run IonQuant** on the **DDA MS1** sub-tab of the **Quant** tab. PTM-Shepherd then writes the mass shift of each PSM into the *Assigned Modifications* column of psm.tsv, at the residue where MSFragger localized it, so that IonQuant quantifies the peptide with its mass shift. Otherwise, IonQuant would quantify it as the unmodified peptide. If you already know which modifications you are looking for, use a [mass offset search](https://fragpipe.nesvilab.org/docs/tutorial_offset.html) instead.

MSFragger also removes open search artifacts automatically, using the Crystal-C algorithm.

### Set the output location and run
6) On the **Run** tab, set the **Output dir** to a new folder (here, 'my_FFPE_results'), then click **RUN** and wait for the results.
To also create a FragViz project of the results, check **Save FragViz project** before running (it is not needed to view the results in FragViz). Every run writes a PDF summary of the run, `fragpipe-report.pdf`, to the output folder.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/open-run-tab.png)

When the run is finished, 'ALL JOBS DONE' will be printed at the end of the text in the console.

## Examine the results
In the output location ('my_FFPE_results' folder), you will find the results of the analysis. A guide to all the output files can be found [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html).

### PTM-Shepherd summary of mass shifts
In the `ptm-shepherd-output` folder, you will see PTM-Shepherd output files ('global.profile.tsv' and 'global.modsummary.tsv') that help interpret all the mass shifts identified from the open search. Open the 'global.profile.tsv' file (in Excel or similar) to inspect it. This file summarizes the mass shifts detected from all the FDR-filtered peptide-spectrum matches, sorted from most to least prominent. The contents of each column are described [here](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html#globalprofiletsv).

Since we are trying to find PTM artifacts that would increase our proteome coverage by including them in a subsequent search, we need two pieces of information: abundance and localization. As a rule of thumb, it is typically worth including modifications accounting for anything more than 1-2% of the total PSM count in subsequent searches. Here, that cutoff is roughly 30 PSMs, so we will look at the top 6 mass shifts (the exact PSM counts may differ a little between versions of the tools):

1. **0.0000: unmodified peptides, 775 PSMs**. Unmodified peptides should almost always be included in searches, and some tools expect them to be present.
2. **15.9956: oxidation or hydroxylation, 274 PSMs, localized to P**. A mass of 16 Da corresponds to a single oxidation event. Because oxidation of M is included as a variable modification in the search, most M oxidation shouldn't appear as a mass shift. P oxidation was not included as a variable mod, and consequently is showing up at pretty high levels, so it should be included in subsequent searches.
3. **31.9908: dihydroxy, 105 PSMs, no strong localization**. A mass of 32 Da corresponds to two oxidation events. Despite being listed in Unimod as a single modification, this can also be the result of two separate oxidation events on two residues. These two types of modifications can be differentiated from each other by their localization profiles. Mass shifts that are a single modification can generally be localized to their residues of origin. Mass shifts that are a combination of modifications on two separate residues cannot be localized well, because only ions downstream of both modified residues will be shifted by the entire mass shift. The lack of a strong localization profile here indicates that this mass shift is a combination of two separate oxidation events, and as such will probably be captured by the inclusion of the oxidized M and P mentioned above.
4. **14.0180: methylation, 68 PSMs, strongly localized to K**. A mass of 14 Da corresponds to a methylation event. This is straightforwardly and solely localized to K, and should be included as a variable modification in a subsequent search.
5. **196.0460: unannotated mass shift, 46 PSMs, strongly localized to R and moderately localized to E**. This mass shift doesn't appear to have an annotation in Unimod. This might be because it's actually a combination of modifications (which are more difficult to annotate) or a modification specific to this sample preparation method. One of the benefits of FragPipe is that unknown mass shifts can be easily incorporated without knowing their identities. When looking at individual residues, this modification only has 15 (R) and 11 (E) PSMs corresponding to each additional variable mod that would be added if this were included in a subsequent search. It might not be worth it to include these despite the total mass shift passing our threshold, because it introduces twice as much computational complexity to the search as a single residue would.
6. **28.0340: dimethylation, 36 PSMs, strongly localized to K**. A mass of just more than 28 Da corresponds to a di-methylation or ethylation event. Unlike the supposed dihydroxylation event listed above, this modification is clearly and strongly localized to a single residue. The implication is that it is actually a single PTM on a single residue rather than being a combination of two separate PTMs, and as such should be included in subsequent searches.
7. **\*27.9934: formylation, 14 PSMs, no localization profile.** \*This modification appears to be relatively rare in this dataset but is a useful demonstration of a common occurrence in open searches. A mass shift of just less than 28 Da corresponds to formylation. Notably, this mass shift doesn't have any localization profile. Aside from being a combination of modifications, as mentioned above, this can have two additional causes: labile modifications and diffuse localizations. Labile modifications can't be localized well because ions shifted by the mass shift don't exist in the spectrum. Variable modifications look for shifted ions in the spectrum, so they do a poor job of identifying labile modifications. Labile modifications are better searched for as [labile mass offsets](https://fragpipe.nesvilab.org/docs/tutorial_labile.html), where peptides are searched for at a shifted mass and fragment ions are matched without the mass shift (or with the part of the modification that remains on them). If this modification were identified at higher abundance, then it might be prudent to search for it as a mass offset rather than as a variable mod. Diffuse modifications (modifications that occur on a wide variety of residues) are also best searched for as a mass offset. Unlike variable modifications, where each residue that a PTM occurs on should be specified individually, mass offsets can be used to identify PTMs on any residue. If a modification isn't suspected to be labile but produces no strong localization profile, it may be diffusely targeted and can be comprehensively identified by using a [mass offset search](https://fragpipe.nesvilab.org/docs/tutorial_offset.html) (for non-labile modifications, localization is useful).

### Visualize the results in FragViz
To browse the identifications and their spectra, open the results in **FragViz**: click **Open FragViz** on the **Downstream** tab (or the FragViz logo of the run in the **Run queue** on the Run tab).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/ptm-downstream-fragviz.png)

* The **Result statistics** of FragViz's **Summary** tab include a histogram of the delta masses of all PSMs, where the mass shifts listed above show up as peaks. Zoom in with the mouse wheel or by dragging a box.
* In the **Results** tab, the PSMs table has a **ΔMass** column, which can be sorted or filtered (with the funnel button in its header) to show the PSMs with a particular mass shift. The **MSFragger Localization** column, which can be added with the **Columns** button, shows where MSFragger localized the mass shift (the residues in lower case).
* The spectrum of the selected PSM is annotated with its fragment ions. A delta mass that is not assigned to a residue is shown as an amber **Δ** disc to the left of the peptide sequence drawn over the spectrum: drag it onto a residue to see how the fragment ions match with the mass shift on that residue. This is a temporary "what-if" re-annotation that does not change the results, and **↺ reset** restores the original annotation.
