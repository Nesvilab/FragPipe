# Two-pass search for novel peptides and PTMs

A two-pass search looks for novel peptides (such as variant peptides) and PTMs in the spectra that a standard search does not identify:
1. The **first pass** searches all spectra for canonical peptides and common PTMs.
2. FragPipe writes the spectra that were not confidently identified to new "sub mzML" files.
3. The **second pass** searches only these spectra, for example against a database of variant sequences, or with more modifications.

Searching only the spectra that are left has a common problem: there are often too few good spectra among them to calibrate the masses well, or for Percolator to learn a good scoring model.
FragPipe therefore writes the sub mzML files from the mass-calibrated spectra of the first pass, and saves the Percolator models of the first pass for the second pass to use.

| Step | What to do | FragPipe tab |
|---|---|---|
| First pass | Run the workflow with **Write sub mzML** checked | Workflow, Database, Run |
| Second pass | Load the workflow and file list that the first pass wrote for the second pass, choose the database, and run | Workflow, Database, Run |

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **The Quant tab**: the TMT annotation is on the **DDA Isobaric** sub-tab of the **Quant** tab (previously the *Quant (Isobaric)* tab).

## Requirements
* **DDA data**: all files must have the DDA data type.
* **Spectral files in mzML, mzXML, or Thermo .raw format**: sub mzML files cannot be written from Bruker .d folders or .mgf files.
* **MSFragger** must run in the first pass, and PSMs should be validated with **Percolator**, so that its models can be used in the second pass. Most built-in DDA workflows, such as **Basic-Search**, **LFQ-MBR**, and **TMT10**, do both.

## First pass
1. On the **Workflow** tab, choose the workflow (for example **LFQ-MBR**), add the spectral files, and assign their experiments and bioreplicates as usual (see [Select workflow and add spectral files](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#select-workflow-and-add-spectral-files)).
2. On the **Database** tab, choose the database for the first pass, for example the reference proteome.
3. For TMT data, set the annotation of each plex (see [TMT data](https://fragpipe.nesvilab.org/docs/tutorial_two_pass_search.html#tmt-data)).
4. On the **Run** tab, set the **Output dir**, and check **Write sub mzML**. The **Probability threshold** (0.5 by default) decides which spectra are left out of the sub mzML files: those whose PSM passed the FDR filter with a probability above the threshold. All other spectra are written to the sub mzML files.

   Checking **Write sub mzML** also checks **Print decoys** in **FDR filter and report** on the Validation tab, so the reports of the first pass list decoy matches too.

   ![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/twopass-run-tab.png)

5. Click **RUN**.

When the run is finished, the output folder holds, besides the usual results, the files for the second pass:

| File | Contents |
|---|---|
| `<file name>_sub.mzML` | The spectra of each spectral file for the second pass |
| `<file name>_percolator.weights` | The Percolator model of each spectral file |
| `fragpipe-second-pass.workflow` | The settings for the second pass |
| `fragpipe-files-second-pass.fp-manifest` | The list of sub mzML files, with the experiments, bioreplicates, and data types of the first pass |

Keep this folder as it is: the second pass reads the sub mzML files and the Percolator models from it.

## Second pass
1. On the **Workflow** tab, choose **Custom** from the *Select a workflow* list, and select `fragpipe-second-pass.workflow` in the output folder of the first pass.
2. Click **Clear files** to remove the files of the first pass from the table (**Load manifest** adds files to those already in the table).
3. Click **Load manifest**, and select `fragpipe-files-second-pass.fp-manifest` in the output folder of the first pass. The table now lists the sub mzML files, with the same experiments, bioreplicates, and data types as in the first pass.
4. On the **Database** tab, choose the database for the second pass, for example one with variant or novel sequences, with decoys. The second-pass workflow keeps neither the database of the first pass nor its decoy prefix: check that **Decoy protein prefix** matches the decoys of the new database, or click **Try auto-detect tag**.
5. Change other settings for the second pass if needed, such as the variable modifications or mass offsets on the MSFragger tab.
6. On the **Run** tab, set a new **Output dir**, and click **RUN**.

The second-pass workflow is the workflow of the first pass, with these changes:
* PSMs are validated with Percolator (not PeptideProphet), using the models of the first pass.
* Mass calibration is off: the search uses the fragment mass tolerance and the other settings that mass calibration and parameter optimization chose in the first pass.
* **Write sub mzML** and **Print decoys** are off.

## TMT data
For TMT workflows:
* In the first pass, set the annotation file of each plex on the **DDA Isobaric** sub-tab of the **Quant** tab, as described in [Sample and channel annotation](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html#sample-and-channel-annotation).
* In the second pass, after loading the manifest, check the *Sample/channel annotation* table on the same sub-tab, and click **Browse** to choose the annotation file of a plex again if it is missing or wrong.

## Group FDR as an alternative
Novel and variant peptides can also be analyzed in a single search, by estimating the FDR separately for proteins with different levels of evidence. See [Group FDR estimation](https://fragpipe.nesvilab.org/docs/tutorial_group_fdr.html).

## Key reference
Desai H, Andrews K H, Bergersen K V, Ofori S, Yu F, Shikwana F, Arbing M A, Boatner L M, Villanueva M, Ung N, Reed E F, Nesvizhskii A I & Backus K M. [Chemoproteogenomic stratification of the missense variant cysteinome](https://doi.org/10.1038/s41467-024-53520-x), Nature Communications, 15, 9284 (2024).
