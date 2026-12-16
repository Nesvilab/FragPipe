# Use peptide prediction models from Koina for MSBooster feature generation

[Koina](https://koina.proteomicsdb.org/) is a web server that allows users to get MS2, retention time (RT), and ion mobility (IM)
predictions from multiple machine and deep-learning models from the community. It can be tedious running each model 
separately due to differences in supported peptides, string formatting, and accessibility. Koina combats this by 
providing a central hub where all models can be queried in a similar fashion. 
[MSBooster](https://github.com/Nesvilab/MSBooster) uses the Koina API to gain access to these different models, some of
which can outperform [FragCast](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html), FragPipe's default model,
depending on the types of data they were trained on. Below we demonstrate two different ways to use Koina, either by
explicitly choosing a model of your choice or by letting a heuristic best model search algorithm make that decision for you.

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **FragCast is MSBooster's default model.** It comes with FragPipe and runs on your own computer. Koina is now one of the choices in the **Model** list of the *Rescoring (MSBooster)* card, and FragCast can be chosen for any property alongside the Koina models.
> * **Find best** tries only the models ticked in the list under it, FragCast included.

## Example dataset: HLA

This tutorial uses one mzML file from [the HLA Ligand Atlas](https://pubmed.ncbi.nlm.nih.gov/33858848/), which can be
downloaded from the [Google Drive link here](https://drive.google.com/drive/folders/1szQmsLD2d_lE3JAWcnRcLR8rcjiGqdHb?usp=sharing)
(only the .mzML file is needed: the other files in the folder are the results of an earlier version of FragPipe).
1. If you have not already, please download the [latest FragPipe](https://fragpipe.info/fragpipe/).
2. Load the "Nonspecific-HLA" workflow from the workflow tab, and add the mzML file.

   ![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/koina-workflow-tab.png)

3. On the Database tab, download a human protein database with decoys and contaminants (see
[Specify a protein sequence database](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#specify-a-protein-sequence-database)).

{: start="4"}
4. Set your output directory on the Run tab.

Each analysis below runs the whole workflow, MSFragger search included, which took about 5 minutes with 14 threads.

### Running with the default model

The Nonspecific-HLA workflow rescores the MSFragger results with MSBooster, using FragCast to predict both the MS2
spectra and the RT of each peptide. This is set in the *Rescoring (MSBooster)* card of the Validation tab.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/koina-validation-tab.png)

If we run our workflow, we'll see 2675 peptides passed 1% PSM, ion, and peptide FDR cutoffs (in `peptide.tsv`). This
number may vary slightly based on differences in software versions.

### Choosing a Koina model

We have our baseline performance at 2675 peptides with FragCast predictions. It is important to note that these peptides
were fragmented with CID instead of HCD (the MSBooster log reports *NCE and fragmentation type detected: {CID=35.00}*).
Prosit has an explicit CID model, so let's swap in Prosit for FragCast.

In the *Rescoring (MSBooster)* card, choose **Koina** in the **Model** list. Before using Koina, we must specify a Koina
server URL. The publicly available one is `https://koina.wilhelmlab.org:443/v2/models/`. Copy-paste this into the
**Koina server URL** box, if you are ok with sending out predictions to an external server. Don't worry, the peptides
submitted for prediction are not stored by the server! If you are working with confidential data, consider
[setting up your own Koina server](https://github.com/wilhelm-lab/koina).

Next, use the dropdown menus to choose the Prosit models: **Prosit 2019 iRT** for RT and **Prosit 2020 Intensity CID**
for MS2. The **IM model** is used only for data with ion mobility (timsTOF), so it does not matter here.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/koina-msbooster-prosit.png)

Run this workflow now (in a new output folder), and we get 2775 peptides. 100 more IDs!

Koina models cannot encode every modification. The MSBooster log lists the ones a model leaves out, here the
cysteinylation, pyro-glu, and N-terminal acetylation of the Nonspecific-HLA workflow:
```
2026-12-15 16:33:11 [INFO] - Prosit_2020_intensity_CID is sent 9136 of 9136 PSMs, as 4348 precursors
2026-12-15 16:33:11 [INFO] -   mods the model cannot encode, left out of the peptides sent (PSMs): C[119.0041] (210), Q[-17.0265] (45), E[-18.0106] (36), n[42.0106] (11); the fragments that hold one are shifted by its mass
...
2026-12-15 16:33:11 [INFO] - Prosit_2019_irt is sent 9136 of 9136 PSMs, as 4348 precursors
2026-12-15 16:33:11 [INFO] -   mods the model cannot encode, left out of the peptides sent (PSMs): C[119.0041] (210), Q[-17.0265] (45), E[-18.0106] (36), n[42.0106] (11); predicted as if unmodified there
```
MSBooster sends those peptides without the modification: for MS2, it shifts the predicted fragments that hold the
modification by its mass, and for RT, it uses the prediction of the unmodified peptide.

### Heuristic best model search

Let's say you don't know what models are best suited towards your data. There are some general guidelines you can follow
[here](https://www.biorxiv.org/content/10.1101/2024.06.01.596953v1) based on our tests, but as more models get added
to Koina, the number of models to choose from may become overwhelming. To address this, we have implemented a "best model
heuristic search" algorithm that tries to find the model best suited for your data. You can activate it by checking the
**Find best RT model** and **Find best MS2 model** checkboxes. MSBooster then tries the models ticked in the list under
each checkbox, FragCast and Koina models alike, and the dropdown above it is not used.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/koina-msbooster-findbest.png)

Let's look at the log to see what's going on:
```
### Spectral model search
2026-12-15 16:37:46 [INFO] - Searching for best MS2 model for your data
2026-12-15 16:37:46 [INFO] - Searching the following models: [FragCast, ms2pip_2021_HCD, ms2pip_TTOF5600, AlphaPept_ms2_generic, Prosit_2020_intensity_CID, Prosit_2020_intensity_HCD]
2026-12-15 16:37:53 [INFO] - Calibrating NCE for AlphaPept_ms2_generic from 20 to 40
2026-12-15 16:37:58 [INFO] - Best NCE for AlphaPept_ms2_generic after calibration is 20
2026-12-15 16:37:58 [INFO] - Consider lowering minNCE below 20
2026-12-15 16:37:59 [INFO] - Calibrating NCE for Prosit_2020_intensity_HCD from 20 to 40
2026-12-15 16:38:02 [INFO] - Best NCE for Prosit_2020_intensity_HCD after calibration is 20
2026-12-15 16:38:02 [INFO] - Consider lowering minNCE below 20
2026-12-15 16:38:02 [INFO] - Choosing spectra model based on median method
2026-12-15 16:38:02 [INFO] - Median similarity for Prosit_2020_intensity_CID is 0.9614
2026-12-15 16:38:02 [INFO] - Median similarity for Prosit_2020_intensity_HCD is 0.8923
2026-12-15 16:38:02 [INFO] - Median similarity for AlphaPept_ms2_generic is 0.8916
2026-12-15 16:38:02 [INFO] - Median similarity for ms2pip_TTOF5600 is 0.8301
2026-12-15 16:38:02 [INFO] - Median similarity for FragCast is 0.8294
2026-12-15 16:38:02 [INFO] - Median similarity for ms2pip_2021_HCD is 0.8030
2026-12-15 16:38:02 [INFO] - ~~~~~~~~~~~~~~~~~~~~Spectra model chosen is Prosit_2020_intensity_CID~~~~~~~~~~~~~~~~~~~~
```

Here we see details of the best MS2 model search. MSBooster compares the predicted and experimental spectra of
high-quality PSMs and chooses the model with the highest median similarity. As expected, Prosit CID performs the best,
since it is the only CID model in the list. Additionally, we see that the optimal normalized collision energy (NCE) for
AlphaPept and Prosit HCD is the lowest one tried, 20%, and MSBooster suggests lowering the minimum. This is
something you can customize in the
[MSBooster standalone version](https://github.com/Nesvilab/MSBooster/blob/master/Koina.md#command-line).

```
### RT model search
2026-12-15 16:38:02 [INFO] - Searching for best RT model for your data
2026-12-15 16:38:02 [INFO] - Searching the following models: [FragCast, Deeplc_hela_hf, AlphaPept_rt_generic, Prosit_2019_irt]
2026-12-15 16:38:05 [INFO] - Choosing RT model based on top 10 consensus method
2026-12-15 16:38:05 [INFO] - Votes for FragCast: 10
2026-12-15 16:38:05 [INFO] - Votes for AlphaPept_rt_generic: 0
2026-12-15 16:38:05 [INFO] - Votes for Deeplc_hela_hf: 0
2026-12-15 16:38:05 [INFO] - Votes for Prosit_2019_irt: 0
2026-12-15 16:38:05 [INFO] - ~~~~~~~~~~~~~~~~~~~~RT model chosen is FragCast~~~~~~~~~~~~~~~~~~~~
```

In the RT model search, MSBooster calibrates each model's predicted RTs against high-quality PSMs and chooses the model
by a "top consensus" method, described in more detail in our
[paper](https://www.biorxiv.org/content/10.1101/2024.06.01.596953v1). FragCast wins all 10 votes, so it is kept
for RT, even though Prosit is the better choice for MS2.

Ultimately, this optimized model combination (FragCast for RT, Prosit CID for MS2) results in 2839 peptide IDs, 64 more
than using Prosit for both, and 164 more than FragCast alone. Neat!

| MSBooster models (RT / MS2) | PSMs | Peptides |
|---|---|---|
| FragCast / FragCast (default) | 6,905 | 2,675 |
| Prosit 2019 iRT / Prosit 2020 Intensity CID | 7,129 | 2,775 |
| Find best: FragCast / Prosit 2020 Intensity CID | 7,224 | 2,839 |

###### **NOTE**: Tutorial results were produced using FragPipe 25.0 (build 21) with MSFragger 4.5-rc30, MSBooster 1.18.0, FragCast 0.11.1, Percolator 3.07.1, and Philosopher 5.2.0-RC5, on a human UniProt database (reviewed sequences, with decoys and contaminants). Results with other versions, or with a different database, may differ slightly.

### Visualizing predictions in FragViz

Click **Open FragViz** on the Downstream tab to open the results in [FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html).
Its spectrum viewer can mirror the spectrum of a PSM against the predicted spectrum of its peptide. The predictions
shown are those of the MS2 model that MSBooster used in the run (named in `msbooster_params.txt`): FragCast's are saved
in `MSBooster/spectraRT.predicted.parquet`, and a Koina model's in the file ending in `koina.mgf`.

## Summary
MSBooster uses the Koina API to gain access to many more prediction models, leading to increased peptide IDs when there 
is a better model for your data than FragCast. Please refer to the [MSBooster documentation](https://github.com/Nesvilab/MSBooster/blob/master/Koina.md)
for more details, such as what QC figures are generated when Koina is run.

## References
- <strong>MSBooster paper</strong>: Yang KL, Yu F, Teo GC, Li K, Demichev V, Ralser M, Nesvizhskii AI. <strong>MSBooster: 
improving peptide identification rates using deep learning-based features</strong>. Nat Commun. 2023 Jul 27;14(1):4539. 
doi: https://doi.org/10.1038%2Fs41467-023-40129-9. PMID: 37500632; PMCID: PMC10374903.
- <strong>Koina preprint</strong>: Lautenbacher L, Yang KL, Kockmann T, Panse C, Chambers M, Kahl E, Yu F, Gabriel W, 
Bold D, Schmidt T, Li K, MacLean B, Nesvizhskii AI, Wilhelm M. <strong>Koina: Democratizing machine learning for proteomics 
research</strong>. bioRxiv [Preprint]. 2024 Jun 3:2024.06.01.596953. doi: https://doi.org/10.1101%2F2024.06.01.596953. 
PMID: 38895358; PMCID: PMC11185529.
- <strong>Data used in tutorial</strong>: Marcu A, Bichmann L, Kuchenbecker L, Kowalewski DJ, Freudenmann LK, Backert L, 
Mühlenbruch L, Szolek A, Lübke M, Wagner P, Engler T, Matovina S, Wang J, Hauri-Hohl M, Martin R, Kapolou K, Walz JS, 
Velz J, Moch H, Regli L, Silginer M, Weller M, Löffler MW, Erhard F, Schlosser A, Kohlbacher O, Stevanović S, Rammensee HG, 
Neidert MC. <strong>HLA Ligand Atlas: a benign reference of HLA-presented peptides to improve T-cell-based cancer immunotherapy</strong>. 
J Immunother Cancer. 2021 Apr;9(4):e002071. doi: https://doi.org/10.1136%2Fjitc-2020-002071. PMID: 33858848; PMCID: PMC8054196.
