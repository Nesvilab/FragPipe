![Release](https://img.shields.io/github/v/release/Nesvilab/FragPipe.svg) ![Downloads](https://img.shields.io/github/downloads/Nesvilab/FragPipe/total.svg) ![Docker pulls](https://img.shields.io/docker/pulls/fcyucn/fragpipe) ![Downloads](https://img.shields.io/github/downloads/Nesvilab/FragPipe/latest/total.svg)

<div align="center">
<img src="images/fragpipe-01.png" width="350px"/>
</div>

FragPipe is a comprehensive computational platform designed for the analysis of mass spectrometry-based proteomics data. It includes a Graphical User Interface and pipeline wrapper code (FragPipe-GUI), distributed alongside various independent software tools and workflow files. FragPipe can be run using GUI or in the command line mode, on Windows, Linux, or in the cloud environment. It is powered by [MSFragger](https://msfragger.nesvilab.org/) - an ultrafast proteomic search engine suitable for both conventional and "open" (wide precursor mass tolerance) peptide identification. FragPipe includes Percolator and the [Philosopher](https://nesvilab.github.io/philosopher/) toolkit for downstream post-processing of MSFragger search results (PeptideProphet, iProphet, ProteinProphet), FDR filtering, and multi-experiment summary report generation. FragPipe includes MSBooster module for deep-learning based rescoring of peptide identifications. In open searches, MSFragger removes artifacts with the Crystal-C algorithm, and [PTM-Shepherd](https://github.com/Nesvilab/PTM-Shepherd) is included to aid interpretation of results from "open" and "mass offset" searches for post-translational modifications (PTM). FragPipe supports all modes of quantification, including MS1-based isotope labeling (e.g. SILAC) or MS1-based label-free quantification with FDR-controlled match-between-run (LFQ-MBR) using IonQuant [IonQuant](https://ionquant.nesvilab.org/), TMT/iTRAQ isobaric labeling-based quantification using IonQuant and [TMT-Integrator](https://tmt-integrator.nesvilab.org/). FragPipe provides a comprehensive list of workflows for the analysis of data independent acquisition (DIA) data with MSFragger-DIA, DIA-Umpire/MSFragger, and diaTracer/MSFragger workflows for direct ("library-free") peptide identification from DIA files, empirical spectral library (EmpLib) building with FragSpecLib, and extraction of quantification using FragDIA and Skyline.     


### [Download](https://github.com/Nesvilab/FragPipe/releases)
#### [Docker image](https://hub.docker.com/r/fcyucn/fragpipe)

#### FragPipe tutorials
* [Using FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html) (general tutorial covering all FragPipe modules)
* [Running FragPipe in command line interface](https://fragpipe.nesvilab.org/docs/tutorial_headless.html)
* [Running multiple FragPipe jobs in Batch](https://fragpipe.nesvilab.org/docs/tutorial_batch.html)
* [Pulling and running FragPipe using Docker or Singularity](https://fragpipe.nesvilab.org/docs/tutorial_docker.html)
* PTM discovery
  * [Open search](https://fragpipe.nesvilab.org/docs/tutorial_open.html)
  * [Mass offset search](https://fragpipe.nesvilab.org/docs/tutorial_offset.html)
  * [Labile PTM search](https://fragpipe.nesvilab.org/docs/tutorial_labile.html)
  * [Glycoproteomics search](https://fragpipe.nesvilab.org/docs/tutorial_glyco.html)
  * [Custom mass offset workflow (RNA crosslinking example)](https://fragpipe.nesvilab.org/docs/tutorial_custom_mass_offset.html) 
  * [Diagnostic ion mining](https://fragpipe.nesvilab.org/docs/tutorial_diagnostic_mining.html)
  * [FPOP](https://fragpipe.nesvilab.org/docs/tutorial_fpop.html)
* TMT/iTRAQ quantification
  * [Single plex](https://fragpipe.nesvilab.org/docs/tutorial_tmt.html)
  * [Multiple plexes with a pooled reference sample](https://fragpipe.nesvilab.org/docs/tutorial_tmt-2plexes.html)
  * [Streamlined activity-based protein profiling of reactive cysteines (SLC-ABPP)](https://fragpipe.nesvilab.org/docs/tutorial_abpp.html)
* [Label-free quantification](https://fragpipe.nesvilab.org/docs/tutorial_lfq.html)
* [SILAC (or other MS1-labeled) data](https://fragpipe.nesvilab.org/docs/tutorial_silac.html)
* [DIA analysis](https://fragpipe.nesvilab.org/docs/tutorial_DIA.html)
* [Novel/variant peptide detection using two-pass search](https://fragpipe.nesvilab.org/docs/tutorial_two_pass_search.html)
* [Group FDR estimation for novel/variant peptide analysis](https://fragpipe.nesvilab.org/docs/tutorial_group_fdr.html)
* [Use peptide prediction models from Koina for MSBooster feature generation](https://fragpipe.nesvilab.org/docs/tutorial_koina.html)

#### Resources
* [Interpreting output files](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_outputs.html)
* [List of built-in workflows](https://fragpipe.nesvilab.org/docs/tutorial_fragpipe_workflows.html)
* [FragPipe setup](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html)
* [Converting LC/MS data files to mzML](https://fragpipe.nesvilab.org/docs/tutorial_convert.html)
* [Setting up FragPipe on remote Linux server (with X forwarding)](https://fragpipe.nesvilab.org/docs/tutorial_setup_x_forwarding.html)

#### Using FragPipe with other tools
* [Running MSstats with IonQuant results](https://fragpipe.nesvilab.org/docs/tutorial_msstats.html)
* [Importing results into Skyline](https://fragpipe.nesvilab.org/docs/tutorial_skyline.html)
* [Importing results into Perseus](https://fragpipe.nesvilab.org/docs/tutorial_perseus.html)

#### Representative papers using FragPipe
* [Chemoproteomics](https://fragpipe.nesvilab.org/docs/fragpipe_chemoproteomics_collection.html)
* [Immunopeptidomics](https://fragpipe.nesvilab.org/docs/fragpipe_immunopeptidomics_collection.html)
* [Glycoproteomics](https://fragpipe.nesvilab.org/docs/fragpipe_glycoproteomics_collection.html)


#### Supported instruments and file formats  
The table below shows the compatibility of FragPipe workflow components with different spectral file formats.

_Bruker .d indicates ddaPASEF files from timsTOF, other Bruker .d files should be converted to .mzML. Please also note that timsTOF data requires [Visual C++ Redistributable for Visual Studio 2017](https://aka.ms/vs/16/release/VC_redist.x64.exe) in Windows. If you see an error saying cannot find Bruker native library, please try to install the Visual C++ redistibutable._

| Workflow Step                      | .mzML | Thermo (.raw) | Bruker (.d) |  .mgf |
|------------------------------------|:-----:|:-------------:|:-----------:|:-----:|
| DIA-Umpire pseudo-MS/MS generation | ✔     | ✔             |             |       | 
| diaTracer pseudo-MS/MS generation  |       |               | ✔           |       | 
| MSFragger search                   | ✔     | ✔             | ✔           | ✔     | 
| MSFragger-DIA                      | ✔     | ✔             |             |       | 
| MSFragger open search artifact removal | ✔     | ✔             | ✔†          | ✔†    | 
| PTMProphet-rs localization         | ✔     | ✔             | ✔           |       | 
| PTM-Shepherd summarization         | ✔     | ✔             | ✔           |       | 
| Label-free quantification          | ✔     | ✔             | ✔           |       | 
| SILAC/dimethyl quantification      | ✔     | ✔             | ✔           |       | 
| TMT/iTRAQ quantification           | ✔     | ✔             |             |       | 
| Empirical spectral library (EmpLib) generation | ✔     | ✔             | ✔           | ✔     | 

_DIA data acquired with overlapping/staggered windows must be [converted to mzML with demultiplexing](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-thermo-dia-raw-files-with-staggered-windows)._
_† Artifact removal corrects the peptide sequence for all formats, but corrects the precursor mass and charge from MS1 scans only for .mzML, .mzXML, and Thermo .raw files._
_PTMProphet-rs is an independent Rust port of PTMProphet, part of the Trans-Proteomic Pipeline from the Institute for Systems Biology; it is not affiliated with or endorsed by ISB or the TPP developers._


#### Additional Documentation
- [DIA-Umpire](https://diaumpire.nesvilab.org/)
- [diaTracer](https://diatracer.nesvilab.org/)
- [MSFragger wiki](https://github.com/Nesvilab/MSFragger/wiki)
- [MSBooster](https://github.com/Nesvilab/MSBooster)
- [Philosopher](https://philosopher.nesvilab.org/)
- [PTMProphet-rs](https://github.com/Nesvilab/PTMProphet-rs)
- [PTM-Shepherd](https://github.com/Nesvilab/PTM-Shepherd)
- [IonQuant](https://ionquant.nesvilab.org/)
- [TMT-Integrator](https://tmt-integrator.nesvilab.org/)
- [MBG](https://github.com/Nesvilab/MBG)

#### Questions and Technical Support
View previous questions/bug reports in the
[FragPipe issue tracker](https://github.com/Nesvilab/FragPipe/issues).

For other tools developed by Nesvizhskii lab, visit our website 
[nesvilab.org](https://www.nesvilab.org)

#### How to Run
- **Windows**:
  - Install FragPipe by double-clicking the `FragPipe-x.x-Installer.exe`
  - Double click the `FragPipe x.x` shortcut in the Start menu or on the Desktop
- **Linux**:
  - Run the `fragpipe` shell script (can double-click to run)

#### Network access
At startup, FragPipe (GUI and headless) makes one request: it reads
`https://fragpipe.info/fragpipe_properties/Bundle.properties` to check for a newer release and show announcements.
If the request fails, FragPipe uses its local copy.

A run contacts no server unless the workflow turns on one of these:

| Feature | Server | What is sent |
|---|---|---|
| MSBooster with a Koina model | The Koina URL you enter, such as `https://koina.wilhelmlab.org:443/v2/models/` | Peptide sequences, charges, collision energies |
| AlphaPeptDeep prediction server (Config tab) | The URL in your credential file | Transfer-learning library, precursor list, fine-tuned model |
| FragNovo in remote mode | The URL in your credential file | mzML files, PSMs, calibration and config |
| FragMeta (off in every built-in workflow) | `rest.uniprot.org` and `ftp.uniprot.org` for the host proteome (clear Host name to skip); `api.unipept.ugent.be` only with `--method 2` | Host name or taxon ID; peptide sequences for Unipept |

Two more requests happen only when you ask for them:
- Database tab → Download: Philosopher downloads the proteome FASTA from `rest.uniprot.org`.
- "Updates available" dialog → OK: FragPipe downloads the listed update package.

Links in the GUI (tutorials, tool pages, FragPipe-Analyst) open in your browser; FragPipe does not fetch them.

The bundled tools make no other requests. MSFragger, IonQuant, diaTracer, FragDIA, FragCast and FragNovo check their
license files offline. FragPipe passes `--nocheck` to Philosopher, which skips its GitHub update check, and
`--no-analytics` to Percolator, which skips its Google Analytics report. Skyline and DIA-NN are installed by the
user, so their own network use is outside FragPipe's control.
 
#### Integration
FragPipe is open source and the output is currently supported by the following software projects:
- [Skyline](https://skyline.ms/project/home/software/Skyline/begin.view)
- [AlphaPeptDeep](https://github.com/MannLabs/alphapeptdeep)
- [AlphaPeptStats](https://github.com/MannLabs/alphapeptstats)
- [AlphaMap](https://github.com/MannLabs/alphamap)
- [directLFQ](https://github.com/MannLabs/directlfq)
- [MSstats](https://msstats.org/)
- [picked_group_fdr](https://github.com/kusterlab/picked_group_fdr)
- [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/)



#### Key references
##### Database search
- Kong, A. T., Leprevost, F. V., Avtonomov, D. M., Mellacheruvu, D., & Nesvizhskii, A. I. (2017). MSFragger: ultrafast and comprehensive peptide identification in mass spectrometry–based proteomics. Nature Methods, 14(5), 513-520.
- Yu, F., Teo, G. C., Kong, A. T., Haynes, S. E., Avtonomov, D. M., Geiszler, D. J., & Nesvizhskii, A. I. (2020). Identification of modified peptides using localization-aware open search. Nature Communications, 11, 4065.
- Yu, F., Haynes, S. E., Teo, G. C., Avtonomov, D. M., Polasky, D. A., & Nesvizhskii, A. I. (2020). Fast quantitative analysis of timsTOF PASEF data with MSFragger and IonQuant. Molecular & Cellular Proteomics, 19(9), 1575-1585.
- Teo, G. C., Polasky, D. A., Yu, F., & Nesvizhskii, A. I. (2021). Fast deisotoping algorithm and its implementation in the MSFragger search engine. Journal of Proteome Research, 20(1), 498-505.


##### Chimeric spectra search
- Yu, F., Deng, Y. & Nesvizhskii, A.I. (2025). MSFragger-DDA+ enhances peptide identification sensitivity with full isolation window search. Nature Communications, 16, 3329.


##### Glyco/Labile search
- Polasky, D. A., Yu, F., Teo, G. C., & Nesvizhskii, A. I. (2020). Fast and Comprehensive N-and O-glycoproteomics analysis with MSFragger-Glyco. Nature Methods, 17, 1125-1132.
- Polasky, D. A., Geiszler, D. J., Yu, F., & Nesvizhskii, A. I. (2022). Multiattribute Glycan Identification and FDR Control for Glycoproteomics. Molecular & Cellular Proteomics, 21(3), 100205.
- Polasky, D. A., Geiszler, D. J., Yu, F., Li, K., Teo, G. C., & Nesvizhskii, A. I. (2023). MSFragger-Labile: A Flexible Method to Improve Labile PTM Analysis in Proteomics. Molecular & Cellular Proteomics, 22(5), 100538.
- Polasky, D. A., Lu, L., Yu, F., Li, K., Shortreed, M. R., Smith, L. M., & Nesvizhskii, A. I. (2025). Quantitative proteome-wide O-glycoproteomics analysis with FragPipe. Analytical and Bioanalytical Chemistry, 417(5), 921-930.


##### PTM
- Chang, H. Y., Kong, A. T., da Veiga Leprevost, F., Avtonomov, D. M., Haynes, S. E., & Nesvizhskii, A. I. (2020). Crystal-C: A computational tool for refinement of open search results. Journal of Proteome Research, 19(6), 2511-2515.
- Geiszler, D. J., Kong, A. T., Avtonomov, D. M., Yu, F., da Veiga Leprevost, F., & Nesvizhskii, A. I. (2021). PTM-Shepherd: analysis and summarization of post-translational and chemical modifications from open search results. Molecular & Cellular Proteomics, 20, 100018.
- Geiszler, D. J., Polasky, D. A., Yu, F., & Nesvizhskii, A. I. (2023). Detecting diagnostic features in MS/MS spectra of post-translationally modified peptides. Nature Communications, 14, 4132.


##### DIA
- Tsou, C. C., Avtonomov, D., Larsen, B., Tucholska, M., Choi, H., Gingras, A. C., & Nesvizhskii, A. I. (2015). DIA-Umpire: comprehensive computational framework for data-independent acquisition proteomics. Nature methods, 12(3), 258-264.
- Yu, F, Teo, G. C., Kong, A. T., Fröhlich, K., Li, G. X. , Demichev, V, Nesvizhskii, A..I. (2023). Analysis of DIA proteomics data using MSFragger-DIA and FragPipe computational platform, Nature Communications 14, 4154.


##### DIA-PASEF
- Li, K., Teo, G. C., Yang, K. L., Yu, F., & Nesvizhskii, A. I. (2025). diaTracer enables spectrum-centric analysis of diaPASEF proteomics data. Nature Communications, 16, 95.


##### DDA quantification
- Yu, F., Haynes, S. E., & Nesvizhskii, A. I. (2021). IonQuant enables accurate and sensitive label-free quantification with FDR-controlled match-between-runs. Molecular & Cellular Proteomics, 20, 100077.


##### Isobaric quantification
- Chang, H. Y., Deng, Y., Li, R., Avtonomov, D., Wen, B., Haynes, S. E., da Veiga Leprevost, F., Zhang, B., Yu, F., & Nesvizhskii, A. I. (2026). Analysis of isobaric quantitative proteomic data using TMT-Integrator and FragPipe computational platform. Nature Communications, 17, 4010.


##### Miscellaneous

- da Veiga Leprevost, F., Haynes, S. E., Avtonomov, D. M., Chang, H. Y., Shanmugam, A. K., Mellacheruvu, D., Kong, A. T., & Nesvizhskii, A. I. (2020). Philosopher: a versatile toolkit for shotgun proteomics data analysis. Nature Methods, 17(9), 869-870.
- Yang, K. L., Yu, F., Teo, G. C., Li, K., Demichev, V., Ralser, M., & Nesvizhskii, A. I. (2023). MSBooster: improving peptide identification rates using deep learning-based features. Nature Communications, 14, 4539.
- Rojas Ramírez, C., Espino, J. A., Jones, L. M., Polasky, D. A., & Nesvizhskii, A. I. (2023). Efficient analysis of proteome-wide FPOP data by FragPipe. Analytical Chemistry, 95(44), 16131-16137.
- Hsiao, Y., Zhang, H., Li, G. X., Deng, Y., Yu, F., Valipour Kahrood, H., Steele, J. R., Schittenhelm, R. B., & Nesvizhskii, A. I. (2024). Analysis and visualization of quantitative proteomics data using FragPipe-Analyst. Journal of Proteome Research, 23(10), 4303-4315.



#### Building from scratch

##### What you need

- JDK 17.
- [Git LFS](https://git-lfs.com/), set up with `git lfs install` before you clone.
- Read access to the private `Nesvilab/FragPipe-tools` repository, whose releases hold the bundled tools: set `GITHUB_TOKEN`, or log in with `gh auth login`.
- For the Windows installer: [Inno Setup 6](https://jrsoftware.org/inno-setup) in `C:\Program Files (x86)\Inno Setup 6`, or elsewhere with `-Piscc=<path to ISCC.exe>`.

##### Build on your computer

```bash
cd FragPipe-GUI
./gradlew makeReleaseBoth       # Windows installer and Linux zip
./gradlew makeReleaseInstaller  # Windows installer only
./gradlew makeReleaseZipLinux   # Linux zip only
```

The installer goes to `FragPipe-GUI/build/installer/` and the zip to `FragPipe-GUI/build/github-release/`. On Linux, run `sh gradlew <task>`. A build fails at once when the versions in `build.gradle` and `Bundle.properties` differ, and runs the unit tests before packaging. A repeated build redoes only what changed; `./gradlew clean makeReleaseBoth` builds from scratch.

##### Build on GitHub

1. Set the version in `FragPipe-GUI/build.gradle` (`version`) and in `FragPipe-GUI/src/main/java/org/nesvilab/fragpipe/Bundle.properties` (`msfragger.gui.version`).
2. Commit with the message `Bump to <version>`, such as `Bump to 25.0-build4`, and push it to `develop` of `Nesvilab/FragPipe-dev`. A push without such a commit builds nothing. To build any branch, use "Run workflow" in the Actions tab.
3. Download the installer and the zip from the run's Artifacts in the Actions tab within a day, then delete them, as they count toward the organization's storage.

##### Build FragPipePlus

On a branch from the bump commit, set `CURRENT = FRAGPIPEPLUS` in `FragPipe-GUI/src/main/java/org/nesvilab/fragpipe/Edition.java`, add the FragPipePlus text to `LICENSE`, and build on your computer. The build takes the commercial MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast. It fails at `fetchTools` while `components.json` gives a commercial build the placeholder sha256 `<sha256>`, which marks a build FragPipe-tools does not publish yet.

##### Update a tool and package it in FragPipe

`components.json` pins each tool that FragPipe bundles to a release in `Nesvilab/FragPipe-tools`. `<tool>` is the tool's name there, such as `fragviz`. Steps 2 and 3 run by themselves, so a bump commit pushed before 05:07 UTC (12:07 AM US Eastern, 1:07 AM in daylight saving time) brings the release, and three hours later the pull request. The FragNovo models come a day later: their release waits for the end of the UTC day of their last change.

1. **Bump the version.** In the tool's repository, raise the version in its build files in a bump commit, one whose subject starts with `Bump to `, `bump to `, `Release ` or `release `, such as `Bump to 1.13.0`. Push it to the branch FragPipe ships from: the default branch, but `dev` for PTM-Shepherd and `KaiDev` for FragDIA. The bump commit is the one released, not the commits after it, so make it when the code is ready. The FragNovo models have no version and need no bump commit: push the change to `data/<model>/` in `Nesvilab/FragNovo_Rust`, and the first check after the UTC day of the models' last change releases that change under its date. A day has one version, so a change pushed after its day's release waits for the next change on a later day. FragPipe-tools' README (Automatic builds) has the rule in full.
2. **Compile and release.** Daily at 05:07 UTC, FragPipe-tools' Start builds compiles each tool's last bump commit whose version has no release (for the FragNovo models, their last change once its UTC day is over), and publishes the release `<tool>-<version>`, a prerelease when the version has `-rc` or `-RC`. A release cannot be replaced, so a fix needs a new version. A failed build is not retried for the same commit: push a fix and then a new bump commit (for the models, a new change to them), or build the fix by hand.
   ```bash
   gh workflow run start-builds.yml -R Nesvilab/FragPipe-tools                  # check now
   gh workflow run build-<tool>.yml -R Nesvilab/FragPipe-tools -f ref=<commit>  # build one commit
   ```
3. **Include it in FragPipe.** Daily at 08:07 UTC, Tool updates opens the pull request "Update `<tool>` to `<version>`" from `bump/<tool>` to `develop`. It sets the version, the asset names and sha256s, `source.commit` and any versioned `exec` path in `components.json`, and runs Verify components, which checks the sha256s, and that the first line of each `THIRD-PARTY-LICENSES.txt` and versioned `NOTICE` kept for a tool, in `FragPipe-GUI/licenses/` and `FragPipe-GUI/licenses-standalone/`, names the version `components.json` pins (`./gradlew checkLicenseHeaders`). To have it at once, run `gh workflow run tool-updates.yml -R Nesvilab/FragPipe-dev`. A newer release updates the open pull request; closing it without merging declines that version.
4. **Finish the pull request.** On `bump/<tool>`:
   - Change the code if the version needs it: new options, a minimum version, or new file names. The pull request notes what it could not set.
   - If `FragPipe-GUI/licenses/<tool>/` (`lib/licenses/<tool>/` for a Java library) holds a `THIRD-PARTY-LICENSES.txt`, at its top or in its package folders, it must name the new version, as the package build fails while one names another. So must `FragPipe-GUI/licenses-standalone/<tool>/THIRD-PARTY-LICENSES.txt` of msfragger, ionquant and diatracer: the list for their downloads outside FragPipe, of every platform and edition with every license text in full, which `publish_release.py` of FragPipe-upgrader puts into them. The tools' release zips carry no list of their own. Tool updates makes them again in its commit, and the pull request's notes name them. When it could not, the notes say so and its run fails; each later run, or a re-run of the job, tries again and commits them alone. Or make them again with `python FragPipe-GUI/scripts/third-party-licenses.py <tool>` and commit them to the branch. For batmass-io, a Java library, that command makes `lib/THIRD-PARTY-LICENSES.txt` again, whose `lib/THIRD-PARTY-LICENSES-jars.txt` must name the new jar. The packager GitHub App (`nesvilab-fragpipe-tools-packager`) must be able to read each private repository the script reads: the tool's source, and for msfragger also `batmass-io`.
   - If the folder holds a `NOTICE` whose first line names the version it was checked against, as `GlycoReporter 0.2.3: ...`, it must name the new version once checked against that release, as the package build fails while it names another. Tool updates checks it with `python FragPipe-GUI/scripts/notice-version.py <tool>`, which compares the two releases' zips and the diff of the tool's source, and moves the first line in its commit when the release changes nothing the `NOTICE` covers; the pull request's notes say what it compared. When the script cannot confirm that, the notes say so and the run fails: the run's log lists what changed. Check the `NOTICE` against the release, change what it must say and its first line, and commit it to the branch. The script's rules for each tool are `NOTICES` in `FragPipe-GUI/scripts/third_party_licenses/notices.py`; add the files and classes a `NOTICE` comes to describe there.
   - If the tool's license changed, set its `license` in `components.json` to the SPDX id, and put the text of a license that `license-texts/` lacks there as `<id>.txt`.
   - Run `./gradlew test` in `FragPipe-GUI`, then merge.

A third-party program (Percolator, SAINTexpress or Skyline) is not compiled: upload its files, as `windows.zip` and `linux.zip` when they differ by platform, and publish them. Steps 3 and 4 follow.

```bash
gh release create upload-<tool>-<version> --draft -R Nesvilab/FragPipe-tools <files>
gh workflow run publish-payload.yml -R Nesvilab/FragPipe-tools -f name=<tool> -f version=<version>
```

An edition FragPipe-tools does not build yet, such as a new commercial build, is listed in `components.json` with its asset names and the placeholder sha256 `<sha256>`. Verify components lists such an asset as a warning while its release does not have it, and fails once the release has it, printing the sha256 to pin. Tool updates gives it each new version's name and keeps the placeholder until a release has it, and then sets it like any other asset.

If the pull request does not come, the Tool updates run's log says why. Fix the cause and run it again, or make the change by hand on `bump/<tool>` from `develop` and open the pull request; Tool updates then takes it as its own. `gh release download <tool>-<version> -R Nesvilab/FragPipe-tools -p SHA256SUMS -O -` prints the release's file names and sha256s, and `gh workflow run verify-components.yml -R Nesvilab/FragPipe-dev --ref <branch>` checks them on a branch.

`./gradlew checkToolUpdates` in `FragPipe-GUI` lists the tools with a newer release in FragPipe-tools than in `components.json`, and changes nothing. FragPipe finds each tool by its file name or from `components.json`, so a new version needs no code change for FragPipe to find it.

##### Notes

- `tools/` is not in git. `./gradlew fetchTools` fills it from the releases that `components.json` pins, and builds and tests run it themselves. If you start FragPipe from an IDE (main class `org.nesvilab.fragpipe.FragPipeMain`), run it after each pull that changes `components.json`, and run `./gradlew installDist` once and after changing the code or the dependencies: FragPipe started from an IDE runs its helper steps with the jars in `FragPipe-GUI/build/install/fragpipe-<version>/lib`.
- The package's `lib/THIRD-PARTY-LICENSES.txt` lists the jars of `lib/` and what they bundle, with their licenses and the copyright lines and notices those licenses ask for. `python FragPipe-GUI/scripts/third-party-licenses.py fragpipe-gui` makes it, and `lib/THIRD-PARTY-LICENSES-jars.txt`, which names the jars it was made for, from the jars, batmass-io's zip and the texts the repository keeps in `lib/licenses/<artifact id>/` for jars that do not carry them; no package holds `lib/licenses/`. The jars keep their own license files, which the list names by their path in the jar (`<jar>!/<path>`) instead of copying them. The build fails while `lib/` holds other jars than the list was made for, so make it again after a change to the dependencies. Beside the list, `lib/batmass-io-LICENSE-ACADEMIC.pdf` is the University of Michigan academic license that batmass-io's zip carries, which the package takes from it. The repository keeps the texts of an item of `bundled.json` at their path in the package, such as `bin/licenses/launch4j/`. A copy of a standard text of `license-texts/` (its case, punctuation and spacing, `http` or `https`, the letters of its list items, the FSF's address and the wording of its appendix aside) is left out of these folders and of the tools' folders, and the package's `license-texts/` holds it once; do not keep such a copy in the repository. A text of 1 KB or more that these files would hold twice is there once, and its other places say `Same as <path>.` Delete the folder of a dependency you remove.
- Every tool needs a license file at the root of its release zips, which stays in its folder in `tools/`, or a text in `FragPipe-GUI/licenses/<tool>/`, which the package puts in the tool's folder itself (as `<tool>-<name>` where a file of the tool's zip, or of the tool whose folder it is, takes the name; a kept `NOTICE` of a tool whose zip holds a `NOTICE` at its root goes into that file, after the zip's text), unless `componentsWithoutLicenseText` in `FragPipe-GUI/build.gradle` lists it. The package build fails when a tool comes with none and is not listed, or is listed but comes with one; after a tool bump, run `./gradlew writeLicensesWindows` to check it. The license texts that the jars in a tool's zip carry stay in the jars: the tool's `THIRD-PARTY-LICENSES.txt`, or a `NOTICE` kept for it, gives what they say, and the package build fails when a jar carries a text that is no standard text and the tool has neither. In the package, a section of a tool's list whose text an earlier list holds already (the Rust standard library's, which every Rust tool bundles) says `Same as the text of [n] in <path>.` A list gives a package's copyright lines only where its license asks a binary copy to carry them (`NO_NOTICE` in `common.py` names the licenses that do not), and takes a package whose license gives a choice of such a license under it, as the heading of its group says (`[MIT OR Apache-2.0, taken under Apache-2.0]`). The texts it copies in full, such as an Apache `NOTICE`, keep theirs.
- Every package carries two Markdown lists at its top. In tables, they name each item and its license, and they say where the source code is of what comes under a license that asks for it (the runtime, each GUI library under a copyleft license, by its sources jar in Maven Central, and the copyleft code a library bundles): `FRAGPIPE-COMPONENTS-AND-LICENSES.md` (FragPipe-GUI and the tools, in the sections of the `listing` of `components.json`, with the data of its `data` section, `fragmeta-taxonomy`, among the external applications, then where each tool lists its third-party software: the license files of its folder) and `FRAGPIPE-GUI-THIRD-PARTY.md` (the runtime, the Java libraries of `lib/` and the works of others in FragPipe-GUI). The lists hold no notices: the notices, and the statements a license asks to be passed on, are in files beside what they cover, such as `FragPipe-GUI/licenses/<tool>/NOTICE`, which the package lays beside the tool, and `lib/THIRD-PARTY-LICENSES.txt`. Each list names only what that package's files hold, for its platform and edition: a tool whose packages differ keeps its list in `windows/` and `linux/` of its folder (`windows-academic/` and the like where the editions differ), and the package takes the files at the top of the folder and those of its own folder. The package's `license-texts/` holds the text of every license they name, of every standard text a `THIRD-PARTY-LICENSES.txt` of a tool or of `lib/` gives by id, and of the copies of standard texts left out of the files beside the tools and items; a text of several ids (`GPL-2.0`, `GPL-2.0-only`, `GPL-2.0-or-later`) is there once, and the files of the other ids say `same as <id>`. The build makes them from `components.json` (`license`, `source`, `listing`), `bundled.json` (what the package holds besides the tools and libraries), the libraries' POMs, `LibraryLicenses.java` (the license that replaces a POM's where the POM is wrong, the licenses of the code a jar bundles, and where the source code of the copyleft code is), the lists in `FragPipe-GUI/licenses/`, and `license-texts/`. It fails when `license-texts/` holds no text of a license the package names, when a tool has no row in the `listing`, when a library's POM names a license that `PomLicenses.java` does not map to an SPDX id, when a library bundles copyleft code and nothing says where its source code is, or when an entry of `LibraryLicenses.java` is for a version of a library that `lib/` does not hold. `makeReleaseInstaller` and `makeReleaseZipLinux` also fail while a text in `license-texts/` starts with `DRAFT`. Mark the `source` of a tool whose repository is private with `"public": false`. Run `./gradlew writeLicensesWindows writeMasterLicenseWindows` to see the lists in `FragPipe-GUI/build/components/windows/`. `LICENSE-AUDIT.md` records what each tool's repository and zip hold, and what is still missing.
- `./gradlew screenshots` in `FragPipe-GUI` renders every tab and sub-tab of the GUI to PNG files, for comparing layouts before and after a change: for each screen size (`-PscreenshotSizes`, default `1280x720,1920x1080`), `FragPipe-GUI/build/screenshots/<W>x<H>/` gets the window maximized on that screen, the whole page of each tab and `metrics.tsv`. It opens FragPipe's window for about a minute and leaves your FragPipe settings alone. `build.gradle` lists its options.
- In a checkout made before `tools/` left git, run `git checkout -- :/tools`, pull, delete `tools/`, then run `./gradlew fetchTools`.
