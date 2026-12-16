FragPipe is a comprehensive computational platform designed for the analysis of mass spectrometry-based proteomics data. It includes a Graphical User Interface and pipeline wrapper code (FragPipe-GUI), distributed alongside various independent software tools and workflow files. FragPipe can be run using GUI or in the command line mode, on Windows, Linux, or in the cloud environment. It is powered by [MSFragger](https://msfragger.nesvilab.org/) - an ultrafast proteomic search engine suitable for both conventional and "open" (wide precursor mass tolerance) peptide identification. FragPipe includes Percolator and the [Philosopher](https://nesvilab.github.io/philosopher/) toolkit for downstream post-processing of MSFragger search results (PeptideProphet, iProphet, ProteinProphet), FDR filtering, and multi-experiment summary report generation. FragPipe includes MSBooster module for deep-learning based rescoring of peptide identifications. In open searches, MSFragger removes artifacts with the Crystal-C algorithm, and [PTM-Shepherd](https://github.com/Nesvilab/PTM-Shepherd) is included to aid interpretation of results from "open" and "mass offset" searches for post-translational modifications (PTM). FragPipe supports all modes of quantification, including MS1-based isotope labeling (e.g. SILAC) or MS1-based label-free quantification with FDR-controlled match-between-run (LFQ-MBR) using IonQuant [IonQuant](https://ionquant.nesvilab.org/), TMT/iTRAQ isobaric labeling-based quantification using IonQuant and [TMT-Integrator](https://tmt-integrator.nesvilab.org/). FragPipe provides a comprehensive list of workflows for the analysis of data independent acquisition (DIA) data: peptide identification directly from DIA files with MSFragger-DIA, DIA-Umpire/MSFragger, and diaTracer/MSFragger, empirical spectral library building with FragSpecLib, spectral library prediction and transfer learning with FragCast, and library search and quantification with FragDIA (or Skyline).
{: .home-intro}

## Find a tutorial

{% include home-cards.html %}

## Supported instruments and file formats
The table below shows the compatibility of FragPipe workflow components with different spectral file formats.

_Bruker .d indicates ddaPASEF and diaPASEF files from timsTOF, other Bruker .d files should be converted to .mzML. Please also note that timsTOF data requires [Visual C++ Redistributable for Visual Studio 2017](https://aka.ms/vs/16/release/VC_redist.x64.exe) in Windows. If you see an error saying cannot find Bruker native library, please try to install the Visual C++ redistibutable._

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
| Empirical spectral library generation | ✔     | ✔             | ✔           | ✔     | 
| FragDIA search and quantification  | ✔     | ✔             | ✔           |       | 

_DIA data acquired with overlapping/staggered windows must be [converted to mzML with demultiplexing](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-thermo-dia-raw-files-with-staggered-windows)._

_† Artifact removal corrects the peptide sequence for all formats, but corrects the precursor mass and charge from MS1 scans only for .mzML, .mzXML, and Thermo .raw files._

## Help and resources

<div class="home-grid" markdown="1">
<div class="home-panel" markdown="1">

### How to run

- **Windows**: [download](https://fragpipe.info/fragpipe/) and run `FragPipe-x.x-installer.exe`, then open **FragPipe x.x** from the Start menu or the desktop.
- **Linux**: [download](https://fragpipe.info/fragpipe/) and unzip `FragPipe-x.x-linux.zip`, then run the `fragpipe` script in its `bin` folder.
- **Docker**: pull the [Docker image](https://hub.docker.com/r/fcyucn/fragpipe) (see [Docker and Singularity](https://fragpipe.nesvilab.org/docs/tutorial_docker.html)).

See [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html) for details.
</div>
<div class="home-panel" markdown="1">

### Questions and technical support

View previous questions and bug reports in the [FragPipe issue tracker](https://github.com/Nesvilab/FragPipe/issues), or open a new issue there.

For other tools developed by the Nesvizhskii lab, visit our website [nesvilab.org](https://www.nesvilab.org).
</div>
<div class="home-panel" markdown="1">

### Additional documentation

- [DIA-Umpire](https://diaumpire.nesvilab.org/)
- [diaTracer](https://diatracer.nesvilab.org/)
- [FragDIA](https://fragpipe.nesvilab.org/docs/tutorial_fragdia.html)
- [FragCast](https://fragpipe.nesvilab.org/docs/tutorial_fragcast.html)
- [FragNovo](https://fragpipe.nesvilab.org/docs/tutorial_denovo.html)
- [FragViz](https://fragpipe.nesvilab.org/docs/tutorial_fragviz.html)
- [MSFragger wiki](https://github.com/Nesvilab/MSFragger/wiki)
- [MSBooster](https://github.com/Nesvilab/MSBooster)
- [Philosopher](https://philosopher.nesvilab.org/)
- [PTMProphet-rs](https://github.com/Nesvilab/PTMProphet-rs)
- [PTM-Shepherd](https://github.com/Nesvilab/PTM-Shepherd)
- [IonQuant](https://ionquant.nesvilab.org/)
- [TMT-Integrator](https://tmt-integrator.nesvilab.org/)
- [MBG](https://github.com/Nesvilab/MBG)
</div>
<div class="home-panel" markdown="1">

### Integration

FragPipe is open source, and its output is supported by:

- [Skyline](https://skyline.ms/project/home/software/Skyline/begin.view)
- [AlphaPeptDeep](https://github.com/MannLabs/alphapeptdeep)
- [AlphaPeptStats](https://github.com/MannLabs/alphapeptstats)
- [AlphaMap](https://github.com/MannLabs/alphamap)
- [directLFQ](https://github.com/MannLabs/directlfq)
- [MSstats](https://msstats.org/)
- [picked_group_fdr](https://github.com/kusterlab/picked_group_fdr)
- [FragPipe-Analyst](http://fragpipe-analyst.nesvilab.org/)
</div>
</div>

## Key references

<div class="refs" markdown="1">

##### Database search
- Kong, A. T., Leprevost, F. V., Avtonomov, D. M., Mellacheruvu, D., & Nesvizhskii, A. I. (2017). MSFragger: ultrafast and comprehensive peptide identification in mass spectrometry–based proteomics. Nature Methods, 14(5), 513-520.
- Yu, F., Teo, G. C., Kong, A. T., Haynes, S. E., Avtonomov, D. M., Geiszler, D. J., & Nesvizhskii, A. I. (2020). Identification of modified peptides using localization-aware open search. Nature Communications, 11, 4065.
- Yu, F., Haynes, S. E., Teo, G. C., Avtonomov, D. M., Polasky, D. A., & Nesvizhskii, A. I. (2020). Fast quantitative analysis of timsTOF PASEF data with MSFragger and IonQuant. Molecular & Cellular Proteomics, 10(9), 1575-1585.
- Teo, G. C., Polasky, D. A., Yu, F., Nesvizhskii, A. I. (2020). A fast deisotoping algorithm and its implementation in the MSFragger search engine. Journal of Proteome Research, 20(1), 498-505.


##### Chimeric spectra search
- Yu, F., Deng, Y. & Nesvizhskii, A.I. (2025). MSFragger-DDA+ enhances peptide identification sensitivity with full isolation window search. Nature Communications, 16, 3329.


##### Glyco/Labile search
- Polasky, D. A., Yu, F., Teo, G. C., & Nesvizhskii, A. I. (2020). Fast and Comprehensive N-and O-glycoproteomics analysis with MSFragger-Glyco. Nature Methods, 17, 1125-1132.
- Polasky, D. A., Geiszler, D. J., Yu, F., & Nesvizhskii, A. I. (2022). Multiattribute Glycan Identification and FDR Control for Glycoproteomics. Molecular & Cellular Proteomics, 21(3), 100205.
- Polasky, D. A., Geiszler, D. J., Yu, F., Kai, Li., Teo, G. C., & Nesvizhskii, A. I. (2023). MSFragger-Labile: A Flexible Method to Improve Labile PTM Analysis in Proteomics. Molecular & Cellular Proteomics, 22(5), 100538.
- Polasky, D. A., Lu, L., Yu, F., Li, K., Shortreed, M. R., Smith, L. M., & Nesvizhskii, A. I. (2025). Quantitative proteome-wide O-glycoproteomics analysis with FragPipe. Analytical and Bioanalytical Chemistry, 417(5), 921-930.


##### PTM
- Chang, H. Y., Kong, A. T., da Veiga Leprevost, F., Avtonomov, D. M., Haynes, S. E., & Nesvizhskii, A. I. (2020). Crystal-C: A computational tool for refinement of open search results. Journal of Proteome Research, 19(6), 2511-2515.
- Geiszler, D. J., Kong, A. T., Avtonomov, D. M., Yu, F., da Veiga Leprevost, F., & Nesvizhskii, A. I. (2020). PTM-Shepherd: analysis and summarization of post-translational and chemical modifications from open search results. Molecular & Cellular Proteomics, 20, 100018.
- Geiszler, D. J., Polasky, D. A., Yu, F., & Nesvizhskii, A. I. (2023). Detecting diagnostic features in MS/MS spectra of post-translationally modified peptides. Nature Communications, 14, 4132.


##### DIA
- Tsou, C. C., Avtonomov, D., Larsen, B., Tucholska, M., Choi, H., Gingras, A. C., & Nesvizhskii, A. I. (2015). DIA-Umpire: comprehensive computational framework for data-independent acquisition proteomics. Nature methods, 12(3), 258-264.
- Yu, F, Teo, G. C., Kong, A. T., Fröhlich, K., Li, G. X. , Demichev, V, Nesvizhskii, A..I. (2023). Analysis of DIA proteomics data using MSFragger-DIA and FragPipe computational platform, Nature Communications 14, 4154.


##### DIA-PASEF
- Li, K., Teo, G. C., Yang, K. L., Yu, F., & Nesvizhskii, A. I. (2025). diaTracer enables spectrum-centric analysis of diaPASEF proteomics data. Nature Communications, 16, 95.


##### DDA quantification
- Yu, F., Haynes, S. E., & Nesvizhskii, A. I. (2021). IonQuant enables accurate and sensitive label-free quantification with FDR-controlled match-between-runs. Molecular & Cellular Proteomics, 20, 100077.


##### Miscellaneous

- da Veiga Leprevost, F., Haynes, S. E., Avtonomov, D. M., Chang, H. Y., Shanmugam, A. K., Mellacheruvu, D., Kong, A. T., & Nesvizhskii, A. I. (2020). Philosopher: a versatile toolkit for shotgun proteomics data analysis. Nature Methods, 17(9), 869-870.
- Yang, K. L., Yu, F., Teo, G. C., Kai, L., Demichev, V., Ralser, M., & Nesvizhskii, A. I. (2023). MSBooster: improving peptide identification rates using deep learning-based features. Nature Communications, 14, 4539.

</div>

## Building from scratch

You don't need to have Gradle installed, the Gradle wrapper included in this repository will be used. From the root directory of the repository issue the following commands:

```bash
cd FragPipe-GUI
./gradlew makeReleaseInstaller # for Windows
./gradlew makeReleaseZipLinux # for Linux
```
    
The `FragPipe-x.x-installer.exe` will be in the `FragPipe-GUI/build/installer` directory.
The `FragPipe-x.x-linux.zip` will be in the `FragPipe-GUI/build/github-release` directory.
