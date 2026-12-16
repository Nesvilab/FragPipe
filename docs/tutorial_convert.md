# Converting spectral files to mzML

FragPipe reads Thermo .raw files and Bruker timsTOF .d folders directly, so most analyses need no conversion: add the files on the Workflow tab as they are.
This page lists the cases that still need mzML files, and shows how to make them with MSConvert, part of the free [ProteoWizard](https://www.proteowizard.org/download.html) software.

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **No Mono on Linux.** FragPipe now reads Thermo .raw files on Linux without Mono. See [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html).
> * **DIA quantification without conversion.** FragDIA, which quantifies DIA data in the built-in DIA workflows, reads Thermo .raw files and timsTOF .d folders directly.

## When is conversion needed?
FragPipe reads mzML, mzXML, and MGF files, Thermo .raw files, and the .d folders of Bruker timsTOF instruments.

| Data | Convert to mzML? |
|---|---|
| Thermo .raw files: DDA data, or DIA data without overlapping windows | No. Add the .raw files as they are |
| Thermo .raw files: DIA data with overlapping (staggered) windows | Yes, with demultiplexing. See [Convert Thermo DIA .raw files with staggered windows](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-thermo-dia-raw-files-with-staggered-windows) |
| Bruker timsTOF .d folders: ddaPASEF and diaPASEF data | No. Add the .d folders as they are. See [Bruker timsTOF .d files](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#bruker-timstof-d-files) |
| Bruker .d folders from instruments other than timsTOF | Yes. See [Convert files from other instruments](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-files-from-other-instruments) |
| Files from other vendors' instruments, such as SCIEX .wiff, Agilent .d, or Waters .raw folders | Yes. See [Convert files from other instruments](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-files-from-other-instruments) |

One optional tool, which none of the built-in workflows use, reads only mzML files: **Philosopher** as the *Intensity extraction tool* on the DDA Isobaric sub-tab of the Quant tab. To use it with .raw or .d files, convert the files to mzML, or use **IonQuant** instead, as the built-in workflows do.

Convert to mzML rather than to mzXML or MGF, as not every step reads these formats:
* TMT-Integrator, spectral library building, and FragDIA need mzML, .raw, or .d files.
* IonQuant and PTM-Shepherd do not read MGF files. MGF files hold only the MS/MS spectra, so they cannot be used for MS1 quantification.
* MSFragger warns that its support for MGF files is limited, apart from MGF files written by ProteoWizard.

## Install MSConvert
On Windows, download the 64-bit installer of ProteoWizard from its [download page](https://www.proteowizard.org/download.html) and install it. Then start **MSConvert** from the ProteoWizard folder of the Start menu.
Use a recent version. If several versions of ProteoWizard are installed, the Start menu has a folder for each: start MSConvert from the newest one.

To convert files on Linux, see [Convert files on Linux](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-files-on-linux).

## Convert Thermo .raw files (DDA or DIA data with non-staggered windows)
FragPipe reads .raw files directly, so this conversion is only needed in the cases listed [above](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#when-is-conversion-needed), or to use the files with other software. The same settings apply to the files of other vendors' instruments. In the MSConvert window:

1. Next to **File**, click **Browse**, select the .raw files, and click **Add** to put them in the list of files.
2. Under **Output Directory**, click **Browse** and choose the folder for the mzML files.
3. Under **Options**, set **Output format** to **mzML** and **Binary encoding precision** to **64-bit**, and check **Write index**, **TPP compatibility**, and **Use zlib compression**. Leave **Package in gzip** unchecked: FragPipe does not read gzipped (.mzML.gz) files.
4. Check the list of filters. It must start with **peakPicking**, with the parameters `vendor msLevel=1-`: peak picking (centroiding) with the vendor's algorithm works only as the first filter. The **zeroSamples** filter (`removeExtra 1-`), which removes runs of zero-intensity points from the spectra, can follow it, as in the screenshot below.
   To add the peak picking filter, choose **Peak Picking** in the list under **Filters**, set **Algorithm** to **Vendor**, enter `1` in the first **MS Levels** box and leave the second one empty (for all MS levels), click **Add**, and drag the new row to the top of the list.
5. Click **Start**.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/msconvert.png)

The same conversion from the command line, run in the folder of the .raw files:

```
msconvert.exe --mzML --64 --zlib --filter "peakPicking vendor msLevel=1-" --filter "zeroSamples removeExtra 1-" *.raw
```

Add `-o <folder>` to write the mzML files to another folder.

## Convert Thermo DIA .raw files with staggered windows
In DIA methods with staggered windows, the isolation windows overlap by 50%. (A small overlap at the edges of the windows, as in most DIA methods, does not count.)
FragPipe does not demultiplex such spectra itself, so convert the .raw files as described [above](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-thermo-raw-files-dda-or-dia-data-with-non-staggered-windows), and in step 4 also add the **Demultiplex** filter after the other filters, with the settings shown below (**MSX (Overlap and Non-Overlap)**, with a **Mass Error** of 10 ppm).

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/msconvert_staggered_DIA.png)

From the command line:

```
msconvert.exe --mzML --64 --zlib --filter "peakPicking vendor msLevel=1-" --filter "zeroSamples removeExtra 1-" --filter "demultiplex massError=10.0ppm" *.raw
```

Then add the mzML files on the Workflow tab, and check that their data type is DIA.

## Convert files from other instruments
FragPipe cannot read the files of SCIEX, Agilent, Waters, or Shimadzu instruments, or the .d folders of Bruker instruments other than timsTOF. Convert them to mzML with MSConvert, with the same settings as for [Thermo .raw files](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-thermo-raw-files-dda-or-dia-data-with-non-staggered-windows), including vendor peak picking as the first filter. Then add the mzML files on the Workflow tab.

## Convert files on Linux
FragPipe reads Thermo .raw files and timsTOF .d folders on Linux too, so on Linux, as on Windows, only the cases listed [above](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#when-is-conversion-needed) need conversion.
The ProteoWizard [download page](https://www.proteowizard.org/download.html) offers two versions for Linux: a .NET version that converts Thermo, Bruker, and Waters files, and a Docker image that runs the Windows version of MSConvert with Wine and converts the files of the other vendors too.
The Docker image is named `proteowizard/pwiz-skyline-i-agree-to-the-vendor-licenses`: to use it, you must agree to the licenses of the vendors' libraries. For example, to convert a SCIEX file in `/path/to/data`:

```
docker run -it --rm -v /path/to/data:/data proteowizard/pwiz-skyline-i-agree-to-the-vendor-licenses wine msconvert /data/sample.wiff --mzML --64 --zlib --filter "peakPicking vendor msLevel=1-" --filter "zeroSamples removeExtra 1-" -o /data
```

## Bruker timsTOF .d files
Do not convert timsTOF data: FragPipe reads the .d folders of ddaPASEF and diaPASEF data directly. Add them on the Workflow tab like files.
diaTracer, which extracts pseudo-MS/MS spectra from diaPASEF data, reads only folders whose names end in a lower-case `.d`.

If you need mzML files for another program, set the **Options** as for [Thermo .raw files](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-thermo-raw-files-dda-or-dia-data-with-non-staggered-windows), and also check **Combine ion mobility scans**. Use the filters **peakPicking** (vendor, MS levels 1-) and **scanSumming**, as shown below.
With **scanSumming**, the converted file has **no ion mobility** data, so it is **not suitable** for MS1-based quantification.

![](https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/10.jpg)

## Check the converted files
Before an analysis starts, FragPipe checks that the spectra of the first input file are centroided, if that file is an mzML (or mzXML) file. If they are not, it stops with a message that the file *has non-centroid scans*. Convert the files again with **peakPicking** as the first filter, as described in [Convert Thermo .raw files](https://fragpipe.nesvilab.org/docs/tutorial_convert.html#convert-thermo-raw-files-dda-or-dia-data-with-non-staggered-windows).
FragPipe checks only that one file, so convert all the files of an analysis with the same settings.
