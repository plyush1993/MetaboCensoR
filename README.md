[![Project Status: Active – The project has reached a stable, usable state and is being actively developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![R-CMD-check](https://github.com/plyush1993/MetaboCensoR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/plyush1993/MetaboCensoR/actions/workflows/R-CMD-check.yaml)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.22995557.svg)](https://doi.org/10.5281/zenodo.22995557)
![](https://img.shields.io/github/v/release/plyush1993/MetaboCensoR?color=teal&logo=github&logoColor=white&label=)
[![](https://img.shields.io/badge/-2986cc.svg?style=flat&logo=r&logoColor=white?)](https://cran.r-project.org/index.html)
[![License](https://img.shields.io/badge/GPLv3-indianred.svg?style=flat&maxAge=2678400)](https://choosealicense.com/licenses/gpl-3.0/)

# ***MetaboCensoR*** <img src="https://raw.githubusercontent.com/plyush1993/MetaboCensoR/main/inst/www/metabocensor_logo.png" align="right" height="200" width="180" alt="MetaboCensoR logo">

<img src="https://raw.githubusercontent.com/plyush1993/MetaboCensoR/main/inst/www/toc.png" align="center" width="580">

### Description :bookmark_tabs:
The [`R`](https://www.r-project.org/) package and [`Shiny`](https://www.shinyapps.io/) App for filtering redundant features in LC-MS peak table and associated .mgf file, available through an interactive GUI or standalone R functions. 

- Read the output peak table from [`mzMine`](https://mzio.io/mzmine-news/), [`xcms`](https://www.bioconductor.org/packages/release/bioc/html/xcms.html), [`MS-DIAL`](https://systemsomicslab.github.io/compms/msdial/main.html), and `Generic format`.<br>
Check compatibility with [`input examples`](https://github.com/plyush1993/MetaboCensoR/tree/main/Input_Examples).
  - Filter features detected in blank sample group(s) with a widget.
  - Filter Isotopes/Dimers, Adducts, Neutral Loses, In-Source Fragments, Mispicked Ions & Saturated (Ringing) Ions, and generate annotation tables.
  - Filter features by Zero, RSD, D-ratio, Mean, and Min values using selectable logical rules with a widget.
  - Filter peaks by *m/z*, *RT*, RMD, AMD bounds and a target peak list to remove/keep with a widget.
- Compile the final filtered peak table, and filter [`MGF file`](https://fiehnlab.ucdavis.edu/projects/lipidblast/mgf-files) according to the final peak table.

:bulb:<ins>**Learn More**</ins>: Check out the [`Tutorial`](https://github.com/plyush1993/MetaboCensoR/blob/main/MetaboCensoR_tutorial.pdf) for a full GUI walkthrough.<br>
:book:<ins>**Manuscript**</ins>: Read our [`Publication`](https://doi.org/10.64898/2026.07.02.735197) for the detailed methodology and benchmarking reports.<br>
:test_tube:<ins>**Case Studies**</ins>: Visit the [`Examples repository`](https://github.com/plyush1993/MetaboCensoR_Examples) for application and evaluation examples.<br>
:cloud:<ins>**Server-hosted App**</ins>: [`Run MetaboCensoR`](https://plyush1993-metabocensor.share.connect.posit.cloud/) online through [`Posit Connect`](https://posit.co/products/enterprise/connect), subject to hosting resource and usage limits.<br>
:globe_with_meridians:<ins>**Browser-based App**</ins>: [`Run MetaboCensoR`](https://plyush1993.github.io/MetaboCensoR-shinylive/) directly in your browser through [`Shinylive`](https://posit-dev.github.io/r-shinylive/) without installing R.<br>
:computer:<ins>**R Functions**</ins>: Use standalone functions to run filtering workflows directly in R. Check out the [`GitHub Pages`](https://plyush1993.github.io/MetaboCensoR/index.html) for details. See the full function [`reference list`](https://plyush1993.github.io/MetaboCensoR/reference/index.html), the [`Functions Intro`](https://plyush1993.github.io/MetaboCensoR/articles/function-reference.html) for a short introduction to available functions and parameters, and the [`Workflow Vignette`](https://plyush1993.github.io/MetaboCensoR/articles/orbi-workflow.html) for a complete analysis example.

<details>
  <summary><b>Server GUI Map&nbsp;&nbsp;</b></summary>
  <br/>
</a>
<img src="https://raw.githubusercontent.com/plyush1993/MetaboCensoR/main/inst/www/Server_Map.png" align="center" width="700" height="400" alt="MetaboCensoR server map">
</a>
</details><br>

### Launch the App :rocket:
**Shiny-Posit: Server-hosted app**<br>
[**`plyush1993-metabocensor.share.connect.posit.cloud`**](https://plyush1993-metabocensor.share.connect.posit.cloud/) <br><br>
**Shinylive: Browser-based app**<br>
[**`plyush1993.github.io/MetaboCensoR-shinylive/`**](https://plyush1993.github.io/MetaboCensoR-shinylive/) <br><br>
**R: Local installation**<br>

```r
if (!require("BiocManager", quietly = TRUE)) {
    install.packages("BiocManager")
}
if (!require("remotes", quietly = TRUE)) {
    install.packages("remotes")
}
remotes::install_github("plyush1993/MetaboCensoR", INSTALL_opts = "--no-multiarch", build_vignettes = T)
```
or
```r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("plyush1993/MetaboCensoR")
```
**Run GUI Locally**
```r
MetaboCensoR::run_metabocensor()
```
Alternatively, Windows users can launch the app automatically using a [`.bat`](https://github.com/plyush1993/MetaboCensoR/blob/main/MetaboCensoR.bat) file. After installing R, and MetaboCensoR, edit the batch file so that `REXE` points to your `Rscript.exe.`

<br>

> [!IMPORTANT]
> [`R 4.5.0`](https://cran.r-project.org/bin/windows/base/old/4.5.0/)<br/>
> [`SESSION INFO`](https://github.com/plyush1993/MetaboCensoR/blob/main/session_info.txt)<br/>
> [`CHANGELOG`](https://github.com/plyush1993/MetaboCensoR/blob/main/CHANGELOG.md)
<br>

### Citation :link:
If you use **`MetaboCensoR`**, please cite:

> [Plyushchenko I.V. & Luzzatto-Knaan T. "*MetaboCensoR*: A Shiny Application for Data Filtering in Untargeted LC-MS Metabolomics to Enhance Interpretability" *bioRxiv* 2026.07.02.735197](https://doi.org/10.64898/2026.07.02.735197)
<br/>

### Contact :mailbox_with_mail:
<div align="left">
<a href="https://github.com/plyush1993/MetaboCensoR/issues"><img src="https://img.shields.io/badge/%F0%9F%90%9E-ff9900?style=for-the-badge" height="28" alt="Bugs" style="vertical-align: middle;"/></a>
  <span style="font-weight: bold; vertical-align: middle;"></span>
  <a href="mailto:plyushchenko.ivan@gmail.com"><img src="https://img.shields.io/badge/-4a9edc?style=for-the-badge&logo=gmail" height="28" alt="Email" style="vertical-align: middle;"/></a>
  <a href="https://github.com/plyush1993"><img src="https://img.shields.io/static/v1?style=for-the-badge&message=%20&color=181717&logo=GitHub&logoColor=FFFFFF&label=" height="28" alt="GH" style="vertical-align: middle;"/></a>
  <a href="https://orcid.org/0000-0003-3883-4695"><img src="https://img.shields.io/badge/-A6CE39?style=for-the-badge&logo=ORCID&logoColor=white" height="28" alt="ORCID" style="vertical-align: middle;"/></a>
</div>
