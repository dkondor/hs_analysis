# hs_analysis

Scripts and data for the preprint article: <br>
Peter Turchin, Jennifer Larson, Harvey Whitehouse, Kathryn Bard, Jenny Reddish, Matilda Peruzzo, James S. Bennett, Dániel Kondor, Daniel Hoyer, Pieter François (2025):<br>
The Rise and Fall of Human Sacrifice: A Quantitative Analysis of Evidence from World History <br>
OSF preprint, available at: https://osf.io/ve26m

## Data and requirements

The scripts are written in R and use the following libraries:
```
ggplot2 (3.4.4)
ggpubr (0.6.0)
tidyverse (2.0.0)
readxl (1.4.3)
```

The analysis was run under R version 4.3.3 with the versions of packages given in parentheses; however, it is expected to run and produce the same results on any reasonable recent version of R and the required packages.

It is recommended to run the scripts in an interactive environment (e.g. RStudio) where results can be inspected.

The following datasets were used:
 - Seshat Equinox 2020 data release. Available at https://seshat-db.com/downloads_page/ and included here as `Equinox2020.05.2023.xlsx`
 - Human sacrifice dataset. Available as the SI of the preprint and included here as `human_sacrifice 30 May 2024.csv`
 - Variable descriptions, created manually from the Equinox release, and included here as `preprocessing_updated/variables.csv`

## Running the scripts

The `preprocessing_updated` folder contains three scripts that perform necessary preprocessing on the Equinox dataset before the main analysis. The output of this is already included in this repository, so it is not necessary to rerun them, however, they are included for completeness and reproducibility. The three scripts should be run in the order indicated by the numeric index in their file names. The scripts should be run with the working directory set to the `preprocessing_updated` subfolder (the `setwd()` call at the beginning of the scripts should be adjusted accordingly. These scripts will generate the following files:
```
preprocessing_updated/polity_duration.csv
preprocessing_updated/TSDat123.csv
TableData.Rdata
```

The main analysis is in the `HS_analysis_new_uniq.R`, which should be run from the repository's main directory as its working directory (adjust the `setwd()` call accordingly at the beginning). This will produce `AggrDat_20250814.Rdata` with the results of some intermediate processing (included here as well) and the figures included in our preprint under the `paper_figs_20250814/` folder. Regression results are displayed inline.



