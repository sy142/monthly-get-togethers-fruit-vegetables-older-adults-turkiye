# Monthly get-togethers and daily fruit and vegetable consumption among older adults in Türkiye, 2025

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25643898.svg)](https://doi.org/10.5281/zenodo.25643898)

Analysis code and aggregated outputs for a cross-sectional study of the 2025 Income and Living Conditions Survey (ILCS; the Turkish implementation of EU-SILC) of the Turkish Statistical Institute (TurkStat).

The study compares people aged 65 years or older who do and do not get together with friends, family or relatives for a meal or a drink at least once a month (survey item FY050). It examines how often they eat both fruit and vegetables every day, among those living with others and those living alone (8998 older adults in 6682 households; 7417 living with others and 1581 living alone).

## What is here

| Folder | Content |
|---|---|
| `Codes/` | R and Python scripts for data checks, models, household bootstrap, tables and figures |
| `Results/` | Aggregated outputs: results of each analysis (`01`–`45`, csv), main and supplementary tables (csv), the numbers of `01`–`44` in one file (`sayilar.json`), variable definitions (`degisken_tanimlari.csv`), session and package information |
| `Figures/` | Main and supplementary figures (PNG and PDF) with captions (`figur_altyazilari.md`) |

Main scripts:

| File | What it does |
|---|---|
| `Codes/analiz.R` | Single entry point: reads the data, runs the checks, fits all models and writes the numbered results; calls the next two scripts |
| `Codes/bootstrap_kontrol.py` | Rebuilds the primary estimate in Python and runs the household bootstrap |
| `Codes/tablolar.R` | Writes the main and supplementary tables and `Results/sayilar.json` |
| `Codes/figurler.py` | Draws the figures; the style is set in `Codes/figur_stili.py` and the labels in `Codes/etiketler.json` |
| `Codes/genel_oranlar.py` | Derives four overall values from the published csv files (`Results/45_overall_values.csv`); needs no microdata |

## What is not here

The ILCS microdata are owned by TurkStat and are released to researchers under a microdata user agreement. Under Statistical Law No. 5429 they cannot be transferred to third parties or reproduced. No microdata, no person-level derived file and no unmasked figure data are in this repository. All numbers are survey-weighted aggregates or unweighted counts, and cells with fewer than 20 people or events are not shown. The microdata can be requested from TurkStat (https://www.tuik.gov.tr).

## How to reproduce

1. Obtain the 2023, 2024 and 2025 ILCS cross-sectional microdata sets from TurkStat. Prepare two files: `gyka_2023_2025.rds`, the person records of the three years merged with the household variables, and `yetiskin_2025.parquet`, the records of adults in 2025. The variables used are listed with their survey codes and coding in `Results/degisken_tanimlari.csv`. The estimates in the tables and figures refer to 2025. The script first checks that the input is the version used here (file checksum and record counts), so a file prepared elsewhere needs its own checksum in that line of `Codes/analiz.R`.
2. Give the folder that holds the two files in the environment variable `GYKA_VERI`, or in a one-line text file named `veri_klasoru.txt` in the root folder.
3. Use R 4.6.1 and Python 3.13 with the package versions listed in `Results/sessionInfo.txt` and `Results/python_ortam.txt`. The R script calls Python through the environment variable `PYTHON` (default `python`).
4. Run `Rscript --vanilla Codes/analiz.R` from the root folder. It takes about 13 minutes with 14 parallel workers. The number of workers is set with `ANALIZ_ISCI` and does not change the results. `ONBELLEK_YENILE=1` ignores saved intermediate files.
5. Run `python Codes/figurler.py` to draw the figures. They are drawn from files that step 4 writes and that stay on the local computer, because these files hold unmasked counts.
6. Run `python Codes/genel_oranlar.py` for the overall values. This step works with the files in `Results/` alone.

Seeds are set in the scripts: 20261222 for the household splits and the 1000 bootstrap replicates of the block model, and 20261213 for the 2000 bootstrap replicates of the primary estimate.

## Font

The figures use FigurSans, three static cuts made from the Mona Sans variable font (https://github.com/github/mona-sans) and renamed as its license requires. The font files are released under the SIL Open Font License 1.1 (`Codes/fonts/OFL.txt`).

## Source acknowledgement

Source of the data: Turkish Statistical Institute (TurkStat), Income and Living Conditions Survey, 2023, 2024 and 2025 cross-sectional microdata sets. Table used for the external check: Eurostat, `ilc_mdes10a`.

## Licenses

Code is released under the MIT License (see `LICENSE`). Text, tables, figures and other outputs are released under CC BY 4.0. The font files keep their own license.

## Authors

- Salim Yılmaz (corresponding author), Department of Healthcare Management, Acibadem Mehmet Ali Aydinlar University, Istanbul, Türkiye. ORCID: 0000-0003-2405-5084. Email: salim.yilmaz@acibadem.edu.tr
- Ahmet Murat Günal, Department of Nutrition and Dietetics, Haliç University, Istanbul, Türkiye. ORCID: 0000-0001-9109-1080

## How to cite

See `CITATION.cff`. The Zenodo DOI for all versions is https://doi.org/10.5281/zenodo.25643898.
