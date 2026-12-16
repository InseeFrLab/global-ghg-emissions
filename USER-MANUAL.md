# User Manual

## Building global Air Emission Accounts (AEAs) compatible with FIGARO

This manual explains how to install and run the **global-ghg-emissions** project: an R program that estimates global Air Emission Accounts (GHG emissions by country × industry) at a level of detail compatible with the FIGARO multi-regional input-output tables produced by the European Commission. Combined with FIGARO tables, the output enables environmentally extended input-output analysis, such as carbon footprint calculation.

The program replicates the methodology designed by Eurostat (see the methodological note stored in the `documentation/` folder of the repository) and adds a methodological variant based on the PRIMAP database.

> **Important:** the repository does **not** contain the source data. You must download it yourself (Section 3) and store it in the right folders with the right file names. This is the only tedious part of the process: once the sources are in place, running the program is a single command.

---
## What is the purpose of this code ?

Every year, Eurostat publishes estimates of the GHG footprint of EU countries, based on the FIGARO multi-regional input-output tables. Underlying those estimates are global vectors of GHG emissions by country and industry developped by Eurostat, known as "Air Emission Accounts". Eurostat does not publish those global Air Emission Accounts as a standalone product, but they can be recovered from the footprint results.

Therefore, **the first goal of the project is to increase the accessibility and transparency of the global Air Emission Accounts Eurostat has developped**. The code in this repo allows the user to :
- Recover Eurostat's global Air Emission Accounts from their footprint results, using the script `process_global_AEA_estimated_by_eurostat.R`.
- Get a better understanding of the way those Air Emissions are compiled, and possibily develop variants of them.

**The second goal of the project is simply to improve timeliness compared to Eurostat's own release.** Eurostat usually releases their footprint estimates relating to year T-2 towards the end of year T. However, the necessary inputs to estimate global Air Emission Accounts for year T-2, mainly FIGARO and EDGAR, are available earlier, around July of year T. Using the code in this repo, the user can therefore gain around 5 months in the overall process, and be able to estimate their own footprints relating to year T-2 as soon as FIGARO is available, rather than having to wait until the end of the year.

---
## 1. Prerequisites and installation

- **R** (a recent version, ideally ≥ 4.2).
- The **tidyverse** and **readxl** packages:

```r
install.packages(c("tidyverse", "readxl"))
```

- Clone or download the repository:

```bash
git clone https://github.com/InseeFrLab/global-ghg-emissions.git
```

- Open `global-ghg-emissions.Rproj` in RStudio (or set the repository root as your working directory). All scripts are run **from the repository root**, so relative paths such as `scripts/main.R` resolve correctly.

---

## 2. Step 0: configure your local paths

The program needs to know (a) where you stored the downloaded sources and (b) where you want the results to be written. This is done through a small personal file that is **not shared on the repository**: `scripts/local_path_not_shared.R`.

Create this file in the `scripts/` folder, with exactly two lines:

```r
local_path_sources <- "C:/.../the_folder_where_my_sources_are"
local_path_output   <- "C:/.../the_folder_where_i_want_the_results_to_be"
```

... and that's it. Use forward slashes (`/`) on Windows to avoid escaping issues. Every path in the program derives from these two variables (`scripts/data_paths.R` reads them at the start of every run).

If this file is missing, the program fails immediately with a "cannot open file 'scripts/local\_path\_not\_shared.R'" error.

---

## 3. Step 1: download the sources

The program reads 9 sources. For each one: create the sub-folder indicated below **inside your `local_path_sources` folder**, download the file from the indicated website, and give it the **exact file name** expected by the code (rename it after download if needed, especially for OECD and ONS files whose download names vary).

> **Licence caution (EDGAR):** for non-European countries, EDGAR uses data from IEA Greenhouse Gas Emissions from Energy ([http://www.iea.org/data-and-statistics](http://www.iea.org/data-and-statistics)), as modified by the Joint Research Centre, licensed under CC BY-NC-ND 4.0. If you wish to use the EDGAR data for those countries outside the terms of that licence, in particular for commercial purposes, contact the IEA at [compliance@iea.org](mailto:compliance@iea.org). See Section 8 for details.

### 3.1 EDGAR (`AEA` core input) — folder `EDGAR/`

**Where:** [https://edgar.jrc.ec.europa.eu/dataset\_ghg2025](https://edgar.jrc.ec.europa.eu/dataset_ghg2025) (EDGAR\_2025\_GHG database, 2025 release, coverage 1970-2024)

In **"Annual totals by sector and country (1970-2024)"**, download the four `.xlsx` files:


| Download link on the EDGAR page | Save as                             |
| ------------------------------- | ----------------------------------- |
| IEA-EDGAR CO2                   | `IEA_EDGAR_CO2_1970_2024.xlsx`      |
| EDGAR CH4                       | `EDGAR_CH4_1970_2024.xlsx`          |
| EDGAR N2O                       | `EDGAR_N2O_1970_2024.xlsx`          |
| EDGAR F-gases grouped in CO2eq  | `EDGAR_AR5g_F-gases_1990_2024.xlsx` |


Cautions:

- The F-gases file starts in 1990, the three others in 1970. The program handles this.
- In the 2025 release, the last year (2024) of IEA fuel combustion CO2 is extended by a Fast-Track methodology and is of lower quality than the rest of the series.
- When updating to a newer release, check the last year actually populated in the files before extending the estimation years in `main.R`.

### 3.2 Official Eurostat AEA — folder `AEA_eurostat/`

**Where:** [https://ec.europa.eu/eurostat/web/main/data/database](https://ec.europa.eu/eurostat/web/main/data/database)

In the data navigation tree: *Detailed datasets → Environment and energy → Environment (env) → Emissions of greenhouse gases and air pollutants (env\_air) → Air emission accounts (env\_air\_aa) → Air emissions accounts by NACE Rev. 2 activity (env\_ac\_ainah\_r2)*.

Open the **Databrowser** and select:

- `airpol` = CO2, CH4, N2O, HFC\_CO2E, PFC\_CO2E, NF3\_SF6\_CO2E
- `geo` = all available categories
- `nace_r2` = all available categories
- `time` = from 2010 to the most recent year available
- `unit` = THS\_T (thousand tons)

Download with options **"SDMX-CSV 2.0"** and **"All selected dimensions"**, and save the file as:  
`estat_env_ac_ainah_r2_filtered_en.csv`

### 3.3 Official UK AEA (ONS) — folder `AEA_great_britain/`

**Where:** [https://www.ons.gov.uk/economy/environmentalaccounts/datasets/ukenvironmentalaccountsatmosphericemissionsgreenhousegasemissionsbyeconomicsectorandgasunitedkingdom](https://www.ons.gov.uk/economy/environmentalaccounts/datasets/ukenvironmentalaccountsatmosphericemissionsgreenhousegasemissionsbyeconomicsectorandgasunitedkingdom)

Dataset: **"Atmospheric emissions: greenhouse gases by industry and gas"**. Download the `.xlsx` file (its name varies, e.g. "provisionalatmoshpericemissionsghg.xlsx" or "05atmoshpericemissionsghg.xlsx" depending on whether the release is provisional or definitive) and save it as:

`05atmoshpericemissionsghg.xlsx`

The program expects the current ONS format (time series as columns, since October 2024). If the source format changes again, the loading code in `process_AEA_great_britain.R` may need adjustments.

### 3.4 EU PEFA — folder `EU_PEFA/`

**Where:** [https://ec.europa.eu/eurostat/web/main/data/database](https://ec.europa.eu/eurostat/web/main/data/database)

In the tree: *Environment and energy → Environment (env) → Physical energy flow accounts (env\_pefa) → Energy supply and use by NACE Rev. 2 activity (env\_ac\_pefasu)*.

Open the **Databrowser** and select:

- `prod_nrg` = P14, P17 ("Motor spirit" and "Transport diesel")
- `geo` = EU27\_2020
- `nace_r2` = all available categories
- `stk_flow` = USE
- `time` = all available categories

Download with **"SDMX-CSV 2.0"** and **"All selected dimensions"**, and save as:  
`estat_env_ac_pefasu_filtered_en.csv`

This source is used only to compute a households / industry share of road transport emissions in the EU.

### 3.5 FIGARO tables — folder `FIGARO/`

**Where:** [https://ec.europa.eu/eurostat/fr/web/esa-supply-use-input-tables/database](https://ec.europa.eu/eurostat/fr/web/esa-supply-use-input-tables/database)

In: *FIGARO tables (2026 edition): annual EU inter-country supply, use and input-output tables → Input-output tables industry by industry → CSV flat format (for 64 industries)*.

Download **one file per estimation year** (i.e. for every year listed in `GLOBAL_estimation_years` in `main.R`, by default 2010-2024). The files follow the naming pattern:

`flatfile_eu-ic-io_ind-by-ind_26ed_<YEAR>.csv`

where `26ed` is the edition number (update it if you use a more recent edition, and adjust the file names accordingly).

### 3.6 OECD air transport CO2 — folder `OECD_air_transport/`

**Where:** [https://data-explorer.oecd.org/](https://data-explorer.oecd.org/)

In: *Environment and climate change → Air and Climate → Air transport CO2 emissions (experimental)*.

Select:

- Frequency of observation: Annual
- Reference area: all categories
- Flight types: All flights
- Emissions: Air emission accounts: air transport
- Methodology: SEEA (residence principle)

Download the `.csv` and **rename it** to:  
`OECD_air_transport_download_20_07_2026.csv`

(The date in the name reflects when the maintainers downloaded it; what matters is the exact name, not the date.)

### 3.7 OECD maritime transport CO2 — folder `OECD_maritime_transport/`

**Where:** [https://data-explorer.oecd.org/](https://data-explorer.oecd.org/)

In: *Environment and climate change → Air and Climate → Maritime transport CO2 emissions (experimental)*.

Select:

- Frequency of observation: Annual
- Reference area: all categories
- Vessel: All vessels

Download the `.csv` and **rename it** to:  
`OECD_maritime_transport_download_20_07_2026.csv`

### 3.8 Eurostat's own global AEA estimates — folder `global_AEA_estimated_by_eurostat/`

**Where:** [https://ec.europa.eu/eurostat/web/main/data/database](https://ec.europa.eu/eurostat/web/main/data/database)

In the tree: *Environment and energy → Environment (env) → Environmental footprints - modelling results (env\_fp)*, download the six datasets by **clicking directly on the download button from the navigation tree** (do not open the databrowser; this way you get a full `.tsv`):

- Carbon dioxide emission footprints (FIGARO application) (`env_ac_co2fp`) → `estat_env_ac_co2fp.tsv`
- Methane emission footprints (`env_ac_ch4fp`) → `estat_env_ac_ch4fp.tsv`
- Nitrous oxide emission footprints (`env_ac_n2ofp`) → `estat_env_ac_n2ofp.tsv`
- Hydrofluorocarbon emission footprints (`env_ac_hfcfp`) → `estat_env_ac_hfcfp.tsv`
- Perfluorocarbon emission footprints (`env_ac_pfcfp`) → `estat_env_ac_pfcfp.tsv`
- NF3-SF6 emission footprints (`env_ac_nf3sf6fp`) → `estat_env_ac_nf3sf6fp.tsv`

This source is used for two things :
- first, to obtain an (informational) comparison between our replication effort (output of the script `1_estimating_global_AEA_from_EDGAR.R`) and Eurostat's own results.
- second, to build a chainlinked series which preserves Eurostat estimates from year 2010 to T-3, and extends them with our own estimates for year T-2, in yoy % changes (output of the script `2_extending_eurostat_estimate.R`)

### 3.9 PRIMAP (for the methodological variant) — folder `PRIMAP/`

**Where:** [https://zenodo.org/records/15016289](https://zenodo.org/records/15016289) (PRIMAP-hist, version 2.6.1 page; the code currently loads version 2.7)

In the **Files** section, download the "final, no rounding" `.csv` file and save it as:  
`Guetschow_et_al_2025a-PRIMAP-hist_v2.7_final_no_rounding_22-Aug-2025.csv`

If you use a different PRIMAP version, adjust the file name in `scripts/1_sources_preprocessing/process_PRIMAP.R` accordingly.

### Folder layout summary

```
local_path_sources/
├── AEA_eurostat/
│   └── estat_env_ac_ainah_r2_filtered_en.csv
├── AEA_great_britain/
│   └── 05atmoshpericemissionsghg.xlsx
├── EDGAR/
│   ├── IEA_EDGAR_CO2_1970_2024.xlsx
│   ├── EDGAR_CH4_1970_2024.xlsx
│   ├── EDGAR_N2O_1970_2024.xlsx
│   └── EDGAR_AR5g_F-gases_1990_2024.xlsx
├── EU_PEFA/
│   └── estat_env_ac_pefasu_filtered_en.csv
├── FIGARO/
│   └── flatfile_eu-ic-io_ind-by-ind_26ed_2010.csv ... _2024.csv (one per year)
├── OECD_air_transport/
│   └── OECD_air_transport_download_20_07_2026.csv
├── OECD_maritime_transport/
│   └── OECD_maritime_transport_download_20_07_2026.csv
├── global_AEA_estimated_by_eurostat/
│   └── estat_env_ac_{co2,ch4,n2o,hfc,pfc,nf3sf6}fp.tsv  (6 files)
└── PRIMAP/
    └── Guetschow_et_al_2025a-PRIMAP-hist_v2.7_final_no_rounding_22-Aug-2025.csv
```

---

## 4. Step 2: run the program

Open `scripts/main.R` and, if needed, adjust the two global parameters:

```r
GLOBAL_estimation_years <- as.character(seq(2010, 2024))  # years to compute
GLOBAL_last_eurostat_year <- 2023                          # last year taken from Eurostat official AEA
```

Constraints to keep in mind when changing them:

- The estimation years must be covered by **all** your sources (check the EDGAR and FIGARO files in particular: the last FIGARO year available and the last populated EDGAR year set the effective maximum).
- `GLOBAL_last_eurostat_year` should be the last year in Eurostat's available footprint results.

Then run the whole pipeline:

```r
source("scripts/main.R")
```

What the pipeline does, in order:

1. **Sources pre-processing** (`scripts/1_sources_preprocessing/`): one script per source, extracting the relevant information and formatting it consistently. `process_FIGARO.R` is noticeably longer to run than the others, this is expected.
2. **Global AEA estimation** (`scripts/2_global_AEA_estimation/`): the core of the program, estimating global AEAs from year 2010 to T-2 following Eurostat's methodology (CRF/IPCC → NACE allocation, households vs industry split), followed by the extension of Eurostat's own estimates from year T-3 to year T-2, using chainlinking in yoy % changes.
3. **Quality tests** (`scripts/3_tests/quality_tests.R`): checks that everything went right; the tests stop the program if a control fails.
4. **Comparison with Eurostat's own estimates** (`scripts/3_tests/comparison_with_eurostat_own_estimates.R`): for information only, to assess the quality of the replication.
5. **PRIMAP variant** (`scripts/4_primap_variant/`): methodological extension, building alternative global AEAs from the PRIMAP database, plus its own quality tests and comparisons.

Each step cleans the global environment before the next one, so the scripts can also be run one by one in this order during a same session.

Please note that **if the user only wants to recover Eurostat's own global Air Emission Accounts, without launching the full replication exercise**, they only need to launch the script `scripts/2_global_AEA_estimation/process_global_AEA_estimated_by_eurostat.R`
The output will be contained in the file named `global_aea_estimated_by_eurostat.rds` and can be used for another project.

---

## 5. Step 3: understand the outputs

Results are written under `local_path_output`, in two folders created automatically:

- **`A. Formatted sources/`**: intermediate `.rds` files, one per source, in a consistent format. These are useful to re-run downstream steps without re-processing the raw sources.
- **`B. Output/`**: the final global AEA results, plus the test and comparison outputs.

The final AEAs are GHG emissions per country × industry (A64 NACE nomenclature used by FIGARO, including households as a separate category) × gas (CO2, CH4, N2O, HFC\_CO2E, PFC\_CO2E, NF3\_SF6\_CO2E) × year. Combined with the FIGARO input-output tables, they enable environmentally extended input-output analysis (e.g. carbon footprint calculation).

**Expected differences with Eurostat's own estimates** (see the comparison outputs):

- **EU27 countries**: AEAs are taken directly from Eurostat's website; differences come only from vintage differences. The last available year (T-2) is often a Eurostat forecast and may be substantially revised.
- **United Kingdom**: same, with a vintage difference depending on when the ONS dataset was downloaded.
- **Switzerland, Turkey, Norway**: the program does not (yet) put the EDGAR-based estimates back in line with the partial AEAs those countries report to Eurostat; differences are therefore expected and will be amended in a future version.
- **All other countries**: fully estimated from EDGAR; remaining differences come from Eurostat using an internal version of the FIGARO tables (which may differ slightly from the public one) for the CRF → NACE allocation.

---

## 6. Variants and methodological notes

- **PRIMAP variant** (`scripts/4_primap_variant/`): to explore the sensitivity of the results to the source choice, two variants of the global AEAs are built from PRIMAP-CR ("country reported") and PRIMAP-TP ("third party"). PRIMAP data is in the CRF nomenclature on a territorial basis; the variant first expands the level of detail of some CRF categories using the more detailed structure found in EDGAR, then applies the same Eurostat methodology to convert CRF → NACE. This part is for methodological work only.
- **Known fragilities** (lessons from the replication):
  - Services (NACE I to U) receive most of their emissions from only two IPCC categories ("Residential and other sectors" and "Road transportation"), split between households and industries with allocation keys that are not always country-specific. The level and distribution of GHG emissions in services is therefore somewhat fragile.
  - Eurostat's approach uses a fixed distribution key over the whole time-series to allocate emissions from CRF to NACE, which is conservative. Re-estimating the keys each year is possible but would produce more volatile AEAs.

---

## 7. Troubleshooting / FAQ


| Symptom                                              | Likely cause and fix                                                                                                                                                              |
| ---------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `cannot open file 'scripts/local_path_not_shared.R'` | You have not created the file (Section 2).                                                                                                                                        |
| `cannot open file ...` on a source file              | The source is missing, in the wrong sub-folder, or has the wrong name. Check Section 3, including exact file names.                                                               |
| `Error in read_xlsx(...)` on EDGAR files             | Check you downloaded the "Annual totals by sector and country" files of the right release, and that sheet names ("IPCC 2006") match. A newer EDGAR release may change the layout. |
| Tests in `quality_tests.R` stop the program          | The output did not pass a validity control. Read the control number in the error message; most failures trace back to a source in an unexpected format or vintage.                |
| Last year full of zeros / NAs                        | The last estimation year is not populated in one of the sources (see the EDGAR "Fast-Track" caution). Reduce `GLOBAL_estimation_years`.                                           |
| FIGARO file not found for year Y                     | You did not download one file per estimation year, or the edition suffix (`26ed`) does not match your files.                                                                      |
| OECD / ONS download names differ from this manual    | These sites change download names over time; rename the file to the exact name expected by the code.                                                                              |


If you spot an actual bug or an outdated source format, please open an issue on the repository.

---

## 8. Licences and citations

- **EDGAR / IEA**: for non-European countries, EDGAR uses data from IEA Greenhouse Gas Emissions from Energy ([http://www.iea.org/data-and-statistics](http://www.iea.org/data-and-statistics)), as modified by the Joint Research Centre, licensed under **CC BY-NC-ND 4.0**. Users of the EDGAR data for those countries should contact the IEA at [**compliance@iea.org**](mailto:compliance@iea.org) if they wish to use them outside the terms of the licence, in particular for commercial purposes.
- **Methodology**: the core methodology is Eurostat's, described in *"Methodological note on the estimation of GHG emissions for the FIGARO application"* (Eurostat, June 2024). A copy of the paper is included in the `documentation/` folder of the repository for reference.