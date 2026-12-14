# Analytical data

This folder contains the analytical CSV data used in the analyses and reports
on cervical cancer and pancreatic cancer provided in the vignettes of this
package. The data are distributed as compressed ZIP archives, each containing
the corresponding CSV files:

- `cervical_cancer.zip` - data from patients with ICD-10 code C53;
- `pancreatic_cancer.zip` - data from patients with ICD-10 code C25.

The files were generated from public records of the Brazilian Unified Health
System (SUS), made available by DATASUS:

- **SIA-SUS**: APAC records from the AQ and AR databases;
- **SIH-SUS**: hospital admission authorizations from the RD database.

The raw data extraction period covers 2008 to 2023. For the analyses included
in the vignettes, the analysis period covers 2008 to 2022.

The files in this folder are intended for the reproducibility of the analyses.
They are not part of the package installation and are not exported as R data
objects. The `analytical_data` folder is excluded from the package through the
`.Rbuildignore` file.

## Available files

| ZIP archive               | CSV file (inside the archive)               | Source                |   Rows | Columns |
| ------------------------- | ------------------------------------------- | --------------------- | -----: | ------: |
| `cervical_cancer.zip`   | `Base_APAC_cervical_2008_2022_final.csv`  | Outpatient APAC, C53  | 168420 |      34 |
| `cervical_cancer.zip`   | `Data_SIH_cervix_2008_2022_withcep.csv`   | Hospital SIH-SUS, C53 | 161287 |      19 |
| `pancreatic_cancer.zip` | `Base_APAC_pancreas_2008_2022_final.csv`  | Outpatient APAC, C25  |  31380 |      34 |
| `pancreatic_cancer.zip` | `Data_SIH_cervical_2008_2022_withcep.csv` | Hospital SIH-SUS, C25 |  32794 |      19 |

Note: the name `Data_SIH_cervical_2008_2022_withcep.csv` in the
`pancreatic_cancer.zip` archive preserves the name of the existing file in the
repository.

## Processing workflow

The vignette examples perform the download and transformation of the data in
three main steps:

1. `download_datasus()` downloads and filters the `.dbc` files from DATASUS;
2. `merge_datasus()` consolidates the CSV files by Federative Unit (state);
3. the processing steps described in the vignettes filter the period,
   standardize identifiers, and perform the cleaning required for each analysis.

See the following examples to reproduce the APAC and SIH-SUS data:

- `vignettes/cervical_cancer_apac_example.Rmd`;
- `vignettes/cervical_cancer_aih_example.Rmd`;
- `vignettes/pancreatic_cancer_apac_example.Rmd`;
- `vignettes/pancreatic_cancer_aih_example.Rmd`.

The names and values used in the datasets follow the structure of the original
DATASUS data. Patient-related fields may contain pseudonymized or derived
identifiers and should not be interpreted as direct identification.

## How to load the files

First, extract the ZIP archives:

```r
unzip("analytical_data/cervical_cancer.zip", exdir = "analytical_data")
unzip("analytical_data/pancreatic_cancer.zip", exdir = "analytical_data")
```

The CSV files use `;` as the separator. In R, use `read.csv2()`:

```r
cervical_apac <- read.csv2(
  "analytical_data/cervical_cancer/Base_APAC_cervical_2008_2022_final.csv",
  stringsAsFactors = FALSE
)

cervical_sih <- read.csv2(
  "analytical_data/cervical_cancer/Data_SIH_cervix_2008_2022_withcep.csv",
  stringsAsFactors = FALSE
)

pancreatic_apac <- read.csv2(
  "analytical_data/pancreatic_cancer/Base_APAC_pancreas_2008_2022_final.csv",
  stringsAsFactors = FALSE
)

pancreatic_sih <- read.csv2(
  "analytical_data/pancreatic_cancer/Data_SIH_cervical_2008_2022_withcep.csv",
  stringsAsFactors = FALSE
)
```
