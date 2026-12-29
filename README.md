# Youth employment in Italian regions, 2018–2025

R analysis of the labour status of young people aged 15–34, based on ISTAT
Labour Force Survey microdata. The case study compares **Basilicata**, a region
in southern Italy, with the national average.

## Questions

- How many young people are employed, unemployed, inactive in education or
  training, or inactive and not in education or training?
- How long does unemployment last?
- Which sectors do young people work in, and which sectors have the youngest
  workforce?

## Contents

| File | Purpose |
|---|---|
| `R/functions.R` | Region settings; finds and reads the quarterly files |
| `R/01_load_data_2025.R` | Combines the four quarters of 2025 |
| `R/02_youth_labour_status_2018_2025.R` | Annual series of the four labour statuses |
| `R/03_unemployment_duration_2025.R` | Unemployment duration, 2025 |
| `R/04_employment_by_sector_2025.R` | Employment by sector, 2025 |
| `data/DATA_SOURCES.txt` | Where to download the data, variables used |
| `output/` | Annual series 2018–2025 and data checks (CSV); scripts `03` and `04` add their results here |

## Method

- Estimates are weighted with ISTAT sampling weights.
- Variables are harmonised across the 2021 change in the survey files.
- The scale of the weights is checked in every quarter, and the first quarter
  of 2021 is corrected.

## Usage

Requires R and the `data.table` package. The microdata are not included: see
[data/DATA_SOURCES.txt](data/DATA_SOURCES.txt). From the project root folder:

```r
source("R/02_youth_labour_status_2018_2025.R")
source("R/03_unemployment_duration_2025.R")
source("R/04_employment_by_sector_2025.R")
```

The code is set up for Basilicata. To analyse another region, see
[README_other_regions.md](README_other_regions.md).

## Limitations

- Survey definitions change in 2021: compare 2018–2020 with later years with
  caution.
- Some regional estimates rely on few cases, and sampling errors are not
  computed.

## Source

Own elaboration on ISTAT data, Labour Force Survey.
