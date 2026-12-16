

<!-- README.md is generated from README.qmd. Please edit that file -->

# BIOSTAT 625 Final Project: A Spatial Analysis of Drug-Related Overdose Deaths in the U.S. Midwest

<!-- badges: start -->

<!-- badges: end -->

This is the repository for my BIOSTAT 625 Final Project. This project
explores spatial clustering of drug-related overdose deaths in the U.S.
Midwest region between 2015-2019 and 2020-2024.

## Getting Started

### 1. Data

This project uses data from [CDC WONDER](https://wonder.cdc.gov/).
Overdose-related death counts were queried using the following ICD-10
codes: X40–X45 (Accidental Drug-Related Death), X60–X65 (Drug-Related
Suicide), X85 (Drug-Related Homicide), and Y10–Y15 (Drug-Related Death
with Unknown Intent). Data for 2015-2019 was accessed from the 1999-2020
Underlying Cause of Death dataset, and data for the 2020-2024 was
accessed from the 2018-2024 Underlying Cause of Death. Death counts were
grouped by state and county and filtered to Census Region 2 (Midwest).

Query your data from CDC WONDER and save the exports as .xlsx files with
the following names:

- `overdose_deaths_by_county_midwest_2015-2019.xlsx`
- `overdose_deaths_by_county_midwest_2020-2024.xlsx`

### 2. Setting up your `auth.yaml` file

This project uses YAML files to manage unique file paths and census API
keys across users. To set up your `auth.yaml` file:

1.  Create a file called `auth.yaml` in your local repository’s home
    directory.

2.  Open the file and paste the following text:

``` yaml
# Path to CDC WONDER data
data_path: "path_to_cdc_wonder_data"

# Census API key
api: "your_census_api_key"
```

Update `data_path` with your specific file path where the data CDC
WONDER are saved. Update `api` with your individual census API key. You
can request a census API key from the [U.S. Census
Bureau](https://api.census.gov/data/key_signup.html).

3.  Save the `auth.yaml` file after editing.

### 3. File Inventory

Below is a table of the files that compose this project with brief
descriptions.

| File | Description |
|:---|:---|
| `R/final_analysis.R` | The main analysis script for this project |
| `R/helper_functions.R` | Helper functions used in the analysis script |
| `R/cdc_wonder_eda.R`. | An initial exploratory data analysis script |
| `R/cdc_wonder_midwest_eda.R` | An initial exploratory data analysis script |
| `final_report.Rmd` | The source file for my final project report |
| `references.bib` | References for the final report |
| `supplemental_appendix.Rmd` | Supplemental tables and figures |
| `styles.css` | Custom CSS styles for the final report |
| `figs/` | Directory of figures for the final report |
| `app/app.R` | A Shiny app that explores the analysis results |
