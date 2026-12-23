<!-- badges: start -->
[![GitHub license](https://img.shields.io/github/license/Naereen/StrapDown.js.svg)](https://github.com/03rcooke/IN-TIME_summary/blob/main/LICENSE)
[![DOI](https://zenodo.org/badge/947877620.svg)](https://doi.org/10.5281/zenodo.15019126)
<!-- badges: end -->

# IN-TIME_summary

This repository contains the R code and additional files underpinning: 'IN-TIME – a global database of insect time series, primarily resolved to the species level'. Cooke et al. (in review) *Scientific Data*

`IN-TIME_summary.R` contains all code to reproduce the summary statistics and figures for the manuscript.

The IN-TIME Open database is available from the EIDC here: https://doi.org/10.5285/fcb8c675-e485-4b8b-9e80-facf7d2b8b03

Here is a structured way to read in the data preserving column types and formats

```
dat_n <- readr::read_csv("IN-TIME_Open_global_insect_timeseries.csv", col_types = cols(
  source_data_type = col_character(),
  source_doi_website = col_character(),
  source_publication_year = col_integer(),
  source_title = col_character(),
  source_full_title = col_character(),
  timeseries_id = col_double(),
  timeseries_name = col_character(),
  location_name = col_character(),
  location_latitude = col_double(),
  location_longitude = col_double(),
  location_coordinate_method = col_character(),
  location_spatial_precision = col_character(),
  location_broad_location = col_character(),
  location_country = col_character(),
  sample_id = col_double(),
  sample_plot_id = col_character(),
  sample_latitude = col_double(),
  sample_longitude = col_double(),
  sample_date_start = col_date(format = "%Y-%m-%d"),
  sample_date_end = col_date(format = "%Y-%m-%d"),
  sample_date_type = col_character(),
  sample_date_reported = col_character(),
  sample_effort_reported = col_character(),
  sample_effort_1 = col_double(),
  sample_effort_unit_1 = col_character(),
  sample_effort_2 = col_double(),
  sample_effort_unit_2 = col_character(),
  sample_realm = col_character(),
  sample_data_purpose = col_character(),
  sample_data_purpose_information = col_character(),
  sample_treatment = col_character(),
  sample_treatment_information = col_character(),
  sample_technique = col_character(),
  sample_completeness = col_character(),
  occurrence_id = col_double(),
  occurrence_count_type = col_character(),
  occurrence_count = col_double(),
  occurrence_sex = col_character(),
  occurrence_lifestage = col_character(),
  occurrence_sensitive_data = col_character(),
  taxon_order = col_character(),
  taxon_family = col_character(),
  taxon_name_preferred = col_character(),
  taxon_authority = col_character(),
  taxon_certainty = col_character(),
  taxon_name_entered = col_character(),
  taxon_name_in_source = col_character(),
  taxonomy_notes = col_character()
))
```

This code has been run using R version 4.4.0 - Copyright (C) 2024 The R Foundation for Statistical Computing.
