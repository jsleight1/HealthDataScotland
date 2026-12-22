# HealthDataScotland 2.2.8

* Remove container use in `test-coverage.yml` to favour dependency install.

# HealthDataScotland 2.2.7

* Fix `test-coverage.yml`.

# HealthDataScotland 2.2.6

* Fix document stage R version in `deploy.yml`.

# HealthDataScotland 2.2.5

* Combine `dockerise.yml`, `pkgdown.yml` and add new `tag` stage into `deploy.yml` github CI workflow.
* Automate deployment of new Azure Container App revision via GitHub CI `deploy.yml`.

# HealthDataScotland 2.2.4

* Refactor `hospital` object UI to present list of specialty line plots rather than combined plot to prevent CSS branding mismatches.

# HealthDataScotland 2.2.3

* Simplify `About` section to single page.

# HealthDataScotland 2.2.2

* Update package disclaimer.

# HealthDataScotland 2.2.1

* Ensure consistent GP practice age columns across legacy data sets during processing.

# HealthDataScotland 2.2.0

* Refactor `hospital` object UI to use have data type and specialty select inputs.
* Refactor `hospital` object summary to have statistics per specialty and data type.
* Remove dark mode.

# HealthDataScotland 2.1.1

* Update package disclaimer.

# HealthDataScotland 2.1.0

* Add `$summary` and associated helper functions for summarising `gp`, `hospital`, `gp_grp` and `hospital_grp` objects in table format.

# HealthDataScotland 2.0.0

* Refactor UI of shiny application to use `bslib` dashboard structure.
* Refactor UI to contain home, map, summary and notes pages.
* Refactor UI to use `brand.yml`.
* Convert `plotly` outputs to `echarts4r` outputs across all objects.
* Refactor `hospital_grp` and `gp_grp` objects to summarise health statistics at the national and health board level.
* Refactor data structure of `health_unit` object to contain separate metadata and data `data.frame` objects.
* Create `map` R6 class for creating interactive map.
* Use `Azure` blob external data store to house processed data set.
* Remove map pin box selection functionality.
* Add `example_` gp/gp_grp and hospital/hospital_grp object functions.

# HealthDataScotland 1.1.1

* Build docker image associated with HealthDataScotland shiny application.

# HealthDataScotland 1.1.0

* Add annual and daily hospital bed statistics using 'specialty_line' plot option for `hospital` and `hospital_grp` objects.

# HealthDataScotland 1.0.0

* First release of `HealthDataScotland`. This package generates a shiny application for the processing and presentation of GP and Hospital data across Scotland. Data is currently processed locally and saved to an RDS file. The R package and RDS
file are then hosted on [shinyio](https://jack-sleight.shinyapps.io/healthdatascotland/) using rsconnect.
