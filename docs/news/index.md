# Changelog

## ssmpower 1.2.0.9001 (2026-12-30)

* Amplitude power and sample size planning is temporarily paused for both single-sample and two-group designs. The single-sample test can overestimate power and underestimate the required sample size. Two-group estimates are under review. Please revisit any plans based on earlier estimates.
* The four amplitude planning functions now stop with an explanation. For elevation tables, specify `type = "elevation"`. The sample size guide now covers elevation only.
* The displacement example for a 30-degree difference at amplitude 0.25 now matches the function output of 269 per group. Three other table entries now match the rounded-up sample sizes from the existing function. The displacement calculation is unchanged.
* Updated the bundled Shiny source and marked affected tutorials under review.

## ssmpower 1.2.0

* Updated package documentation to list all displacement functions
* Updated introduction vignette with displacement examples and correct install URL
* Added displacement vignette with comprehensive worked examples
* Added unequal group displacement functions to documentation

## ssmpower 1.1.0

* Added displacement power analysis functions (Study 2)
* `ssm_power_displacement()` and `ssm_sample_size_displacement()` for equal groups
* `ssm_power_displacement_diff()` and `ssm_sample_size_displacement_diff()` for unequal groups
* `ssm_displacement_precision_table()` for SE reference
* Added displacement and two-group vignettes
* Added worked-example vignette with template reporting text

## ssmpower 1.0.0

* Initial CRAN release
* Power calculation functions for amplitude and elevation
* Sample size planning functions
* Support for single-sample and two-group designs
* Interactive Shiny app via `run_app()`
* Vignettes for introduction, power curves, and simulation validation
