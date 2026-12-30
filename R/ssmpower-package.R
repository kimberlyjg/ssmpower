#' ssmpower: Power Analysis for the Structural Summary Method
#'
#' The ssmpower package provides tools for power analysis and sample size
#' planning for Structural Summary Method (SSM) analyses of circumplex data.
#'
#' @section Main Functions:
#'
#' **Power Calculation:**
#' - [ssm_power_amplitude()]: Temporarily paused
#' - [ssm_power_elevation()]: Power for single-sample elevation test
#' - [ssm_power_amplitude_diff()]: Temporarily paused
#' - [ssm_power_elevation_diff()]: Power for two-group elevation comparison
#' - [ssm_power_displacement()]: Power for two-group displacement comparison
#' - [ssm_power_displacement_diff()]: Power for displacement comparison (unequal groups)
#'
#' **Sample Size Planning:**
#' - [ssm_sample_size_amplitude()]: Temporarily paused
#' - [ssm_sample_size_elevation()]: Required n for elevation test
#' - [ssm_sample_size_amplitude_diff()]: Temporarily paused
#' - [ssm_sample_size_elevation_diff()]: Required n per group for elevation comparison
#' - [ssm_sample_size_displacement()]: Required n per group for displacement comparison
#' - [ssm_sample_size_displacement_diff()]: Required n for displacement (unequal groups)
#' - [ssm_sample_size_guide()]: Quick reference table
#' - [ssm_displacement_precision_table()]: Displacement SE reference table
#'
#' **Analysis:**
#' - [ssm_parameters()]: Calculate SSM parameters from octant scores
#' - [ssm_analyze()]: Descriptive estimates and elevation interval
#'
#' **Utilities:**
#' - [ssm_ci_amplitude()], [ssm_ci_elevation()]: Elevation intervals only. Amplitude intervals paused
#' - [ssm_effect_label()]: Interpret effect sizes
#' - [ssm_power_table()]: Generate elevation power tables
#'
#' @section Scaling Constants:
#' The package uses empirically-derived scaling constants for standard errors:
#' - Amplitude: legacy k = 0.41 (paused)
#' - Elevation: assumed k = 0.60 (check octant correlations)
#' - Displacement: k_delta = 31 degrees
#'
#' These were derived from bootstrap simulations with N = 1,099 participants
#' (amplitude and elevation) and validated across 9 independent analyses
#' totaling N = 2,106 (displacement).
#'
#' @section Effect Size Benchmarks:
#' From Zimmermann & Wright (2017), based on 433 published SSM analyses:
#'
#' **Amplitude:**
#' - Small (25th percentile): 0.10
#' - Medium (50th percentile): 0.16
#' - Large (75th percentile): 0.23
#'
#' **Elevation:**
#' - Small (25th percentile): 0.02
#' - Medium (50th percentile): 0.11
#' - Large (75th percentile): 0.27
#'
#' @section Displacement Power Analysis:
#' Displacement precision depends inversely on amplitude:
#' \deqn{SE(\delta) = k_\delta / (a \times \sqrt{n})}
#'
#' Low amplitude reduces precision. At zero amplitude the angle is undefined. See \code{vignette("displacement")}
#' for details and worked examples.
#'
#' @references
#' Gilbert, K. J. (2026). Powering the circumplex: A practical guide to
#' sample size for the structural summary method. \emph{Assessment}. \doi{10.1177/10731911261444969}
#'
#' Zimmermann, J., & Wright, A. G. C. (2017). Beyond description in
#' interpersonal construct validation: Methodological advances in the
#' circumplex Structural Summary Approach. *Assessment, 24*, 3-23.
#' \doi{10.1177/1073191116656441}
#'
#' Gurtman, M. B. (1992). Construct validity of interpersonal personality
#' measures: The interpersonal circumplex as a nomological net.
#' *Journal of Personality and Social Psychology, 63*, 105-118.
#' \doi{10.1037/0022-3514.63.1.105}
#'
#' Cohen, J. (1988). *Statistical power analysis for the behavioral sciences*
#' (2nd ed.). Lawrence Erlbaum Associates.
#'
#' @docType package
#' @name ssmpower-package
#' @aliases ssmpower
"_PACKAGE"
