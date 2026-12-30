# ssmpower: Power Analysis for the Structural Summary Method
<!-- badges: start -->
[![R-CMD-check](https://github.com/kimberlyjg/ssmpower/workflows/R-CMD-check/badge.svg)](https://github.com/kimberlyjg/ssmpower/actions)
<!-- badges: end -->

> **Amplitude planning notice · December 29, 2026**
>
> Please pause use of the amplitude power and sample size estimates in ssmpower and the Shiny calculator. For a single-sample test of zero amplitude, the current method can overestimate power and underestimate the required sample size. I am also checking the two-group amplitude calculations and recommend setting those estimates aside as a precaution. If you used either calculation to plan a study, please revisit your target sample size and expected power before relying on that plan.

## Overview

**ssmpower** provides power analysis and sample size planning for Structural Summary Method (SSM) analyses of circumplex data. It implements the methods described in:

> Gilbert, K. J. (2026). Powering the circumplex: A practical guide to sample size for the structural summary method. *Assessment*.

## Installation
```r
# Install from GitHub (current version)
devtools::install_github("kimberlyjg/ssmpower")

# Or from CRAN (after acceptance)
# install.packages("ssmpower")
```

## Quick Start
```r
library(ssmpower)

# How many participants do I need?
ssm_sample_size_amplitude(effect = 0.16, power = 0.80)
#> n = 41 for 80% power

# What's my power with N = 100?
ssm_power_amplitude(effect = 0.16, n = 100)
#> Power = 0.95

# Print a quick reference guide
ssm_sample_size_guide()

# Launch the interactive web app
run_app()
```

## Interactive Web App

Don't want to install R? Use the **free online calculator**:

🌐 **https://kjgilbert01.shinyapps.io/shiny/**

## Effect Size Benchmarks

Based on Zimmermann & Wright (2017):

| Parameter | Small | Medium | Large |
|-----------|-------|--------|-------|
| Amplitude | 0.10  | 0.16   | 0.23  |
| Elevation | 0.02  | 0.11   | 0.27  |

## Sample Sizes for 80% Power

| Design | Parameter | Small | Medium | Large |
|--------|-----------|-------|--------|-------|
| Single sample | Amplitude | 104 | 41 | 20 |
| Single sample | Elevation | 7064 | 234 | 39 |
| Two groups (per group) | Amplitude | 264 | 104 | 50 |

## Displacement Power Analysis

Displacement precision depends critically on amplitude:

$$SE(\delta) = \frac{31°}{a \times \sqrt{n}}$$

When amplitude is low (< 0.15), displacement becomes unreliable regardless of sample size.
```r
# Sample size for 30° displacement difference
ssm_sample_size_displacement(delta_diff = 30, amplitude = 0.25)
#> n = 54 per group

# Unequal groups (75/25 clinical vs community split)
ssm_sample_size_displacement_diff(delta_diff = 30, amplitude = 0.25, ratio = 3)

# Precision reference table
ssm_displacement_precision_table()
```

### Sample Sizes for Displacement (80% Power, Per Group, Equal Groups)

| Amplitude | Δδ = 20° | Δδ = 22.5° | Δδ = 30° | Δδ = 45° |
|-----------|----------|------------|----------|----------|
| 0.15      | 1677     | 1325       | 745      | 332      |
| 0.20      | 943      | 745        | 419      | 187      |
| 0.25      | 604      | 477        | 269      | 120      |
| 0.30      | 419      | 332        | 187      | 84       |
| 0.40      | 236      | 187        | 105      | 47       |
| 0.50      | 151      | 120        | 68       | 30       |

## Main Functions

### Amplitude & Elevation

| Function | Purpose |
|----------|---------|
| `ssm_power_amplitude()` | Power for amplitude tests |
| `ssm_power_elevation()` | Power for elevation tests |
| `ssm_sample_size_amplitude()` | Sample size for amplitude tests |
| `ssm_sample_size_elevation()` | Sample size for elevation tests |
| `ssm_power_amplitude_diff()` | Power for two-group amplitude comparisons |
| `ssm_power_elevation_diff()` | Power for two-group elevation comparisons |
| `ssm_sample_size_amplitude_diff()` | Sample size for two-group amplitude |
| `ssm_sample_size_elevation_diff()` | Sample size for two-group elevation |

### Displacement

| Function | Purpose |
|----------|---------|
| `ssm_power_displacement()` | Power for displacement comparisons (equal groups) |
| `ssm_power_displacement_diff()` | Power for displacement comparisons (unequal groups) |
| `ssm_sample_size_displacement()` | Sample size for displacement (equal groups) |
| `ssm_sample_size_displacement_diff()` | Sample size for displacement (unequal groups) |
| `ssm_displacement_precision_table()` | SE reference by amplitude × n |

### Utilities

| Function | Purpose |
|----------|---------|
| `ssm_analyze()` | Full SSM analysis with bootstrap CIs |
| `ssm_parameters()` | Calculate SSM parameters from octant scores |
| `ssm_sample_size_guide()` | Quick reference table |
| `ssm_effect_label()` | Interpret effect size magnitude |
| `ssm_power_table()` | Generate power tables |
| `run_app()` | Launch interactive Shiny calculator |

## Citation

If you use this package, please cite:
```
Gilbert, K. J. (2026). Powering the circumplex: A practical guide to sample
size for the structural summary method. Assessment.

Gilbert, K. J. (2026). ssmpower: Power Analysis for the Structural Summary
Method. R package version 1.2.0. https://github.com/kimberlyjg/ssmpower
```

## References

- Zimmermann, J., & Wright, A. G. C. (2017). Beyond description in interpersonal construct validation. *Assessment, 24*, 3-23.
- Wright, A. G. C., Pincus, A. L., Conroy, D. E., & Hilsenroth, M. J. (2009). Integrating methods to optimize circumplex description. *Assessment, 16*, 212-224.

## License

MIT
