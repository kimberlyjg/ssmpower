# ssmpower: Power Analysis for the Structural Summary Method

> **Review notice, December 30, 2026.** Amplitude power, sample size and confidence intervals are paused. The package also withholds displacement intervals while circular coverage is reviewed. Descriptive estimates remain available. Elevation projections assume k = 0.60 by default. Precision depends on correlations among octants. Check this assumption for your measure and population before using these estimates.
>
> The original single-sample amplitude method can overestimate power and underestimate sample size. Two-group estimates are under review. Revisit any study plans that used either method. Older installations can still return these estimates. Elevation describes a different feature of the profile.

## Overview

**ssmpower** provides power analysis and sample size planning for Structural Summary Method (SSM) analyses of circumplex data. It implements the methods described in:

> Gilbert, K. J. (2026). Powering the circumplex: A practical guide to sample size for the structural summary method. *Assessment*. https://doi.org/10.1177/10731911261444969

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

# Single-sample elevation planning
ssm_sample_size_elevation(effect = 0.11, power = 0.80)
ssm_power_elevation(effect = 0.11, n = 100)

# Elevation only. Omitting type previously requested amplitude.
ssm_power_table(type = "elevation")
ssm_sample_size_guide()

# Launch the interactive web app
run_app()
```

## Interactive Web App

The hosted calculator may differ from this GitHub version. Check the test direction and assumptions before use.

🌐 **https://kjgilbert01.shinyapps.io/shiny/**

## Effect Size Benchmarks

Amplitude benchmarks are descriptive only. Two-group effects refer to differences between groups.

Based on Zimmermann & Wright (2017):

| Parameter | Small | Medium | Large |
|-----------|-------|--------|-------|
| Amplitude | 0.10  | 0.16   | 0.23  |
| Elevation | 0.02  | 0.11   | 0.27  |

## Displacement Power Analysis

Use the shortest angular difference (up to 180 degrees). Displacement precision depends critically on amplitude:

$$SE(\delta) = \frac{31°}{a \times \sqrt{n}}$$

Low amplitude increases uncertainty in the angle. At zero amplitude the angle is undefined.
```r
# Sample size for 30° displacement difference
ssm_sample_size_displacement(delta_diff = 30, amplitude = 0.25)
#> n = 269 per group (80% power, alpha = .05, equal groups)

# Unequal groups (75/25 clinical vs community split)
ssm_sample_size_displacement_diff(delta_diff = 30, amplitude = 0.25, ratio = 3)

# Precision reference table
ssm_displacement_precision_table()
```

### Sample Sizes for Displacement (80% Power, Per Group, Equal Groups)

| Amplitude | Δδ = 20° | Δδ = 22.5° | Δδ = 30° | Δδ = 45° |
|-----------|----------|------------|----------|----------|
| 0.15      | 1677     | 1325       | 745      | 332      |
| 0.20      | 943      | 745        | 420      | 187      |
| 0.25      | 604      | 477        | 269      | 120      |
| 0.30      | 420      | 332        | 187      | 83       |
| 0.40      | 236      | 187        | 105      | 47       |
| 0.50      | 151      | 120        | 68       | 30       |

## Main Functions

### Amplitude & Elevation

| Function | Purpose |
|----------|---------|
| `ssm_power_amplitude()` | Paused |
| `ssm_power_elevation()` | Power for elevation tests |
| `ssm_sample_size_amplitude()` | Paused |
| `ssm_sample_size_elevation()` | Sample size for elevation tests |
| `ssm_power_amplitude_diff()` | Paused |
| `ssm_power_elevation_diff()` | Power for two-group elevation comparisons |
| `ssm_sample_size_amplitude_diff()` | Paused |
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
| `ssm_analyze()` | Descriptive estimates and elevation interval |
| `ssm_parameters()` | Calculate SSM parameters from octant scores |
| `ssm_sample_size_guide()` | Elevation reference table |
| `ssm_effect_label()` | Interpret effect size magnitude |
| `ssm_power_table()` | Elevation tables only (specify type = "elevation") |
| `run_app()` | Launch local elevation calculator |

## Historical analyses

The five scripts in `inst/` preserve the original work. Some call paused functions and will stop. The scaling-constant demonstration uses simulated data. See [NEWS](https://github.com/kimberlyjg/ssmpower/blob/main/NEWS.md) for changes and limitations.

## Citation

If you use this package, please cite:
```
Gilbert, K. J. (2026). Powering the circumplex: A practical guide to sample
size for the structural summary method. Assessment. https://doi.org/10.1177/10731911261444969

Gilbert, K. J. (2026). ssmpower: Power Analysis for the Structural Summary
Method. R package version 1.2.0.9002. https://github.com/kimberlyjg/ssmpower
```

## References

- Zimmermann, J., & Wright, A. G. C. (2017). Beyond description in interpersonal construct validation. *Assessment, 24*, 3-23.
- Wright, A. G. C., Pincus, A. L., Conroy, D. E., & Hilsenroth, M. J. (2009). Integrating methods to optimize circumplex description. *Assessment, 16*, 212-224.

## License

MIT
