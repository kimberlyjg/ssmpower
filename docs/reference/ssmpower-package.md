# ssmpower: Power Analysis for the Structural Summary Method

> Amplitude power, sample size and confidence intervals are paused. The package also withholds displacement intervals while circular coverage is reviewed. Descriptive estimates remain available. Elevation projections assume k = 0.60 by default. Precision depends on correlations among octants. Check this assumption for your measure and population before using these estimates.




The ssmpower package provides tools for power analysis and sample size
planning for Structural Summary Method (SSM) analyses of circumplex
data.

## Main Functions

**Power Calculation:**

- [`ssm_power_amplitude()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_power_amplitude.md):
  Temporarily paused

- [`ssm_power_elevation()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_power_elevation.md):
  Power for single-sample elevation test

- [`ssm_power_amplitude_diff()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_power_amplitude_diff.md):
  Temporarily paused

- [`ssm_power_elevation_diff()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_power_elevation_diff.md):
  Power for two-group elevation comparison

**Sample Size Planning:**

- [`ssm_sample_size_amplitude()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_sample_size_amplitude.md):
  Temporarily paused

- [`ssm_sample_size_elevation()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_sample_size_elevation.md):
  Required n for elevation test

- [`ssm_sample_size_amplitude_diff()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_sample_size_amplitude_diff.md):
  Temporarily paused

- [`ssm_sample_size_elevation_diff()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_sample_size_elevation_diff.md):
  Required n per group for elevation comparison

- [`ssm_sample_size_guide()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_sample_size_guide.md):
  Quick reference table

**Analysis:**

- [`ssm_parameters()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_parameters.md):
  Calculate SSM parameters from octant scores

- [`ssm_analyze()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_analyze.md):
  Descriptive estimates and elevation interval

**Utilities:**

- [`ssm_ci_amplitude()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_ci_amplitude.md),
  [`ssm_ci_elevation()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_ci_elevation.md):
  Confidence intervals

- [`ssm_effect_label()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_effect_label.md):
  Interpret effect sizes

- [`ssm_power_table()`](https://kimberlyjg.github.io/ssmpower/reference/ssm_power_table.md):
  Generate power tables

## Scaling Constants

The package uses empirically-derived scaling constants for standard
errors:

- Amplitude: legacy k = 0.41 (paused)

- Elevation: k = 0.60

These were derived from bootstrap simulations with N = 1,099
participants.

## Effect Size Benchmarks

From Zimmermann & Wright (2017), based on 433 published SSM analyses:

**Amplitude:**

- Small (25th percentile): 0.10

- Medium (50th percentile): 0.16

- Large (75th percentile): 0.23

**Elevation:**

- Small (25th percentile): 0.02

- Medium (50th percentile): 0.11

- Large (75th percentile): 0.27

## References

Zimmermann, J., & Wright, A. G. C. (2017). Beyond description in
interpersonal construct validation: Methodological advances in the
circumplex Structural Summary Approach. *Assessment, 24*, 3-23.
[doi:10.1177/1073191116656441](https://doi.org/10.1177/1073191116656441)

Gurtman, M. B. (1992). Construct validity of interpersonal personality
measures: The interpersonal circumplex as a nomological net. *Journal of
Personality and Social Psychology, 63*, 105-118.
[doi:10.1037/0022-3514.63.1.105](https://doi.org/10.1037/0022-3514.63.1.105)

Cohen, J. (1988). *Statistical power analysis for the behavioral
sciences* (2nd ed.). Lawrence Erlbaum Associates.

## See also

Useful links:

- <https://github.com/kimberlyjg/ssmpower>

- Report bugs at <https://github.com/kimberlyjg/ssmpower/issues>

## Author

**Maintainer**: Kimberly J. Gilbert <kjg6@fordham.edu>
([ORCID](https://orcid.org/0009-0004-0373-6192))

[Published article](https://doi.org/10.1177/10731911261444969)
