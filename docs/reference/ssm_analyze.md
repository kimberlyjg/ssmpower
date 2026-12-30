# SSM Estimates and Elevation Bootstrap Interval

> Amplitude power, sample size and confidence intervals are paused. The package also withholds displacement intervals while circular coverage is reviewed. Descriptive estimates remain available. Elevation projections assume k = 0.60 by default. Precision depends on correlations among octants. Check this assumption for your measure and population before using these estimates.

Returns descriptive estimates and a bootstrap interval for elevation. Recode documented missing values to NA first. Set a seed before calling for reproducibility.

## Usage

``` r
ssm_analyze(
  external_var,
  octant_scores,
  angles = seq(0, 315, by = 45),
  n_boot = 2000,
  conf_level = 0.95
)
```

## Arguments

- external_var:

  Numeric vector of external variable scores

- octant_scores:

  Matrix or data frame with 8 columns (octant scores)

- angles:

  Vector of octant angles in degrees (default: 0, 45, ..., 315)

- n_boot:

  Number of bootstrap resamples (default: 2000)

- conf_level:

  Confidence level for CIs (default: 0.95)

## Value

An object of class `ssm_analysis` containing:

- elevation:

  Elevation point estimate

- amplitude:

  Amplitude point estimate

- displacement:

  Displacement in degrees

- ci_elevation:

  Bootstrap CI for elevation

- ci_amplitude:

  Two NA bounds pending validation

- ci_displacement:

  Two NA bounds pending circular interval validation

- effect_label_amplitude:

  Effect size category for amplitude

- effect_label_elevation:

  Effect size category for elevation

- n:

  Sample size (complete cases)

- correlations:

  Octant correlations

## Details

Missing data are handled by complete-case analysis. A message is printed
if cases are removed, and a warning is issued if the resulting sample
size is below 30.

## Examples

``` r
# Simulate example data
set.seed(42)
n <- 200
external <- rnorm(n)
octants <- matrix(rnorm(n * 8), ncol = 8)
octants[, 1] <- octants[, 1] + 0.3 * external
octants[, 2] <- octants[, 2] + 0.2 * external

result <- ssm_analyze(external, octants, n_boot = 500)
print(result)
```
