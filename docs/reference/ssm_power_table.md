# Generate Power Table

> Elevation projections assume k = 0.60 by default. Precision depends on correlations among octants. Check this assumption for your measure and population before using these estimates.

Creates an elevation power table. The former amplitude default stops with an error.

## Usage

```r
ssm_power_table(
  effects = c(0.1, 0.15, 0.2, 0.25),
  ns = c(50, 100, 150, 200, 300),
  type = c("amplitude", "elevation"),
  alpha = 0.05
)
```

## Arguments

- `effects` Vector of effect sizes
- `ns` Vector of sample sizes
- `type` Specify "elevation". Amplitude planning is temporarily paused.
- `alpha` Significance level (default: 0.05)

## Value

A data frame of class `ssm_power_table` with power values

## Examples

```r
ssm_power_table(effects = c(0.10, 0.15, 0.20),
                ns = c(50, 100, 150, 200),
                type = "elevation")
```
