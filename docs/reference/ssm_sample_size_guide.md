# Print Sample Size Quick Reference Guide

> Elevation projections assume k = 0.60 by default. Precision depends on correlations among octants. Check this assumption for your measure and population before using these estimates.

Displays single-sample and equal-group elevation requirements. Amplitude planning is paused.

## Usage

```r
ssm_sample_size_guide(power = 0.8)
```

## Arguments

- `power` Target power level (default: 0.80)

## Value

Invisibly returns the single-sample elevation values.

## Examples

```r
ssm_sample_size_guide()
ssm_sample_size_guide(power = 0.90)
```
