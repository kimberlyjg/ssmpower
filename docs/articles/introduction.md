# Introduction to ssmpower

> **December 30, 2026.** Amplitude power and sample size planning is temporarily paused for both single-sample and two-group designs. The single-sample test can overestimate power and underestimate the required sample size. Two-group estimates are under review. Please revisit any plans based on earlier estimates.

## Planning for elevation

Elevation describes the overall level of the profile. Use these functions only if elevation is the quantity you want to test.

```r
library(ssmpower)
ssm_sample_size_elevation(effect = 0.11, power = 0.80)
ssm_power_elevation(effect = 0.11, n = 100)
ssm_power_table(type = "elevation")
ssm_sample_size_guide()
```

## Displacement

See `vignette("displacement", package = "ssmpower")` for angular comparisons. The expected amplitude is an input to a displacement analysis.

The [original tutorial](https://github.com/kimberlyjg/ssmpower/blob/41fd3a530a0e45ac70f2c2786bb48614629c6016/vignettes/introduction.Rmd) remains available for historical reference only.
