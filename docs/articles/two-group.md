# Two-Group Comparisons

> **December 30, 2026.** Amplitude power and sample size planning is temporarily paused for both single-sample and two-group designs. The single-sample test can overestimate power and underestimate the required sample size. Two-group estimates are under review. Please revisit any plans based on earlier estimates.

## Comparing two groups on elevation

Here 0.11 is the expected difference in elevation between groups. The first calculation assumes equal groups. The second assumes twice as many participants in group 2.

```r
library(ssmpower)
ssm_sample_size_elevation_diff(effect = 0.11, power = 0.80)
ssm_sample_size_elevation_diff(effect = 0.11, power = 0.80, ratio = 2)
ssm_power_elevation_diff(effect = 0.11, n1 = 250, n2 = 500)
```

The [original tutorial](https://github.com/kimberlyjg/ssmpower/blob/41fd3a530a0e45ac70f2c2786bb48614629c6016/vignettes/two-group.Rmd) remains available for historical reference only.
