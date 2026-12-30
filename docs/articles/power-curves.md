# Creating Power Curves and Visualizations

> **December 30, 2026.** Amplitude power and sample size planning is temporarily paused for both single-sample and two-group designs. The single-sample test can overestimate power and underestimate the required sample size. Two-group estimates are under review. Please revisit any plans based on earlier estimates.

## Power to detect an elevation of 0.11

The curve shows how power changes as the sample grows, assuming a two-sided test with alpha set to .05.

```r
library(ssmpower)
sizes <- seq(50, 500, by = 10)
powers <- vapply(sizes, function(n) ssm_power_elevation(0.11, n)$power, numeric(1))
plot(sizes, powers, type = "l", xlab = "Sample size", ylab = "Power", ylim = c(0, 1))
abline(h = 0.80, lty = 2)
```

The [original tutorial](https://github.com/kimberlyjg/ssmpower/blob/41fd3a530a0e45ac70f2c2786bb48614629c6016/vignettes/power-curves.Rmd) remains available for historical reference only.
