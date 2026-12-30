# Launch the SSM Power Analysis Shiny App

> Amplitude power, sample size and confidence intervals are paused. The package also withholds displacement intervals while circular coverage is reviewed. Descriptive estimates remain available. Elevation projections assume k = 0.60 by default. Precision depends on correlations among octants. Check this assumption for your measure and population before using these estimates.

Launches the local elevation calculator only. The hosted app may differ.

## Usage

``` r
run_app(launch.browser = TRUE)
```

## Arguments

- launch.browser:

  Logical; should the app open in a browser? Default is TRUE.

## Value

This function does not return a value; it launches a Shiny app.

## Details

The Shiny app includes:

- Power Calculator: Calculate power with real-time visualization

- Sample Size Calculator: Determine required N with preset effect sizes

- Power Tables: Generate customizable power tables with heatmaps

- Quick Reference: Summary of benchmarks, formulas, and references

## Examples

``` r
if (FALSE) { # \dontrun{
# Launch the app
run_app()
} # }
```
