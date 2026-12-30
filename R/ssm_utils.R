.pause_amplitude_planning <- function() {
  stop("Amplitude power and sample size calculations are temporarily paused. ",
       "Please revisit earlier estimates. For elevation tables only, ",
       "specify type = 'elevation'.", call. = FALSE)
}

#' Amplitude Confidence Interval (paused)
#'
#' Normal approximation intervals are under review, especially near zero.
#' @param amplitude Amplitude estimate (unused).
#' @param n Sample size (unused).
#' @param conf_level Confidence level (unused).
#' @param k Scaling constant (unused).
#' @return Stops with an error.
#' @export
ssm_ci_amplitude <- function(amplitude, n, conf_level = 0.95, k = 0.41) {
  stop("Amplitude confidence intervals are temporarily paused pending validation.",
       call. = FALSE)
}

#' Confidence Interval for Elevation
#'
#' Calculates asymptotic confidence interval for elevation
#'
#' Elevation planning assumes k = 0.60 by default. Precision depends on correlations among octants. Verify the assumption for your measure and population before relying on these estimates.
#'
#' @param elevation Point estimate of elevation
#' @param n Sample size
#' @param conf_level Confidence level (default: 0.95)
#' @param k Scaling constant (default: 0.60)
#'
#' @return Named numeric vector with lower and upper bounds
#'
#' @examples
#' ssm_ci_elevation(elevation = 0.15, n = 200)
#'
#' @export
ssm_ci_elevation <- function(elevation, n, conf_level = 0.95, k = 0.60) {
  .check_positive(k, "k")
  .check_positive(n, "n", count = TRUE)
  .check_probability(conf_level, "conf_level")

  se <- k / sqrt(n)
  z <- stats::qnorm(1 - (1 - conf_level)/2)

  lower <- elevation - z * se
  upper <- elevation + z * se

  ci <- c(lower = lower, upper = upper)
  attr(ci, "conf_level") <- conf_level
  return(ci)
}


#' Effect Size Label
#'
#' Interprets effect size based on Zimmermann and Wright (2017) benchmarks
#'
#' @param effect Effect size value
#' @param type Either "amplitude" or "elevation"
#'
#' @return Character label describing effect size magnitude
#'
#' @details
#' Benchmarks from Zimmermann & Wright (2017) based on 433 SSM analyses:
#' \itemize{
#'   \item Amplitude: Small = 0.10, Medium = 0.16, Large = 0.23
#'   \item Elevation: Small = 0.02, Medium = 0.11, Large = 0.27
#' }
#'
#' @examples
#' ssm_effect_label(0.12, "amplitude")
#' ssm_effect_label(0.25, "elevation")
#'
#' @export
ssm_effect_label <- function(effect, type = c("amplitude", "elevation")) {

  type <- match.arg(type)
  effect <- abs(effect)

  if (type == "amplitude") {
    if (effect < 0.10) return("< Small")
    if (effect < 0.13) return("Small")
    if (effect < 0.16) return("Small-Medium")
    if (effect < 0.20) return("Medium")
    if (effect < 0.23) return("Medium-Large")
    return("Large")
  } else {
    if (effect < 0.02) return("< Small")
    if (effect < 0.07) return("Small")
    if (effect < 0.11) return("Small-Medium")
    if (effect < 0.19) return("Medium")
    if (effect < 0.27) return("Medium-Large")
    return("Large")
  }
}


#' Print Sample Size Quick Reference Guide
#'
#' Displays single-sample and equal-group elevation requirements. Amplitude planning is paused.
#'
#' Elevation planning assumes k = 0.60 by default. Precision depends on correlations among octants. Verify the assumption for your measure and population before relying on these estimates.
#'
#' @param power Target power level (default: 0.80)
#'
#' @return Invisibly returns the single-sample elevation values.
#'
#' @examples
#' ssm_sample_size_guide()
#' ssm_sample_size_guide(power = 0.90)
#'
#' @export
ssm_sample_size_guide <- function(power = 0.80) {

  effects <- c(0.02, 0.11, 0.27)
  single <- vapply(effects, function(x) ssm_sample_size_elevation(x, power)$n, numeric(1))
  groups <- vapply(effects, function(x) ssm_sample_size_elevation_diff(x, power)$n1, numeric(1))
  cat("SSM SAMPLE SIZE QUICK REFERENCE GUIDE\n")
  cat(sprintf("Elevation only (power = %.0f%%, alpha = .05, two-sided)\n", power * 100))
  cat("Amplitude planning is temporarily paused.\n")
  cat("SINGLE-SAMPLE n and TWO-GROUP n per group (equal groups)\n")
  df <- data.frame(Type = "Elevation", Effect = c("Small", "Medium", "Large"),
                   Value = effects, N_single = single)
  print(cbind(df, N_per_group = groups), row.names = FALSE)
  invisible(df)
}

#' Generate Power Table
#'
#' Creates an elevation power table. The former amplitude default stops with an error.
#'
#' Elevation planning assumes k = 0.60 by default. Precision depends on correlations among octants. Verify the assumption for your measure and population before relying on these estimates.
#'
#' @param effects Vector of effect sizes
#' @param ns Vector of sample sizes
#' @param type Specify "elevation". Amplitude planning is temporarily paused.
#' @param alpha Significance level (default: 0.05)
#'
#' @return A data frame of class \code{ssm_power_table} with power values
#'
#' @examples
#' ssm_power_table(effects = c(0.10, 0.15, 0.20),
#'                 ns = c(50, 100, 150, 200),
#'                 type = "elevation")
#'
#' @export
ssm_power_table <- function(effects = c(0.10, 0.15, 0.20, 0.25),
                            ns = c(50, 100, 150, 200, 300),
                            type = c("amplitude", "elevation"),
                            alpha = 0.05) {

  type <- match.arg(type)
  if (type == "amplitude") .pause_amplitude_planning()

  power_mat <- matrix(NA, nrow = length(effects), ncol = length(ns))
  rownames(power_mat) <- paste0("e=", effects)
  colnames(power_mat) <- paste0("n=", ns)

  for (i in seq_along(effects)) {
    for (j in seq_along(ns)) {
      power_mat[i, j] <- round(ssm_power_elevation(effects[i], ns[j], alpha)$power, 3)
    }
  }

  result <- as.data.frame(power_mat)
  result <- cbind(Effect = effects, result)

  class(result) <- c("ssm_power_table", "data.frame")
  attr(result, "type") <- type
  return(result)
}


#' @export
print.ssm_power_table <- function(x, ...) {
  type <- attr(x, "type")
  cat(sprintf("\nSSM Power Table (%s)\n", type))
  cat(paste(rep("=", 40), collapse = ""), "\n")
  print.data.frame(x, row.names = FALSE)
  invisible(x)
}
