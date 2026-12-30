#' Power for Single-Sample Amplitude Test (paused)
#'
#' Amplitude power and sample size planning is temporarily paused for both single-sample and two-group designs. The single-sample test can overestimate power and underestimate the required sample size. Two-group estimates are under review. Please revisit any plans based on earlier estimates.
#'
#' @param effect Retained for compatibility. Unused while paused.
#' @param n Retained for compatibility. Unused while paused.
#' @param alpha Retained for compatibility. Unused while paused.
#' @param k Retained for compatibility. Unused while paused.
#' @param one_sided Retained for compatibility. Unused while paused.
#' @return Stops with an error.
#' @export
ssm_power_amplitude <- function(effect, n, alpha = 0.05, k = 0.41, one_sided = TRUE) {
  .pause_amplitude_planning()
}

#' Power for Two-Group Amplitude Difference (paused)
#'
#' Amplitude power and sample size planning is temporarily paused for both single-sample and two-group designs. The single-sample test can overestimate power and underestimate the required sample size. Two-group estimates are under review. Please revisit any plans based on earlier estimates.
#'
#' @param effect Retained for compatibility. Unused while paused.
#' @param n1 Retained for compatibility. Unused while paused.
#' @param n2 Retained for compatibility. Unused while paused.
#' @param alpha Retained for compatibility. Unused while paused.
#' @param k Retained for compatibility. Unused while paused.
#' @return Stops with an error.
#' @export
ssm_power_amplitude_diff <- function(effect, n1, n2 = n1, alpha = 0.05, k = 0.41) {
  .pause_amplitude_planning()
}


#' Power for Single-Sample Elevation Test
#'
#' Calculates power for testing H0: elevation = 0 vs H1: elevation != 0
#'
#' Elevation planning assumes k = 0.60 by default. Precision depends on correlations among octants. Verify the assumption for your measure and population before relying on these estimates.
#'
#' @param effect Expected absolute elevation
#' @param n Sample size
#' @param alpha Significance level (default: 0.05)
#' @param k Scaling constant for elevation SE (default: 0.60)
#' @param one_sided Use one-sided test? (default: FALSE)
#'
#' @return An object of class \code{ssm_power}
#'
#' @examples
#' ssm_power_elevation(effect = 0.11, n = 200)
#'
#' @export
ssm_power_elevation <- function(effect, n, alpha = 0.05, k = 0.60, one_sided = FALSE) {
  .check_probability(alpha, "alpha")
  .check_positive(k, "k")
  .check_positive(n, "n", count = TRUE)

  if (!is.numeric(effect) || length(effect) != 1 || !is.finite(effect) || effect <= 0) {
    stop("effect must be a single positive number")
  }
  if (!is.numeric(n) || length(n) != 1 || n <= 0) {
    stop("n must be a single positive number")
  }
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a single number between 0 and 1")
  }

  se <- k / sqrt(n)
  z_effect <- effect / se

  if (one_sided) {
    z_crit <- stats::qnorm(1 - alpha)
    power <- stats::pnorm(z_effect - z_crit)
  } else {
    z_crit <- stats::qnorm(1 - alpha/2)
    power <- stats::pnorm(z_effect - z_crit) + stats::pnorm(-z_effect - z_crit)
  }

  result <- list(
    power = power,
    effect = effect,
    n = n,
    alpha = alpha,
    k = k,
    se = se,
    one_sided = one_sided,
    type = "elevation",
    design = "single_sample"
  )
  class(result) <- "ssm_power"
  return(result)
}


#' Power for Two-Group Elevation Difference
#'
#' Calculates power for comparing elevations between two independent groups
#'
#' Elevation planning assumes k = 0.60 by default. Precision depends on correlations among octants. Verify the assumption for your measure and population before relying on these estimates.
#'
#' @param effect Expected elevation difference
#' @param n1 Sample size for group 1
#' @param n2 Sample size for group 2 (default: same as n1)
#' @param alpha Significance level (default: 0.05)
#' @param k Scaling constant (default: 0.60)
#'
#' @return An object of class \code{ssm_power}
#'
#' @examples
#' ssm_power_elevation_diff(effect = 0.11, n1 = 200, n2 = 200)
#'
#' @export
ssm_power_elevation_diff <- function(effect, n1, n2 = n1, alpha = 0.05, k = 0.60) {
  .check_probability(alpha, "alpha")
  .check_positive(k, "k")
  .check_positive(n1, "n1", count = TRUE)
  .check_positive(n2, "n2", count = TRUE)

  if (!is.numeric(effect) || length(effect) != 1 || !is.finite(effect) || effect <= 0) {
    stop("effect must be a single positive number")
  }
  if (!is.numeric(n1) || length(n1) != 1 || n1 <= 0) {
    stop("n1 must be a single positive number")
  }
  if (!is.numeric(n2) || length(n2) != 1 || n2 <= 0) {
    stop("n2 must be a single positive number")
  }
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a single number between 0 and 1")
  }

  se_diff <- k * sqrt(1/n1 + 1/n2)
  z_effect <- effect / se_diff
  z_crit <- stats::qnorm(1 - alpha/2)

  power <- stats::pnorm(z_effect - z_crit) + stats::pnorm(-z_effect - z_crit)

  result <- list(
    power = power,
    effect = effect,
    n1 = as.integer(n1),
    n2 = as.integer(n2),
    alpha = alpha,
    k = k,
    se = se_diff,
    one_sided = FALSE,
    type = "elevation_difference",
    design = "two_sample"
  )
  class(result) <- "ssm_power"
  return(result)
}


#' @export
print.ssm_power <- function(x, ...) {
  cat("\nSSM Power Analysis\n")
  cat("==================\n")
  cat(sprintf("Type:        %s (%s)\n", x$type, x$design))
  cat(sprintf("Effect size: %.3f\n", x$effect))
  if (x$design == "two_sample") {
    cat(sprintf("Sample size: n1=%d, n2=%d\n", x$n1, x$n2))
  } else {
    cat(sprintf("Sample size: %d\n", x$n))
  }
  cat(sprintf("Alpha:       %.3f\n", x$alpha))
  cat(sprintf("Test:        %s\n", ifelse(x$one_sided, "one-sided", "two-sided")))
  cat("------------------\n")
  cat(sprintf("Power:       %.3f\n", x$power))
  invisible(x)
}
