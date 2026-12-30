#' Required Sample Size for Amplitude Test (paused)
#'
#' Amplitude power and sample size planning is temporarily paused for both single-sample and two-group designs. The single-sample test can overestimate power and underestimate the required sample size. Two-group estimates are under review. Please revisit any plans based on earlier estimates.
#'
#' @param effect Retained for compatibility. Unused while paused.
#' @param power Retained for compatibility. Unused while paused.
#' @param alpha Retained for compatibility. Unused while paused.
#' @param k Retained for compatibility. Unused while paused.
#' @param one_sided Retained for compatibility. Unused while paused.
#' @return Stops with an error.
#' @export
ssm_sample_size_amplitude <- function(effect, power = 0.80, alpha = 0.05,
                                      k = 0.41, one_sided = TRUE) {
  .pause_amplitude_planning()
}


#' Required Sample Size for Elevation Test
#'
#' Calculates sample size needed to achieve target power for elevation test
#'
#' Elevation planning assumes k = 0.60 by default. Precision depends on correlations among octants. Verify the assumption for your measure and population before relying on these estimates.
#'
#' @param effect Expected absolute elevation
#' @param power Target power (default: 0.80)
#' @param alpha Significance level (default: 0.05)
#' @param k Scaling constant (default: 0.60)
#' @param one_sided Use one-sided test? (default: FALSE)
#'
#' @return An object of class \code{ssm_sample_size}
#'
#' @examples
#' ssm_sample_size_elevation(effect = 0.11, power = 0.80)
#'
#' @export
ssm_sample_size_elevation <- function(effect, power = 0.80, alpha = 0.05,
                                      k = 0.60, one_sided = FALSE) {
  .check_probability(alpha, "alpha")
  .check_probability(power, "power")
  .check_positive(k, "k")

  if (!is.numeric(effect) || length(effect) != 1 || !is.finite(effect) || effect <= 0) {
    stop("effect must be a single positive number")
  }
  if (!is.numeric(power) || length(power) != 1 || power <= 0 || power >= 1) {
    stop("power must be a single number between 0 and 1")
  }
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a single number between 0 and 1")
  }

  z_beta <- stats::qnorm(power)
  if (one_sided) {
    z_alpha <- stats::qnorm(1 - alpha)
  } else {
    z_alpha <- stats::qnorm(1 - alpha/2)
  }

  n_exact <- (k * (z_alpha + z_beta) / effect)^2
  n_ceiling <- ceiling(n_exact)
  achieved_power <- ssm_power_elevation(effect, n_ceiling, alpha, k, one_sided)$power

  result <- list(
    n = n_ceiling,
    n_exact = n_exact,
    achieved_power = achieved_power,
    target_power = power,
    effect = effect,
    alpha = alpha,
    k = k,
    one_sided = one_sided,
    type = "elevation",
    design = "single_sample"
  )
  class(result) <- "ssm_sample_size"
  return(result)
}

#' Required Sample Size for Two-Group Amplitude Comparison (paused)
#'
#' Amplitude power and sample size planning is temporarily paused for both single-sample and two-group designs. The single-sample test can overestimate power and underestimate the required sample size. Two-group estimates are under review. Please revisit any plans based on earlier estimates.
#'
#' @param effect Retained for compatibility. Unused while paused.
#' @param power Retained for compatibility. Unused while paused.
#' @param alpha Retained for compatibility. Unused while paused.
#' @param k Retained for compatibility. Unused while paused.
#' @param ratio Retained for compatibility. Unused while paused.
#' @return Stops with an error.
#' @export
ssm_sample_size_amplitude_diff <- function(effect, power = 0.80, alpha = 0.05,
                                           k = 0.41, ratio = 1) {
  .pause_amplitude_planning()
}


#' Required Sample Size for Two-Group Elevation Comparison
#'
#' Calculates sample size per group for comparing elevations between groups
#'
#' Elevation planning assumes k = 0.60 by default. Precision depends on correlations among octants. Verify the assumption for your measure and population before relying on these estimates.
#'
#' @param effect Expected elevation difference
#' @param power Target power (default: 0.80)
#' @param alpha Significance level (default: 0.05)
#' @param k Scaling constant (default: 0.60)
#' @param ratio Allocation ratio n2/n1 (default: 1)
#'
#' @return An object of class \code{ssm_sample_size}
#'
#' @examples
#' ssm_sample_size_elevation_diff(effect = 0.11, power = 0.80)
#'
#' @export
ssm_sample_size_elevation_diff <- function(effect, power = 0.80, alpha = 0.05,
                                           k = 0.60, ratio = 1) {
  .check_probability(alpha, "alpha")
  .check_probability(power, "power")
  .check_positive(k, "k")
  .check_positive(ratio, "ratio")

  if (!is.numeric(effect) || length(effect) != 1 || !is.finite(effect) || effect <= 0) {
    stop("effect must be a single positive number")
  }
  if (!is.numeric(power) || length(power) != 1 || power <= 0 || power >= 1) {
    stop("power must be a single number between 0 and 1")
  }
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1) {
    stop("alpha must be a single number between 0 and 1")
  }
  if (!is.numeric(ratio) || length(ratio) != 1 || ratio <= 0) {
    stop("ratio must be a single positive number")
  }

  z_beta <- stats::qnorm(power)
  z_alpha <- stats::qnorm(1 - alpha/2)

  n1 <- (k * (z_alpha + z_beta) / effect)^2 * (1 + 1/ratio)
  n2 <- n1 * ratio

  n1_ceiling <- ceiling(n1)
  n2_ceiling <- ceiling(n2)

  achieved_power <- ssm_power_elevation_diff(effect, n1_ceiling, n2_ceiling, alpha, k)$power

  result <- list(
    n1 = n1_ceiling,
    n2 = n2_ceiling,
    n_total = n1_ceiling + n2_ceiling,
    n1_exact = n1,
    achieved_power = achieved_power,
    target_power = power,
    effect = effect,
    alpha = alpha,
    k = k,
    ratio = ratio,
    one_sided = FALSE,
    type = "elevation_difference",
    design = "two_sample"
  )
  class(result) <- "ssm_sample_size"
  return(result)
}


#' @export
print.ssm_sample_size <- function(x, ...) {
  cat("\nSSM Sample Size Calculation\n")
  cat("===========================\n")
  cat(sprintf("Type:           %s (%s)\n", x$type, x$design))
  cat(sprintf("Effect size:    %.3f\n", x$effect))
  cat(sprintf("Target power:   %.2f\n", x$target_power))
  cat(sprintf("Alpha:          %.3f\n", x$alpha))
  cat(sprintf("Test:           %s\n", ifelse(x$one_sided, "one-sided", "two-sided")))
  cat("---------------------------\n")
  if (x$design == "two_sample") {
    cat(sprintf("Required n1:    %d\n", x$n1))
    cat(sprintf("Required n2:    %d\n", x$n2))
    cat(sprintf("Total N:        %d\n", x$n_total))
  } else {
    cat(sprintf("Required n:     %d\n", x$n))
  }
  cat(sprintf("Achieved power: %.4f\n", x$achieved_power))
  invisible(x)
}
