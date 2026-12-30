.check_positive <- function(x, name, count = FALSE) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x <= 0 ||
      (count && x != floor(x))) stop(name, " must be a finite positive ",
                                     if (count) "integer" else "number", call. = FALSE)
}

.check_probability <- function(x, name) {
  .check_positive(x, name)
  if (x >= 1) stop(name, " must be less than 1", call. = FALSE)
}

.check_angle <- function(delta_diff, amplitude, alpha, k_delta) {
  .check_positive(delta_diff, "delta_diff")
  if (delta_diff > 180) stop("Use the shortest circular difference (at most 180 degrees).")
  .check_positive(amplitude, "amplitude")
  .check_probability(alpha, "alpha")
  .check_positive(k_delta, "k_delta")
}
