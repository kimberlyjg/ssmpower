test_that("null profiles do not produce amplitude or angular intervals", {
  for (i in 1:5) {
    set.seed(i)
    x <- ssm_analyze(rnorm(100), matrix(rnorm(800), 100), n_boot = 50)
    expect_true(all(is.na(c(x$ci_amplitude, x$ci_displacement))))
    expect_true(is.finite(x$amplitude))
    expect_true(all(is.finite(x$ci_elevation)))
  }
  expect_true(is.na(ssm_parameters(rep(.2, 8))$displacement_deg))
})

test_that("displacement inputs use circular differences and valid designs", {
  expect_error(ssm_sample_size_displacement(350, .25), "shortest")
  expect_error(ssm_sample_size_displacement_diff(30, .25, ratio = 0), "ratio")
  expect_error(ssm_power_displacement_diff(30, .25, 100, 20.5), "integer")
  expect_equal(ssm_sample_size_displacement(30, .25)$n, 269)
})
