# Test fixtures
make_exp_spec <- function() {
  model_spec(
    loglik_fn = function(y, lambda) sum(dexp(y, rate = lambda, log = TRUE)),
    par_names = "lambda",
    par_bounds = list(lambda = c(1e-6, 100)),
    name = "Exponential"
  )
}

make_gamma1_spec <- function() {
  model_spec(
    loglik_fn = function(y, rate) sum(dgamma(y, shape = 1, rate = rate, log = TRUE)),
    par_names = "rate",
    par_bounds = list(rate = c(1e-6, 100)),
    name = "Gamma(1)"
  )
}

make_gamma2_spec <- function() {
  model_spec(
    loglik_fn = function(y, rate) sum(dgamma(y, shape = 2, rate = rate, log = TRUE)),
    par_names = "rate",
    par_bounds = list(rate = c(1e-6, 100)),
    name = "Gamma(2)"
  )
}

make_normal_spec <- function() {
  model_spec(
    loglik_fn = function(y, mu, sigma) sum(dnorm(y, mu, sigma, log = TRUE)),
    par_names = c("mu", "sigma"),
    par_bounds = list(mu = c(-100, 100), sigma = c(1e-6, 100)),
    name = "Normal"
  )
}

# Core functionality tests
test_that("equivalent models are detected (exp vs gamma1)", {
  skip_on_cran()

  exp_spec <- make_exp_spec()
  gamma_spec <- make_gamma1_spec()
  pair <- equivalence_pair(exp_spec, gamma_spec)

  set.seed(42)
  y <- rexp(50, rate = 2)

  result <- compare_surfaces(pair, y, n_points = 15, tol = 1e-4)

  expect_s3_class(result, "surface_comparison")
  expect_true(result$equivalent)
  expect_lt(result$max_discrepancy, 1e-4)
})

test_that("non-equivalent models are detected (exp vs gamma2)", {
  skip_on_cran()

  exp_spec <- make_exp_spec()
  gamma2_spec <- make_gamma2_spec()
  pair <- equivalence_pair(exp_spec, gamma2_spec)

  set.seed(42)
  y <- rexp(50, rate = 2)

  result <- compare_surfaces(pair, y, n_points = 15, tol = 1e-4)

  expect_s3_class(result, "surface_comparison")
  expect_false(result$equivalent)
  expect_gt(result$max_discrepancy, 1e-4)
})

test_that("non-equivalent models detected (different parameter counts)", {
  skip_on_cran()

  exp_spec <- make_exp_spec()
  norm_spec <- make_normal_spec()
  pair <- equivalence_pair(exp_spec, norm_spec)

  set.seed(42)
  y <- rexp(50, rate = 2)

  result <- compare_surfaces(pair, y, n_points = 10, tol = 1e-4)

  expect_s3_class(result, "surface_comparison")
  # Exp and Normal are not equivalent
  expect_false(result$equivalent)
})

# Input validation tests
test_that("compare_surfaces validates inputs", {
  exp_spec <- make_exp_spec()
  pair <- equivalence_pair(exp_spec, exp_spec)

  expect_error(compare_surfaces("not a pair", 1:10), "must be an equivalence_pair")
  expect_error(compare_surfaces(pair, "not numeric"), "must be numeric")
  expect_error(compare_surfaces(pair, numeric(0)), "must not be empty")
})

# Result structure tests
test_that("result contains expected components", {
  exp_spec <- make_exp_spec()
  pair <- equivalence_pair(exp_spec, exp_spec)

  set.seed(123)
  y <- rexp(20, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 5)

  expect_true("equivalent" %in% names(result))
  expect_true("max_discrepancy" %in% names(result))
  expect_true("n_tested" %in% names(result))
  expect_true("evidence" %in% names(result))
  expect_true("method" %in% names(result))
  expect_true("tol" %in% names(result))

  expect_type(result$equivalent, "logical")
  expect_type(result$max_discrepancy, "double")
  expect_type(result$evidence, "list")
  expect_true("A_to_B" %in% names(result$evidence))
  expect_true("B_to_A" %in% names(result$evidence))
})

# Print/format tests
test_that("print method produces output", {
  exp_spec <- make_exp_spec()
  pair <- equivalence_pair(exp_spec, exp_spec)

  set.seed(123)
  y <- rexp(20, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 5)

  expect_output(print(result), "surface_comparison")
  expect_output(print(result), "Points tested")
  expect_output(print(result), "discrepancy")
})

test_that("summary produces detailed output", {
  skip_on_cran()

  exp_spec <- make_exp_spec()
  gamma_spec <- make_gamma1_spec()
  pair <- equivalence_pair(exp_spec, gamma_spec)

  set.seed(123)
  y <- rexp(30, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 10)

  expect_output(summary(result), "Surface Comparison")
  expect_output(summary(result), "CONCLUSION")
  expect_output(summary(result), "Discrepancy")
})

test_that("format method works", {
  exp_spec <- make_exp_spec()
  pair <- equivalence_pair(exp_spec, exp_spec)

  set.seed(123)
  y <- rexp(20, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 5)

  formatted <- format(result)
  expect_match(formatted, "surface_comparison")
})

test_that("is_surface_comparison works", {
  exp_spec <- make_exp_spec()
  pair <- equivalence_pair(exp_spec, exp_spec)

  set.seed(123)
  y <- rexp(20, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 5)

  expect_true(is_surface_comparison(result))
  expect_false(is_surface_comparison(list()))
  expect_false(is_surface_comparison(NULL))
})

# Edge cases
test_that("tolerance affects conclusion", {
  skip_on_cran()

  exp_spec <- make_exp_spec()
  gamma_spec <- make_gamma1_spec()
  pair <- equivalence_pair(exp_spec, gamma_spec)

  set.seed(42)
  y <- rexp(30, rate = 2)

  # Very strict tolerance might fail even for equivalent models
  result_strict <- compare_surfaces(pair, y, n_points = 10, tol = 1e-15)
  result_loose <- compare_surfaces(pair, y, n_points = 10, tol = 1e-2)

  # Loose tolerance should definitely pass for equivalent models
  expect_true(result_loose$equivalent)
})

test_that("comparison works with single parameter", {
  exp_spec <- make_exp_spec()
  pair <- equivalence_pair(exp_spec, exp_spec)

  set.seed(123)
  y <- rexp(20, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 5, tol = 1e-4)

  expect_s3_class(result, "surface_comparison")
  # Same model should be equivalent (with reasonable tolerance)
  expect_true(result$equivalent)
})

# Additional coverage tests for surface_comparison methods
test_that("print shows NOT EQUIVALENT for non-equivalent models", {
  skip_on_cran()

  exp_spec <- make_exp_spec()
  gamma2_spec <- make_gamma2_spec()
  pair <- equivalence_pair(exp_spec, gamma2_spec)

  set.seed(42)
  y <- rexp(30, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 10, tol = 1e-4)

  expect_output(print(result), "NOT EQUIVALENT")
})

test_that("summary shows full output for equivalent models", {
  skip_on_cran()

  exp_spec <- make_exp_spec()
  gamma1_spec <- make_gamma1_spec()
  pair <- equivalence_pair(exp_spec, gamma1_spec)

  set.seed(42)
  y <- rexp(30, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 10, tol = 1e-4)

  expect_output(summary(result), "observationally equivalent")
  expect_output(summary(result), "Discrepancy distribution")
  expect_output(summary(result), "Min:")
  expect_output(summary(result), "Median:")
  expect_output(summary(result), "% < tolerance")
})

test_that("summary shows NOT equivalent message", {
  skip_on_cran()

  exp_spec <- make_exp_spec()
  gamma2_spec <- make_gamma2_spec()
  pair <- equivalence_pair(exp_spec, gamma2_spec)

  set.seed(42)
  y <- rexp(30, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 10, tol = 1e-4)

  expect_output(summary(result), "NOT observationally equivalent")
})

test_that("format shows NOT EQUIVALENT for non-equivalent models", {
  skip_on_cran()

  exp_spec <- make_exp_spec()
  gamma2_spec <- make_gamma2_spec()
  pair <- equivalence_pair(exp_spec, gamma2_spec)

  set.seed(42)
  y <- rexp(30, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 10, tol = 1e-4)

  expect_match(format(result), "NOT EQUIVALENT")
})

test_that("a match is found when the reparameterization is a reciprocal", {
  exp_spec <- make_exp_spec()
  weibull_spec <- model_spec(
    loglik_fn = function(y, scale) {
      sum(dweibull(y, shape = 1, scale = scale, log = TRUE))
    },
    par_names = "scale",
    par_bounds = list(scale = c(1 / 100, 1e6)),
    name = "Weibull(1)"
  )

  set.seed(42)
  y <- rexp(40, rate = 2)

  # The matching scale 1 / rate lies in a sliver of the scale bounds
  for (rate in c(97, 50, 2, 1e-3)) {
    target_ll <- loglik(exp_spec, y, c(lambda = rate))
    match <- find_equivalent_par(weibull_spec, y, target_ll,
                                 propose_bounds(weibull_spec, y))
    expect_lt(match$discrepancy, 1e-6)
    expect_equal(loglik(weibull_spec, y, match$par), target_ll,
                 tolerance = 1e-9)
  }

  # Below the log-likelihood at the upper scale bound the match is unique
  target_ll <- loglik(exp_spec, y, c(lambda = 97))
  match <- find_equivalent_par(weibull_spec, y, target_ll,
                               propose_bounds(weibull_spec, y))
  expect_equal(unname(match$par), 1 / 97, tolerance = 1e-6)
})

test_that("a likelihood value outside the target's range is reported as a gap", {
  exp_spec <- make_exp_spec()

  set.seed(42)
  y <- rexp(40, rate = 2)
  bounds <- propose_bounds(exp_spec, y)
  max_ll <- loglik(exp_spec, y, c(lambda = 1 / mean(y)))

  match <- find_equivalent_par(exp_spec, y, max_ll + 5, bounds)
  expect_equal(match$discrepancy, 5, tolerance = 1e-6)
  expect_equal(unname(match$par), 1 / mean(y), tolerance = 1e-4)
})

test_that("loglik_anchors bracket the range of the log-likelihood", {
  spec <- make_normal_spec()

  set.seed(1)
  y <- rnorm(30, mean = 3, sd = 2)

  anchors <- loglik_anchors(spec, y, propose_bounds(spec, y))
  mle_ll <- loglik(spec, y, c(mu = mean(y),
                              sigma = sqrt(mean((y - mean(y))^2))))

  expect_equal(anchors$high$ll, mle_ll, tolerance = 1e-6)
  expect_lt(anchors$low$ll, mle_ll - 1e6)

  never_finite <- model_spec(
    loglik_fn = function(y, a) NaN,
    par_names = "a",
    par_bounds = list(a = c(0, 1)),
    validate = FALSE
  )
  expect_null(loglik_anchors(never_finite, y, propose_bounds(never_finite, y)))
})

test_that("box_corners covers all corners or grows linearly", {
  corners <- box_corners(c(0, 10), c(1, 20))
  expect_equal(nrow(corners), 4)
  expect_setequal(corners[, 1], c(0, 1))
  expect_setequal(corners[, 2], c(10, 20))

  many <- box_corners(rep(0, 8), rep(1, 8))
  expect_equal(dim(many), c(2 + 2 * 8, 8))
})

test_that("n_points must be a positive whole number", {
  pair <- equivalence_pair(make_exp_spec(), make_gamma1_spec())

  set.seed(42)
  y <- rexp(20, rate = 2)

  for (method in c("grid", "optimization")) {
    for (bad in list(0, -1, 2.5, NA_real_, c(5, 5), "5")) {
      expect_error(
        compare_surfaces(pair, y, n_points = bad, method = method,
                         progress = FALSE),
        "`n_points` must be a positive whole number"
      )
    }
  }
})

test_that("optimization method handles two-parameter models on both sides", {
  skip_on_cran()

  sd_spec <- make_normal_spec()
  var_spec <- model_spec(
    loglik_fn = function(y, m, v) sum(dnorm(y, m, sqrt(v), log = TRUE)),
    par_names = c("m", "v"),
    par_bounds = list(m = c(-100, 100), v = c(1e-12, 1e4)),
    name = "Normal (variance)"
  )

  set.seed(1)
  y <- rnorm(50, mean = 3, sd = 2)

  result <- compare_surfaces(equivalence_pair(sd_spec, var_spec), y,
                             n_points = 3, method = "optimization",
                             progress = FALSE)
  expect_true(result$equivalent)
  expect_lt(result$max_discrepancy, 1e-6)
})

test_that("optimization method separates models with different ranges", {
  skip_on_cran()

  pair <- equivalence_pair(make_exp_spec(), make_gamma2_spec())

  for (seed in 1:5) {
    set.seed(seed)
    y <- rexp(40, rate = 2)
    result <- compare_surfaces(pair, y, n_points = 3,
                               method = "optimization", progress = FALSE)
    expect_false(result$equivalent)
  }
})

test_that("plot methods draw exact matches and directions without evidence", {
  pair <- equivalence_pair(make_exp_spec(), make_gamma1_spec())

  set.seed(42)
  y <- rexp(30, rate = 2)
  result <- compare_surfaces(pair, y, n_points = 5, progress = FALSE)
  expect_equal(result$max_discrepancy, 0)

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  expect_no_error(plot(result))
  expect_no_error(plot(result, type = "histogram"))

  result$evidence$A_to_B$discrepancy <- NA_real_
  expect_no_error(plot(result))
})

test_that("grid method matches a two-parameter reparameterization closely", {
  sd_spec <- model_spec(
    loglik_fn = function(y, mu, sigma) sum(dnorm(y, mu, sigma, log = TRUE)),
    par_names = c("mu", "sigma"),
    par_bounds = list(mu = c(-100, 100), sigma = c(0.01, 100)),
    name = "Normal(sd)"
  )
  var_spec <- model_spec(
    loglik_fn = function(y, m, v) sum(dnorm(y, m, sqrt(v), log = TRUE)),
    par_names = c("m", "v"),
    par_bounds = list(m = c(-100, 100), v = c(1e-4, 1e4)),
    name = "Normal(var)"
  )
  pair <- equivalence_pair(sd_spec, var_spec)

  for (seed in 1:5) {
    set.seed(seed)
    y <- rnorm(50, mean = 2, sd = 1.5)
    result <- compare_surfaces(pair, y, n_points = 50, progress = FALSE)
    expect_true(result$equivalent)
    expect_lt(result$max_discrepancy, 1e-9)
  }
})
