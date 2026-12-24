# Numerical accuracy of the likelihood match --------------------------------

test_that("identical likelihoods are equivalent at the default tolerance", {
  pair <- make_equivalent_pair()

  set.seed(123)
  y <- rexp(100, rate = 2)

  grid <- compare_surfaces(pair, y, n_points = 20, progress = FALSE)
  expect_true(grid$equivalent)
  expect_lt(grid$max_discrepancy, 1e-9)

  optim <- compare_surfaces(pair, y, n_points = 5, method = "optimization",
                            progress = FALSE)
  expect_true(optim$equivalent)
  expect_lt(optim$max_discrepancy, 1e-9)
})

test_that("two-parameter reparameterization is equivalent at the default tolerance", {
  sd_spec <- model_spec(
    loglik_fn = function(y, mu, sigma) sum(dnorm(y, mu, sigma, log = TRUE)),
    par_names = c("mu", "sigma"),
    par_bounds = list(mu = c(-10, 10), sigma = c(0.1, 10)),
    name = "Normal (sd)"
  )
  var_spec <- model_spec(
    loglik_fn = function(y, m, v) sum(dnorm(y, m, sqrt(v), log = TRUE)),
    par_names = c("m", "v"),
    par_bounds = list(m = c(-10, 10), v = c(0.01, 100)),
    name = "Normal (var)"
  )

  set.seed(3)
  y <- rnorm(50, mean = 1, sd = 2)

  result <- compare_surfaces(equivalence_pair(sd_spec, var_spec), y,
                             n_points = 20, progress = FALSE)
  expect_true(result$equivalent)
})

test_that("refining the match keeps a real discrepancy", {
  set.seed(123)
  y <- rexp(50, rate = 2)

  result <- compare_surfaces(make_different_pair(), y, n_points = 30,
                             progress = FALSE)
  expect_false(result$equivalent)
  expect_gt(result$max_discrepancy, 1)
})

test_that("refine_loglik_match finds the root and respects bounds", {
  residual <- function(par) par[1]^2 - 2
  refined <- refine_loglik_match(1.4, residual, lower = 0, upper = 10)
  expect_equal(refined$par, sqrt(2), tolerance = 1e-12)
  expect_lt(abs(refined$residual), 1e-12)

  # No root inside the bounds: the residual is never increased
  no_root <- function(par) par[1]^2 + 1
  kept <- refine_loglik_match(0.5, no_root, lower = 0, upper = 10)
  expect_lte(abs(kept$residual), no_root(0.5))
  expect_gte(kept$par, 0)

  # Starting point that cannot be evaluated is returned unchanged
  failing <- function(par) NA_real_
  expect_identical(refine_loglik_match(1, failing, 0, 10)$par, 1)
})

# No evaluable points --------------------------------------------------------

test_that("a model with no finite log-likelihood is never called equivalent", {
  pair <- make_different_pair()

  # Negative data: both likelihoods are -Inf at every parameter value
  set.seed(1)
  y <- -rexp(30, rate = 2)

  grid_warnings <- capture_warnings(
    grid <- compare_surfaces(pair, y, n_points = 5, progress = FALSE)
  )
  expect_match(grid_warnings, "not finite at any sampled", all = TRUE)
  expect_false(grid$equivalent)
  expect_true(is.na(grid$max_discrepancy))
  expect_output(print(grid), "NOT EQUIVALENT")

  optim_warnings <- capture_warnings(
    optim <- compare_surfaces(pair, y, n_points = 5, method = "optimization",
                              progress = FALSE)
  )
  expect_match(optim_warnings, "not finite at any sampled", all = TRUE)
  expect_false(optim$equivalent)
  expect_true(is.na(optim$max_discrepancy))
})

# Class membership -----------------------------------------------------------

test_that("membership covers every model when names are partly missing", {
  models <- list(a = make_exp_spec(), make_gamma_spec(1), make_gamma_spec(2))

  set.seed(123)
  y <- rexp(50, rate = 2)
  result <- equivalence_classes(models, y, n_points = 30, progress = FALSE)

  expect_identical(result$model_names, c("a", "model_2", "model_3"))
  expect_length(result$membership, 3)
  expect_identical(names(result$membership), result$model_names)
  expect_identical(unname(result$membership), c(1L, 1L, 2L))
  expect_identical(nrow(as.data.frame(result)), 3L)
})

test_that("membership is assigned by position for duplicated names", {
  models <- list(a = make_exp_spec(), a = make_gamma_spec(1),
                 b = make_gamma_spec(2))

  set.seed(123)
  y <- rexp(50, rate = 2)
  result <- equivalence_classes(models, y, n_points = 30, progress = FALSE)

  expect_identical(unname(result$membership), c(1L, 1L, 2L))
})

# Profile likelihood ---------------------------------------------------------

test_that("profile_ci skips grid points without a log-likelihood value", {
  # Unbounded sd: the grid reaches negative values, where dnorm() is NaN
  spec <- model_spec(
    loglik_fn = function(y, s) sum(dnorm(y, 0, s, log = TRUE)),
    par_names = "s"
  )
  bounded <- model_spec(
    loglik_fn = function(y, s) sum(dnorm(y, 0, s, log = TRUE)),
    par_names = "s",
    par_bounds = list(s = c(1e-6, Inf))
  )

  set.seed(2)
  y <- rnorm(50)

  ci <- suppressWarnings(profile_ci(spec, y, par = c(s = 1), n_points = 200))
  ci_bounded <- profile_ci(bounded, y, par = c(s = 1), n_points = 200)

  expect_true(is.finite(ci$lower) && is.finite(ci$upper))
  expect_equal(ci$lower, ci_bounded$lower, tolerance = 1e-2)
  expect_equal(ci$upper, ci_bounded$upper, tolerance = 1e-2)
})

test_that("find_ci_bound handles missing values and short profiles", {
  vals <- 1:5
  ll <- c(NaN, -Inf, -1, 0, -4)

  # Without a finite value outside, the first point inside is the bound
  expect_identical(find_ci_bound(vals, ll, -2, "lower"), 3L)
  expect_equal(find_ci_bound(vals, ll, -2, "upper"), 4.5)

  expect_identical(find_ci_bound(1, 0, -2, "lower"), 1)
  expect_identical(find_ci_bound(1, 0, -2, "upper"), 1)
})

test_that("profiling a parameter that sits on its bound returns an empty profile", {
  spec <- model_spec_normal()

  set.seed(1)
  y <- rnorm(50, mean = 5, sd = 2)
  par <- c(mu = 5, sigma = 1e-10)

  profile <- profile_likelihood(spec, y, par, "sigma")
  expect_s3_class(profile, "data.frame")
  expect_identical(nrow(profile), 0L)
  expect_named(profile, c("parameter", "value", "loglik"))

  ci <- profile_ci(spec, y, par, which_par = "sigma")
  expect_true(is.na(ci$lower) && is.na(ci$upper))
})

# Analytical Fisher information ----------------------------------------------

test_that("binomial Fisher information scales with the number of trials", {
  spec <- model_spec_binomial(size = 10)

  set.seed(1)
  y <- rbinom(200, size = 10, prob = 0.3)
  par <- c(prob = 0.3)
  expected <- 200 * 10 / (0.3 * 0.7)

  expect_equal(unname(fisher_analytical(spec, y, par)$matrix[1, 1]), expected)
  expect_equal(unname(symbolic_fisher(spec, y, par)$matrix[1, 1]), expected)

  # A spec without recorded trials is treated as Bernoulli
  bernoulli <- model_spec(
    loglik_fn = function(y, prob) sum(dbinom(y, 1, prob, log = TRUE)),
    par_names = "prob",
    par_bounds = list(prob = c(1e-10, 1 - 1e-10)),
    name = "Binomial"
  )
  yb <- rbinom(200, size = 1, prob = 0.3)
  expect_equal(unname(fisher_analytical(bernoulli, yb, par)$matrix[1, 1]),
               200 / (0.3 * 0.7))
})

test_that("symbolic_fisher uses the lognormal helper's parameter names", {
  spec <- model_spec_lognormal()

  set.seed(1)
  y <- rlnorm(200, meanlog = 1, sdlog = 0.5)
  info <- symbolic_fisher(spec, y, par = c(meanlog = 1, sdlog = 0.5))

  expect_identical(info$type, "analytical")
  expect_equal(unname(info$matrix), diag(c(200 / 0.25, 2 * 200 / 0.25)))
})

test_that("negative binomial is not treated as binomial", {
  spec <- model_spec_negbinom()

  set.seed(1)
  y <- rnbinom(200, size = 3, prob = 0.4)
  par <- c(size = 3, prob = 0.4)

  expect_identical(detect_distribution(spec$name), "negbinomial")

  info <- symbolic_fisher(spec, y, par)
  expect_identical(dim(info$matrix), c(2L, 2L))
  expect_error(symbolic_fisher(spec, y, par, method = "analytical"),
               "No analytical formula")

  expect_message(info2 <- fisher_analytical(spec, y, par), "Using numerical")
  expect_identical(dim(info2$matrix), c(2L, 2L))
})

test_that("symbolic_fisher falls back when a closed form does not fit the spec", {
  set.seed(1)

  # One free parameter: the two-parameter normal formula does not apply
  mean_only <- model_spec_normal("mean", known_sd = 2)
  info <- symbolic_fisher(mean_only, rnorm(100), par = c(mu = 0))
  expect_identical(dim(info$matrix), c(1L, 1L))
  expect_equal(unname(info$matrix[1, 1]), 100 / 4, tolerance = 1e-4)

  # Scale parameterization: the shape-rate formula does not apply
  scale_spec <- model_spec_gamma("shape_scale")
  info2 <- symbolic_fisher(scale_spec, rgamma(100, shape = 2, scale = 1),
                           par = c(shape = 2, scale = 1))
  expect_identical(dim(info2$matrix), c(2L, 2L))
  expect_true(all(is.finite(info2$matrix)))
})

# Model fitting --------------------------------------------------------------

test_that("fit_model reports data without a finite log-likelihood", {
  set.seed(1)
  y <- rexp(30)

  expect_error(fit_model(model_spec_normal(), c(y, NA)),
               "`y` contains 1 missing value")
  expect_error(fit_model(model_spec_exponential(), c(y, NA, NA)),
               "`y` contains 2 missing value")
  expect_error(fit_model(model_spec_exponential(), -y), "support of the model")
  expect_error(fit_model(model_spec_normal(), c(y, Inf)), "support of the model")
})

test_that("fit_model accepts missing values the log-likelihood handles", {
  set.seed(1)
  y <- rnorm(50, mean = 5, sd = 2)
  spec <- model_spec(
    loglik_fn = function(y, mu, sigma) {
      sum(dnorm(y, mu, sigma, log = TRUE), na.rm = TRUE)
    },
    par_names = c("mu", "sigma"),
    par_bounds = list(sigma = c(1e-6, Inf)),
    name = "Normal, missing values skipped"
  )

  expect_equal(fit_model(spec, c(y, NA))$par, fit_model(spec, y)$par)
})

# Batch comparisons with incomplete names ------------------------------------

test_that("batch comparisons name unnamed models by position", {
  set.seed(1)
  y <- rexp(30)
  models <- list(
    exp = model_spec_exponential(),
    model_spec_gamma("rate", known_shape = 1),
    model_spec_gamma("rate", known_shape = 2)
  )

  pairs <- compare_all_pairs(models, y, n_points = 5)
  expect_identical(pairs$model_names, c("exp", "model_2", "model_3"))
  expect_identical(rownames(pairs$matrix), pairs$model_names)
  expect_named(pairs$comparisons,
               c("exp_vs_model_2", "exp_vs_model_3", "model_2_vs_model_3"))

  found <- find_equivalent_to(models$exp, models, y, n_points = 5)
  expect_identical(found$equivalent, c("exp", "candidate_2"))
  expect_identical(found$not_equivalent, "candidate_3")
  expect_named(found$comparisons, c("exp", "candidate_2", "candidate_3"))
  expect_true(all(vapply(found$comparisons, is_surface_comparison, logical(1))))
})

test_that("find_equivalent_to keeps one comparison per duplicated name", {
  set.seed(1)
  y <- rexp(30)
  candidates <- list(
    a = model_spec_gamma("rate", known_shape = 1),
    a = model_spec_gamma("rate", known_shape = 2)
  )

  found <- find_equivalent_to(model_spec_exponential(), candidates, y,
                              n_points = 5)
  expect_true(found$comparisons[[1]]$equivalent)
  expect_false(found$comparisons[[2]]$equivalent)
})

test_that("fisher_analytical falls back when a closed form does not fit the spec", {
  set.seed(1)
  y <- rnorm(100)
  g <- rgamma(100, shape = 2, rate = 1)

  cases <- list(
    list(model_spec_normal("mean", known_sd = 2), y, c(mu = 0)),
    list(model_spec_normal("sd", known_mean = 0), y, c(sigma = 1)),
    list(model_spec_gamma("rate", known_shape = 2), g, c(rate = 1)),
    list(model_spec_gamma("shape_scale"), g, c(shape = 2, scale = 1))
  )
  for (case in cases) {
    expect_message(info <- fisher_analytical(case[[1]], case[[2]], case[[3]]),
                   "Using numerical")
    expect_equal(info$matrix,
                 fisher_information(case[[1]], case[[2]], case[[3]])$matrix)
  }

  expect_error(
    suppressMessages(fisher_analytical(model_spec_normal(), y, c(mu = 0))),
    "Missing parameter\\(s\\): sigma"
  )
})

test_that("fisher_analytical and symbolic_fisher share their closed forms", {
  set.seed(1)
  cases <- list(
    list(model_spec_normal(), rnorm(50), c(mu = 0, sigma = 1)),
    list(model_spec_exponential(), rexp(50), c(rate = 1)),
    list(model_spec_poisson(), rpois(50, 3), c(lambda = 3)),
    list(model_spec_gamma(), rgamma(50, 2), c(shape = 2, rate = 1)),
    list(model_spec_beta(), rbeta(50, 2, 3), c(shape1 = 2, shape2 = 3)),
    list(model_spec_lognormal(), rlnorm(50), c(meanlog = 0, sdlog = 1))
  )
  for (case in cases) {
    info <- fisher_analytical(case[[1]], case[[2]], case[[3]])
    expect_identical(info$type, "analytical")
    expect_equal(info$matrix,
                 symbolic_fisher(case[[1]], case[[2]], case[[3]])$matrix)
  }
})

test_that("normal closed form handles the variance parameterization", {
  spec <- model_spec(
    loglik_fn = function(y, mu, var) sum(dnorm(y, mu, sqrt(var), log = TRUE)),
    par_names = c("mu", "var"),
    par_bounds = list(var = c(1e-6, Inf)),
    name = "Normal"
  )
  y <- numeric(100)

  for (fisher in list(fisher_analytical, symbolic_fisher)) {
    info <- fisher(spec, y, c(mu = 0, var = 4))
    expect_equal(unname(info$matrix), diag(c(100 / 4, 100 / (2 * 4^2))))
  }
})

test_that("closed forms follow the parameter names, not their order", {
  # Same model with its parameters listed in reverse
  reversed <- function(spec) {
    model_spec(
      loglik_fn = spec$loglik_fn,
      par_names = rev(spec$par_names),
      par_bounds = spec$par_bounds[rev(spec$par_names)],
      name = spec$name
    )
  }

  set.seed(1)
  cases <- list(
    list(model_spec_normal(), rnorm(50, 5, 2), c(mu = 5, sigma = 2)),
    list(model_spec_gamma(), rgamma(50, 2), c(shape = 2, rate = 3)),
    list(model_spec_beta(), rbeta(50, 2, 3), c(shape1 = 2, shape2 = 3)),
    list(model_spec_lognormal(), rlnorm(50), c(meanlog = 0, sdlog = 0.5))
  )
  for (case in cases) {
    for (fisher in list(fisher_analytical, symbolic_fisher)) {
      info <- fisher(case[[1]], case[[2]], case[[3]])$matrix
      swapped <- fisher(reversed(case[[1]]), case[[2]], case[[3]])
      expect_identical(swapped$type, "analytical")
      expect_identical(rownames(swapped$matrix), rev(rownames(info)))
      expect_equal(swapped$matrix[rownames(info), colnames(info)], info)
    }
  }
})

test_that("closed forms agree with the expected information by quadrature", {
  # E[score score'] with central-difference scores of the log density
  expected_info <- function(spec, par, support) {
    score <- function(y, j) {
      h <- 1e-5
      up <- down <- par
      up[j] <- par[j] + h
      down[j] <- par[j] - h
      (loglik(spec, y, up) - loglik(spec, y, down)) / (2 * h)
    }
    entry <- function(j, k) {
      integrand <- function(ys) {
        vapply(ys, function(y) {
          score(y, j) * score(y, k) * exp(loglik(spec, y, par))
        }, numeric(1))
      }
      stats::integrate(integrand, support[1], support[2],
                       rel.tol = 1e-8)$value
    }
    outer(seq_along(par), seq_along(par), Vectorize(entry))
  }

  cases <- list(
    list(model_spec_normal(), c(mu = 1, sigma = 2), c(-25, 27)),
    list(model_spec_gamma(), c(shape = 3, rate = 2), c(0, 40)),
    list(model_spec_beta(), c(shape1 = 3, shape2 = 4), c(0, 1)),
    list(model_spec_exponential(), c(rate = 2), c(0, 30))
  )
  for (case in cases) {
    info <- symbolic_fisher(case[[1]], 0.5, case[[2]], method = "analytical")
    expect_equal(unname(info$matrix),
                 expected_info(case[[1]], case[[2]], case[[3]]),
                 tolerance = 1e-5)
  }
})

test_that("closed forms need parameter names that identify the formula", {
  roles <- list(mu = c("mu", "mean"), sigma = c("sigma", "sd"))
  expect_identical(match_par_roles(roles, c("sd", "mean")),
                   c(mu = "mean", sigma = "sd"))
  expect_null(match_par_roles(roles, c("sigma", "sd")))
  expect_null(match_par_roles(roles, "mu"))
  expect_null(match_par_roles(roles, c("mu", "tau")))

  precision <- model_spec(
    loglik_fn = function(y, mu, tau) {
      sum(dnorm(y, mu, 1 / sqrt(tau), log = TRUE))
    },
    par_names = c("mu", "tau"),
    par_bounds = list(tau = c(1e-6, Inf)),
    name = "Normal"
  )
  set.seed(1)
  y <- rnorm(50)
  expect_equal(symbolic_fisher(precision, y, c(mu = 0, tau = 1))$matrix,
               fisher_information(precision, y, c(mu = 0, tau = 1))$matrix)
})
