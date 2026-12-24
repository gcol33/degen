#' Compare likelihood surfaces between two models
#'
#' Test whether two model specifications are observationally equivalent by
#' comparing their likelihood surfaces. For each parameter configuration of
#' model A, the algorithm searches for a configuration of model B that produces
#' the same likelihood.
#'
#' @param pair An `equivalence_pair` object
#' @param y Numeric vector of observed data
#' @param n_points Number of parameter points to sample, a positive whole
#'   number (default 100)
#' @param method Comparison method: "grid" samples parameter space,
#'   "optimization" searches for counterexamples
#' @param tol Tolerance for likelihood equality (default 1e-6)
#' @param verbose Logical; print progress information
#' @param progress Logical; show progress bar with ETA (default TRUE in
#'   interactive sessions). Set to FALSE to suppress progress output.
#' @param cl Optional parallel cluster from `setup_cluster()`. If provided,
#'   grid points are evaluated in parallel.
#'
#' @return An S3 object of class `surface_comparison` containing:
#' \describe{
#'   \item{equivalent}{Logical; overall equivalence conclusion}
#'   \item{max_discrepancy}{Maximum likelihood discrepancy found}
#'   \item{n_tested}{Number of parameter points tested}
#'   \item{evidence}{Data frame of tested points and discrepancies}
#'   \item{tol}{Tolerance used}
#'   \item{method}{Method used}
#' }
#'
#' @details
#' The comparison is performed in both directions (A to B and B to A) to ensure
#' the equivalence relation is symmetric.
#'
#' Besides the `n_points` sampled configurations, each direction tests the
#' configurations with the lowest and the highest log-likelihood found for the
#' source model, so a model that reaches log-likelihood values the other
#' cannot reach is detected whichever points are sampled.
#'
#' A discrepancy is the absolute difference between the two log-likelihood
#' values. A difference within floating-point rounding of the value itself
#' (four times the machine epsilon, relative) is reported as zero, which
#' matters only where the log-likelihood is very large in magnitude.
#'
#' Note that this provides numerical evidence, not mathematical proof. A
#' conclusion of equivalence means no counterexample was found within the
#' tested region of parameter space.
#'
#' @export
#'
#' @examples
#' # Compare exponential and gamma(shape=1) - these are equivalent
#' exp_spec <- model_spec(
#'   loglik_fn = function(y, lambda) sum(dexp(y, rate = lambda, log = TRUE)),
#'   par_names = "lambda",
#'   par_bounds = list(lambda = c(1e-6, Inf)),
#'   name = "Exponential"
#' )
#'
#' gamma_spec <- model_spec(
#'   loglik_fn = function(y, rate) {
#'     sum(dgamma(y, shape = 1, rate = rate, log = TRUE))
#'   },
#'   par_names = "rate",
#'   par_bounds = list(rate = c(1e-6, Inf)),
#'   name = "Gamma(1)"
#' )
#'
#' pair <- equivalence_pair(exp_spec, gamma_spec)
#' set.seed(123)
#' y <- rexp(100, rate = 2)
#' result <- compare_surfaces(pair, y, n_points = 20)
#' print(result)
compare_surfaces <- function(pair,
                             y,
                             n_points = 100,
                             method = c("grid", "optimization"),
                             tol = 1e-6,
                             verbose = FALSE,
                             progress = interactive(),
                             cl = NULL) {
  # Validate inputs
  if (!is_equivalence_pair(pair)) {
    stop("`pair` must be an equivalence_pair object", call. = FALSE)
  }
  check_numeric(y, "y")
  if (length(y) == 0) {
    stop("`y` must not be empty", call. = FALSE)
  }
  check_count(n_points, "n_points")

  method <- match.arg(method)

  if (method == "grid") {
    result <- compare_surfaces_grid(pair, y, n_points, tol, verbose, progress, cl)
  } else {
    result <- compare_surfaces_optim(pair, y, n_points, tol, verbose, progress, cl)
  }

  result$method <- method
  result$tol <- tol
  result$pair <- pair
  result$y_length <- length(y)

  class(result) <- "surface_comparison"
  result
}

#' Grid-based surface comparison
#' @noRd
compare_surfaces_grid <- function(pair, y, n_points, tol, verbose, progress, cl = NULL) {
  side_a <- comparison_side(pair$spec_a, y)
  side_b <- comparison_side(pair$spec_b, y)

  # Compare A -> B
  if (verbose) cat("Comparing A -> B...\n")
  ab_result <- compare_direction(side_a, side_b, y, n_points, tol, verbose, progress, cl, "A->B")

  # Compare B -> A
  if (verbose) cat("Comparing B -> A...\n")
  ba_result <- compare_direction(side_b, side_a, y, n_points, tol, verbose, progress, cl, "B->A")

  # Combine results
  max_discrepancy <- max(ab_result$max_discrepancy, ba_result$max_discrepancy)
  equivalent <- isTRUE(max_discrepancy < tol)

  # Build evidence data frame (keep separate since columns differ)
  evidence_ab <- ab_result$evidence
  evidence_ab$direction <- "A_to_B"
  evidence_ba <- ba_result$evidence
  evidence_ba$direction <- "B_to_A"

  # Store as list since parameter names differ between directions
  evidence <- list(A_to_B = evidence_ab, B_to_A = evidence_ba)

  list(
    equivalent = equivalent,
    max_discrepancy = max_discrepancy,
    n_tested = nrow(evidence_ab) + nrow(evidence_ba),
    evidence = evidence,
    ab_discrepancy = ab_result$max_discrepancy,
    ba_discrepancy = ba_result$max_discrepancy
  )
}

#' One model of a comparison with its sampling bounds and anchors
#'
#' @param spec A model_spec object
#' @param y Data vector
#'
#' @return List with `spec`, its effective `bounds` and its `anchors` from
#'   `loglik_anchors()`
#' @noRd
comparison_side <- function(spec, y) {
  bounds <- propose_bounds(spec, y)
  list(spec = spec, bounds = bounds, anchors = loglik_anchors(spec, y, bounds))
}

#' Sample the source parameter space and append the source anchors
#'
#' @param side Result of `comparison_side()` for the source model
#' @param n Number of Latin hypercube samples
#'
#' @return Matrix with one parameter point per row
#' @noRd
sample_source_points <- function(side, n) {
  samples <- sample_par_space(side$bounds, n, method = "lhs")
  rbind(samples, side$anchors$low$par, side$anchors$high$par,
        deparse.level = 0)
}

#' Compare in one direction (source -> target)
#' @noRd
compare_direction <- function(source, target, y, n_points, tol, verbose, progress, cl = NULL, label = "") {
  source_spec <- source$spec
  target_spec <- target$spec
  target_bounds <- target$bounds
  target_anchors <- target$anchors

  source_samples <- sample_source_points(source, n_points)
  n_points <- nrow(source_samples)

  # Define worker function for a single point

  eval_single_point <- function(i) {
    source_par <- source_samples[i, , drop = TRUE]
    names(source_par) <- colnames(source_samples)

    # Compute source likelihood
    source_ll <- tryCatch(
      loglik(source_spec, y, source_par),
      error = function(e) NA_real_
    )

    if (is.na(source_ll) || !is.finite(source_ll)) {
      return(list(source_ll = source_ll, discrepancy = NA_real_, par = NULL))
    }

    # Find best matching target parameters
    match_result <- find_equivalent_par(
      target_spec, y, source_ll, target_bounds, target_anchors
    )

    list(
      source_ll = source_ll,
      discrepancy = match_result$discrepancy,
      par = match_result$par
    )
  }

  # Run in parallel or sequential
  if (!is.null(cl)) {
    # Export required objects to cluster
    parallel::clusterExport(cl, c("source_samples", "source_spec", "target_spec",
                                   "y", "target_bounds", "target_anchors"),
                            envir = environment())
    results <- parallel::parLapply(cl, seq_len(n_points), eval_single_point)
  } else {
    results <- vector("list", n_points)
    prog <- create_timed_progress(n_points, show = progress, label = label)

    for (i in seq_len(n_points)) {
      results[[i]] <- eval_single_point(i)
      prog$update(i)

      if (verbose && i %% 10 == 0) {
        prog$message(sprintf("  %d/%d points tested", i, n_points))
      }
    }
    prog$close()
  }

  # Extract results
  source_lls <- vapply(results, function(r) r$source_ll, numeric(1))
  discrepancies <- vapply(results, function(r) r$discrepancy, numeric(1))

  # Build evidence data frame
  evidence <- as.data.frame(source_samples)
  evidence$source_ll <- source_lls
  evidence$discrepancy <- discrepancies

  # A direction with no evaluable source point carries no evidence
  if (all(is.na(discrepancies))) {
    warn_no_valid_points(source_spec)
    max_discrepancy <- NA_real_
  } else {
    max_discrepancy <- max(discrepancies, na.rm = TRUE)
  }

  list(
    max_discrepancy = max_discrepancy,
    evidence = evidence
  )
}

#' Warn that a model's log-likelihood was finite at no sampled point
#' @noRd
warn_no_valid_points <- function(spec) {
  warning(
    sprintf(
      paste0("Log-likelihood of model '%s' is not finite at any sampled ",
             "parameter point; equivalence cannot be assessed"),
      spec$name
    ),
    call. = FALSE
  )
}

#' Find target parameters that match a given likelihood
#'
#' A match is first sought on the segment between a parameter point with a
#' lower and one with a higher log-likelihood, where a continuous
#' log-likelihood must cross the target value. If the target value lies
#' outside that range, or the segment search fails, a multi-start local
#' search minimizes the squared residual.
#'
#' @param target_spec A model_spec object
#' @param y Data vector
#' @param target_ll Log-likelihood value to match
#' @param target_bounds Named list of finite bounds
#' @param anchors Result of `loglik_anchors()` for the target model
#'
#' @return List with matched `par` and the remaining `discrepancy`
#' @noRd
find_equivalent_par <- function(target_spec, y, target_ll, target_bounds,
                                anchors = loglik_anchors(target_spec, y,
                                                         target_bounds)) {
  par_names <- target_spec$par_names

  lower <- vapply(target_bounds, `[`, numeric(1), 1)
  upper <- vapply(target_bounds, `[`, numeric(1), 2)

  residual <- function(par) {
    names(par) <- par_names
    tryCatch(
      loglik(target_spec, y, par) - target_ll,
      error = function(e) NA_real_
    )
  }

  # Both searches stop at a parameter tolerance, which leaves a
  # log-likelihood gap of (slope x parameter tolerance). Newton steps on
  # the residual close that gap when a match exists.
  refine <- function(par) refine_loglik_match(par, residual, lower, upper)
  is_match <- function(candidate) {
    !is.null(candidate) && is.finite(candidate$residual) &&
      abs(candidate$residual) < sqrt(.Machine$double.eps)
  }

  on_segment <- match_between_anchors(residual, anchors, target_ll)
  best <- if (!is.null(on_segment)) refine(on_segment)

  if (!is_match(best)) {
    searched <- match_by_local_search(residual, anchors, target_ll,
                                      lower, upper)
    from_search <- refine(searched$par)
    if (!is.finite(from_search$residual)) {
      from_search <- list(par = searched$par, residual = searched$residual)
    }
    if (is.null(best) || !is.finite(best$residual) ||
        isTRUE(abs(from_search$residual) < abs(best$residual))) {
      best <- from_search
    }
  }

  # Two log-likelihood values closer than the spacing of doubles at their
  # magnitude cannot be told apart
  discrepancy <- abs(best$residual)
  if (isTRUE(discrepancy <= 4 * .Machine$double.eps * abs(target_ll))) {
    discrepancy <- 0
  }

  names(best$par) <- par_names
  list(par = best$par, discrepancy = discrepancy)
}

#' Parameter points with a low and a high log-likelihood
#'
#' Evaluates the log-likelihood at the corners and the centre of the bounds
#' and at Latin hypercube samples, then moves the lowest and the highest
#' point further with a local optimizer. A continuous log-likelihood takes
#' every value between the two on the segment that joins them.
#'
#' @param spec A model_spec object
#' @param y Data vector
#' @param bounds Named list of finite bounds
#' @param n_samples Number of Latin hypercube samples
#'
#' @return List with elements `low` and `high`, each a list of `par` and
#'   `ll`, or NULL if the log-likelihood is finite at no candidate point
#' @noRd
loglik_anchors <- function(spec, y, bounds, n_samples = 20 * length(bounds)) {
  par_names <- names(bounds)
  lower <- vapply(bounds, `[`, numeric(1), 1)
  upper <- vapply(bounds, `[`, numeric(1), 2)

  ll_at <- function(par) {
    names(par) <- par_names
    ll <- tryCatch(loglik(spec, y, par), error = function(e) NA_real_)
    if (length(ll) == 1 && is.finite(ll)) ll else NA_real_
  }

  candidates <- rbind(
    box_corners(lower, upper),
    (lower + upper) / 2,
    sample_par_space_scaled(lower, upper, n_samples)
  )
  lls <- apply(candidates, 1, ll_at)
  if (all(is.na(lls))) {
    return(NULL)
  }

  # Moves a candidate downhill on `sign * ll`; points without a finite
  # log-likelihood get the worst value seen among the candidates.
  polish <- function(idx, sign) {
    start <- candidates[idx, ]
    penalty <- max(sign * lls, na.rm = TRUE)
    result <- tryCatch(
      stats::optim(
        par = start,
        fn = function(par) {
          ll <- ll_at(par)
          if (is.na(ll)) penalty else sign * ll
        },
        method = "L-BFGS-B",
        lower = lower,
        upper = upper
      ),
      error = function(e) NULL
    )
    if (!is.null(result) && result$value < sign * lls[idx]) {
      list(par = result$par, ll = sign * result$value)
    } else {
      list(par = start, ll = lls[idx])
    }
  }

  list(
    low = polish(which.min(lls), 1),
    high = polish(which.max(lls), -1)
  )
}

#' Corner points of a box
#'
#' All corners for up to six parameters; beyond that the two extreme corners
#' and the centre of each face, which grows linearly with the dimension.
#'
#' @param lower,upper Numeric vectors of bounds
#'
#' @return Matrix with one point per row
#' @noRd
box_corners <- function(lower, upper) {
  n_par <- length(lower)

  if (n_par <= 6) {
    sides <- lapply(seq_len(n_par), function(j) c(lower[j], upper[j]))
    return(unname(as.matrix(expand.grid(sides))))
  }

  centre <- (lower + upper) / 2
  faces <- lapply(seq_len(n_par), function(j) {
    at_lower <- centre
    at_upper <- centre
    at_lower[j] <- lower[j]
    at_upper[j] <- upper[j]
    rbind(at_lower, at_upper)
  })
  unname(rbind(lower, upper, do.call(rbind, faces)))
}

#' Latin hypercube samples, log-uniform for wide positive ranges
#'
#' A positive parameter whose bounds span more than three orders of magnitude
#' is sampled uniformly in its logarithm, so that every order of magnitude
#' receives samples.
#'
#' @param lower,upper Numeric vectors of finite bounds
#' @param n Number of samples
#'
#' @return Matrix with n rows
#' @noRd
sample_par_space_scaled <- function(lower, upper, n) {
  log_scale <- lower > 0 & upper / lower > 1e3
  unit <- lhs_sample(n, length(lower))

  samples <- vapply(seq_along(lower), function(j) {
    if (log_scale[j]) {
      exp(log(lower[j]) + unit[, j] * (log(upper[j]) - log(lower[j])))
    } else {
      lower[j] + unit[, j] * (upper[j] - lower[j])
    }
  }, numeric(n))

  matrix(samples, nrow = n)
}

#' Find a likelihood match on the segment between two anchors
#'
#' @param residual_fn Function returning the log-likelihood residual at `par`
#' @param anchors Result of `loglik_anchors()`
#' @param target_ll Log-likelihood value to match
#'
#' @return Parameter vector at the crossing, or NULL if the anchors do not
#'   bracket `target_ll` or the residual is not defined along the segment
#' @noRd
match_between_anchors <- function(residual_fn, anchors, target_ll) {
  if (is.null(anchors)) {
    return(NULL)
  }

  resid_low <- anchors$low$ll - target_ll
  resid_high <- anchors$high$ll - target_ll
  if (resid_low > 0 || resid_high < 0) {
    return(NULL)
  }

  from <- anchors$low$par
  direction <- anchors$high$par - from

  root <- tryCatch(
    stats::uniroot(
      function(t) residual_fn(from + t * direction),
      interval = c(0, 1),
      f.lower = resid_low,
      f.upper = resid_high,
      tol = .Machine$double.xmin,
      maxiter = 1000
    ),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  if (is.null(root)) {
    return(NULL)
  }

  from + root$root * direction
}

#' Find the closest likelihood match by multi-start local search
#'
#' Minimizes the squared residual from the centre of the bounds and from
#' random starting points. The anchor nearest in log-likelihood is the
#' result to beat.
#'
#' @param residual_fn Function returning the log-likelihood residual at `par`
#' @param anchors Result of `loglik_anchors()`, or NULL
#' @param target_ll Log-likelihood value to match
#' @param lower,upper Numeric vectors of bounds
#' @param n_starts Number of starting points
#'
#' @return List with `par` and its `residual`
#' @noRd
match_by_local_search <- function(residual_fn, anchors, target_ll,
                                  lower, upper, n_starts = 3) {
  n_par <- length(lower)
  centre <- (lower + upper) / 2

  objective <- function(par) {
    resid <- residual_fn(par)
    if (is.na(resid)) Inf else resid^2
  }

  best <- list(par = centre, value = Inf)
  for (anchor in anchors) {
    value <- (anchor$ll - target_ll)^2
    if (value < best$value) {
      best <- list(par = anchor$par, value = value)
    }
  }

  for (attempt in seq_len(n_starts)) {
    init <- if (attempt == 1) centre else stats::runif(n_par, lower, upper)

    result <- tryCatch(
      stats::optim(
        par = init,
        fn = objective,
        method = if (n_par == 1) "Brent" else "L-BFGS-B",
        lower = lower,
        upper = upper
      ),
      error = function(e) list(par = init, value = Inf)
    )

    if (result$value < best$value) {
      best <- result
    }

    if (best$value < 1e-12) break
  }

  list(par = best$par, residual = sqrt(best$value))
}

#' Refine a likelihood match with Newton steps on the residual
#'
#' Starting from `par`, repeatedly steps along the gradient of the residual
#' to its linearized root, keeping a step only if it shrinks the residual.
#'
#' @param par Numeric vector of starting parameter values
#' @param residual_fn Function returning the log-likelihood residual at `par`
#' @param lower,upper Numeric vectors of bounds
#' @param max_iter Maximum number of Newton steps
#'
#' @return List with refined `par` and its `residual`
#' @noRd
refine_loglik_match <- function(par, residual_fn, lower, upper, max_iter = 20) {
  resid <- residual_fn(par)
  if (!is.finite(resid)) {
    return(list(par = par, residual = resid))
  }

  for (iter in seq_len(max_iter)) {
    if (resid == 0) break

    # One-sided differences pointing into the feasible region, sized
    # relative to each parameter
    scale <- ifelse(par != 0, abs(par), pmin(1, upper - lower))
    step <- 1e-7 * scale
    backward <- par + step > upper
    step[backward] <- -step[backward]

    grad <- vapply(seq_along(par), function(j) {
      shifted <- par
      shifted[j] <- par[j] + step[j]
      (residual_fn(shifted) - resid) / step[j]
    }, numeric(1))

    grad_sq <- sum(grad^2)
    if (!is.finite(grad_sq) || grad_sq == 0) break

    candidate <- pmin(pmax(par - resid * grad / grad_sq, lower), upper)
    candidate_resid <- residual_fn(candidate)
    if (!is.finite(candidate_resid) || abs(candidate_resid) >= abs(resid)) break

    par <- candidate
    resid <- candidate_resid
  }

  list(par = par, residual = resid)
}

#' Optimization-based surface comparison
#'
#' Searches for counterexamples by maximizing the discrepancy between models.
#' This is more efficient than grid search when parameter spaces are large.
#' @noRd
compare_surfaces_optim <- function(pair, y, n_points, tol, verbose, progress, cl = NULL) {
  side_a <- comparison_side(pair$spec_a, y)
  side_b <- comparison_side(pair$spec_b, y)

  # Compare A -> B (find worst-case point in A's space)
  if (verbose) cat("Searching for counterexamples A -> B...\n")
  ab_result <- find_max_discrepancy(side_a, side_b, y, n_points, tol, verbose, progress, cl, "A->B")

  # Compare B -> A
  if (verbose) cat("Searching for counterexamples B -> A...\n")
  ba_result <- find_max_discrepancy(side_b, side_a, y, n_points, tol, verbose, progress, cl, "B->A")

  # Combine results
  max_discrepancy <- max(ab_result$max_discrepancy, ba_result$max_discrepancy)
  equivalent <- isTRUE(max_discrepancy < tol)

  # Build evidence
  evidence_ab <- ab_result$evidence
  evidence_ab$direction <- "A_to_B"
  evidence_ba <- ba_result$evidence
  evidence_ba$direction <- "B_to_A"

  evidence <- list(A_to_B = evidence_ab, B_to_A = evidence_ba)

  list(
    equivalent = equivalent,
    max_discrepancy = max_discrepancy,
    n_tested = ab_result$n_tested + ba_result$n_tested,
    evidence = evidence,
    ab_discrepancy = ab_result$max_discrepancy,
    ba_discrepancy = ba_result$max_discrepancy
  )
}

#' Find maximum discrepancy between source and target models
#' @noRd
find_max_discrepancy <- function(source, target, y, n_starts, tol, verbose, progress, cl = NULL, label = "") {
  source_spec <- source$spec
  target_spec <- target$spec
  target_bounds <- target$bounds
  target_anchors <- target$anchors

  source_lower <- vapply(source$bounds, `[`, numeric(1), 1)
  source_upper <- vapply(source$bounds, `[`, numeric(1), 2)

  start_samples <- sample_source_points(source, n_starts)
  n_starts <- nrow(start_samples)

  # A source model that cannot be evaluated anywhere carries no evidence
  start_lls <- vapply(seq_len(n_starts), function(i) {
    start <- start_samples[i, , drop = TRUE]
    names(start) <- colnames(start_samples)
    tryCatch(loglik(source_spec, y, start), error = function(e) NA_real_)
  }, numeric(1))

  if (!any(is.finite(start_lls))) {
    warn_no_valid_points(source_spec)
    evidence <- as.data.frame(start_samples)
    evidence$discrepancy <- rep(NA_real_, n_starts)
    return(list(
      max_discrepancy = NA_real_,
      worst_par = NULL,
      evidence = evidence,
      n_tested = n_starts
    ))
  }

  # Objective: for a given source_par, find minimum discrepancy to target
  # We want to MAXIMIZE this (find worst-case point)
  discrepancy_fn <- function(source_par) {
    names(source_par) <- source_spec$par_names

    source_ll <- tryCatch(
      loglik(source_spec, y, source_par),
      error = function(e) NA_real_
    )

    if (is.na(source_ll) || !is.finite(source_ll)) {
      return(0)  # Invalid point, not a counterexample
    }

    # Find best matching target
    match_result <- find_equivalent_par(target_spec, y, source_ll,
                                        target_bounds, target_anchors)
    match_result$discrepancy
  }

  # Worker function for a single starting point
  eval_single_start <- function(i) {
    start <- start_samples[i, , drop = TRUE]
    names(start) <- colnames(start_samples)

    start_discrepancy <- discrepancy_fn(start)

    # Maximize the discrepancy from this starting point. The match search
    # inside the objective runs L-BFGS-B, which cannot be nested in itself,
    # so the outer search uses nlminb.
    result <- tryCatch(
      stats::nlminb(
        start = start,
        objective = function(p) -discrepancy_fn(p),
        lower = source_lower,
        upper = source_upper,
        control = list(iter.max = 50)
      ),
      error = function(e) NULL
    )

    improved <- !is.null(result) && is.finite(result$objective) &&
      isTRUE(-result$objective > start_discrepancy)
    if (improved) {
      list(par = result$par, discrepancy = -result$objective)
    } else {
      list(par = start, discrepancy = start_discrepancy)
    }
  }

  # Run in parallel or sequential
  if (!is.null(cl)) {
    # Export required objects to cluster
    parallel::clusterExport(cl, c("start_samples", "source_spec", "target_spec",
                                   "y", "source_lower", "source_upper",
                                   "target_bounds", "target_anchors",
                                   "discrepancy_fn"),
                            envir = environment())
    tested_points <- parallel::parLapply(cl, seq_len(n_starts), eval_single_start)
  } else {
    tested_points <- vector("list", n_starts)
    best_so_far <- 0
    prog <- create_timed_progress(n_starts, show = progress, label = label)

    for (i in seq_len(n_starts)) {
      tested_points[[i]] <- eval_single_start(i)

      if (tested_points[[i]]$discrepancy > best_so_far) {
        best_so_far <- tested_points[[i]]$discrepancy
      }

      prog$update(i)

      # Early exit if we found a clear counterexample
      if (best_so_far > tol * 10) {
        if (verbose) prog$message(sprintf("  Found counterexample at iteration %d", i))
        tested_points <- tested_points[seq_len(i)]
        prog$close()
        break
      }

      if (verbose && i %% 10 == 0) {
        prog$message(sprintf("  %d/%d starts, max discrepancy: %.2e", i, n_starts, best_so_far))
      }
    }
    if (i == n_starts) prog$close()
  }

  # Find best result
  discrepancies <- vapply(tested_points, function(pt) pt$discrepancy, numeric(1))
  best_idx <- which.max(discrepancies)
  best_discrepancy <- discrepancies[best_idx]
  best_par <- tested_points[[best_idx]]$par

  # Build evidence data frame
  evidence <- do.call(rbind, lapply(tested_points, function(pt) {
    df <- as.data.frame(as.list(pt$par))
    df$discrepancy <- pt$discrepancy
    df
  }))

  list(
    max_discrepancy = best_discrepancy,
    worst_par = best_par,
    evidence = evidence,
    n_tested = length(tested_points)
  )
}
