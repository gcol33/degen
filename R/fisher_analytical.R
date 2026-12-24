# Analytical Fisher information for standard distributions
#
# These functions compute Fisher information using closed-form expressions
# rather than numerical differentiation, providing faster and more accurate
# results for common distributions.

#' Compute analytical Fisher information
#'
#' For standard distributions, compute the Fisher information matrix using
#' known closed-form expressions. Falls back to numerical computation, with a
#' message, for unknown distributions and for specs whose parameters the closed
#' form does not cover (for example a normal model with known sd).
#'
#' @param spec A `model_spec` object
#' @param y Numeric vector of observed data
#' @param par Named numeric vector of parameter values
#' @param distribution Optional distribution name. If NULL, attempts to detect
#'   from spec$name. Supported: "normal", "exponential", "poisson", "gamma",
#'   "binomial", "beta", "lognormal"
#'
#' @return A `fisher_info` object
#' @export
#'
#' @examples
#' spec <- model_spec_normal()
#' y <- rnorm(100, mean = 5, sd = 2)
#' info <- fisher_analytical(spec, y, c(mu = 5, sigma = 2), distribution = "normal")
#' print(info)
fisher_analytical <- function(spec, y, par, distribution = NULL) {
  if (!is_model_spec(spec)) {
    stop("`spec` must be a model_spec object", call. = FALSE)
  }
  check_numeric(y, "y")

  n <- length(y)

  # Try to detect distribution from name
  if (is.null(distribution) && !is.null(spec$name)) {
    distribution <- detect_distribution(spec$name)
  }

  if (is.null(distribution)) {
    message("Distribution not recognized. Falling back to numerical computation.")
    return(fisher_information(spec, y, par, type = "observed"))
  }

  info_matrix <- closed_form_fisher(spec, par, n, tolower(distribution))

  if (is.null(info_matrix)) {
    message(sprintf(
      "No analytical formula for '%s' with parameter(s) %s. Using numerical.",
      distribution, paste(spec$par_names, collapse = ", ")
    ))
    return(fisher_information(spec, y, par, type = "observed"))
  }

  # Build fisher_info object
  rownames(info_matrix) <- spec$par_names
  colnames(info_matrix) <- spec$par_names

  eig <- eigen(info_matrix, symmetric = TRUE)

  eig_abs <- abs(eig$values)
  condition <- if (min(eig_abs) > .Machine$double.eps) {
    max(eig_abs) / min(eig_abs)
  } else {
    Inf
  }

  rank_tol <- max(dim(info_matrix)) * max(eig_abs) * sqrt(.Machine$double.eps)
  rank <- sum(eig_abs > rank_tol)

  structure(
    list(
      matrix = info_matrix,
      eigenvalues = eig$values,
      eigenvectors = eig$vectors,
      condition = condition,
      rank = rank,
      n_par = length(par),
      par = par,
      par_names = spec$par_names,
      n_obs = n,
      type = "analytical"
    ),
    class = "fisher_info"
  )
}

#' Number of trials per observation of a binomial model
#'
#' Specs built by `model_spec_binomial()` record their number of trials;
#' any other spec is treated as Bernoulli (one trial).
#'
#' @param spec A model_spec object
#'
#' @return Numeric scalar
#' @noRd
binomial_trials <- function(spec) {
  if (is.null(spec$size)) 1 else spec$size
}
