# Compare likelihood surfaces between two models

Test whether two model specifications are observationally equivalent by
comparing their likelihood surfaces. For each parameter configuration of
model A, the algorithm searches for a configuration of model B that
produces the same likelihood.

## Usage

``` r
compare_surfaces(
  pair,
  y,
  n_points = 100,
  method = c("grid", "optimization"),
  tol = 1e-06,
  verbose = FALSE,
  progress = interactive(),
  cl = NULL
)
```

## Arguments

- pair:

  An `equivalence_pair` object

- y:

  Numeric vector of observed data

- n_points:

  Number of parameter points to sample, a positive whole number (default
  100)

- method:

  Comparison method: "grid" samples parameter space, "optimization"
  searches for counterexamples

- tol:

  Tolerance for likelihood equality (default 1e-6)

- verbose:

  Logical; print progress information

- progress:

  Logical; show progress bar with ETA (default TRUE in interactive
  sessions). Set to FALSE to suppress progress output.

- cl:

  Optional parallel cluster from
  [`setup_cluster()`](https://gcol33.github.io/degen/reference/setup_cluster.md).
  If provided, grid points are evaluated in parallel.

## Value

An S3 object of class `surface_comparison` containing:

- equivalent:

  Logical; overall equivalence conclusion

- max_discrepancy:

  Maximum likelihood discrepancy found

- n_tested:

  Number of parameter points tested

- evidence:

  Data frame of tested points and discrepancies

- tol:

  Tolerance used

- method:

  Method used

## Details

The comparison is performed in both directions (A to B and B to A) to
ensure the equivalence relation is symmetric.

Besides the `n_points` sampled configurations, each direction tests the
configurations with the lowest and the highest log-likelihood found for
the source model, so a model that reaches log-likelihood values the
other cannot reach is detected whichever points are sampled.

A discrepancy is the absolute difference between the two log-likelihood
values. A difference within floating-point rounding of the value itself
(four times the machine epsilon, relative) is reported as zero, which
matters only where the log-likelihood is very large in magnitude.

Note that this provides numerical evidence, not mathematical proof. A
conclusion of equivalence means no counterexample was found within the
tested region of parameter space.

## Examples

``` r
# Compare exponential and gamma(shape=1) - these are equivalent
exp_spec <- model_spec(
  loglik_fn = function(y, lambda) sum(dexp(y, rate = lambda, log = TRUE)),
  par_names = "lambda",
  par_bounds = list(lambda = c(1e-6, Inf)),
  name = "Exponential"
)

gamma_spec <- model_spec(
  loglik_fn = function(y, rate) {
    sum(dgamma(y, shape = 1, rate = rate, log = TRUE))
  },
  par_names = "rate",
  par_bounds = list(rate = c(1e-6, Inf)),
  name = "Gamma(1)"
)

pair <- equivalence_pair(exp_spec, gamma_spec)
set.seed(123)
y <- rexp(100, rate = 2)
result <- compare_surfaces(pair, y, n_points = 20)
print(result)
```
