# Add simulation function to model_spec

Attach a data-generating function to an existing model_spec, replacing
the one it has. This enables the
[`simulate()`](https://rdrr.io/r/stats/simulate.html) method for
parametric bootstrap and power analysis. The `model_spec_*()` helpers
for standard distributions come with a simulator, and
[`model_spec()`](https://gcol33.github.io/degen/reference/model_spec.md)
accepts one as `simulate_fn`.

## Usage

``` r
add_simulator(spec, simulate_fn)
```

## Arguments

- spec:

  A `model_spec` object

- simulate_fn:

  A function with signature `function(n, ...)` where `...` are the model
  parameters. Should return a numeric vector of length `n`.

## Value

A modified `model_spec` with simulation capability

## Examples

``` r
spec <- model_spec(
  loglik_fn = function(y, rate) sum(dexp(y, rate, log = TRUE)),
  par_names = "rate",
  par_bounds = list(rate = c(1e-6, Inf))
)
spec <- add_simulator(spec, function(n, rate) rexp(n, rate))
simulate(spec, n = 10, par = c(rate = 2))
```
