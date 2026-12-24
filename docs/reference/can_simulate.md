# Check if model_spec can simulate

Check if model_spec can simulate

## Usage

``` r
can_simulate(spec)
```

## Arguments

- spec:

  A `model_spec` object

## Value

`TRUE` if `spec` is a `model_spec` with a simulation function, otherwise
`FALSE`

## Examples

``` r
can_simulate(model_spec_normal())
```
