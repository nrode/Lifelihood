# Validate the probabilities of a confidence interval

Ensures that `prob` is a numeric vector of length two with strictly
increasing values in `[0, 1]`.

## Usage

``` r
validate_prob(prob)
```

## Arguments

- prob:

  Numeric vector of length two with the lower and upper probabilities of
  the confidence interval.

## Value

The validated `prob` vector.
