# Plot estimator properties

Displays the distribution of simulated estimation errors, together with
empirical confidence interval coverage. Each small point is one
simulated dataset, the violin summarises their distribution, and the
white point marks their mean, which is the estimator bias. The spread of
the cloud is the precision of the estimator.

The violin is only meaningful with enough replicates. With fewer than
roughly 20 seeds in
[`parallel_simulation()`](https://nrode.github.io/Lifelihood/reference/parallel_simulation.md),
read the individual points rather than the shape.

## Usage

``` r
plot_estimator_properties(
  simulation,
  relative = TRUE,
  coverage = c("auto", "mcmc", "se", "none")
)
```

## Arguments

- simulation:

  Output of
  [`parallel_simulation()`](https://nrode.github.io/Lifelihood/reference/parallel_simulation.md)
  with `estimator_properties = TRUE`.

- relative:

  Logical. Whether to scale errors by the absolute value of the
  reference coefficient.

- coverage:

  Confidence interval method used for the coverage labels. `"auto"` (the
  default) uses MCMC coverage when available, then standard error
  coverage, then `"none"`.

## Value

A `ggplot` object.
