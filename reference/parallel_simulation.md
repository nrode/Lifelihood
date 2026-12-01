# Assess estimation quality by simulation

Runs a parametric bootstrap. For each seed,
[`simulate_life_history()`](https://nrode.github.io/Lifelihood/reference/simulate_life_history.md)
simulates a dataset from the fitted model and
[`lifelihood()`](https://nrode.github.io/Lifelihood/reference/lifelihood.md)
refits the same model. Each original coefficient serves as the reference
value for that effect.

## Usage

``` r
parallel_simulation(
  results,
  parallel_seeds,
  visits = NULL,
  estimator_properties = FALSE,
  n_fit = 3
)
```

## Arguments

- results:

  A fitted `lifelihoodResults` object from
  [`lifelihood()`](https://nrode.github.io/Lifelihood/reference/lifelihood.md).
  Group-by-group fits and fits with `matclutch = TRUE` are unsupported.

- parallel_seeds:

  A non-empty vector of integers. Each seed controls both simulation and
  refitting for one replicate.

- visits:

  Optional visit schedule, as documented in
  [`simulate_life_history()`](https://nrode.github.io/Lifelihood/reference/simulate_life_history.md).
  With `NULL` (the default), simulated event ages are rounded outward to
  integer bounds for fitting.

- estimator_properties:

  Logical. Whether to compute estimator properties in addition to the
  simulated estimates.

- n_fit:

  Number of optimization runs per simulated dataset. Defaults to 3.

## Value

With `estimator_properties = FALSE`, a data frame with one row per
effect and one column per seed. With `TRUE`, a list containing this data
frame as `estimated_effects` and named vectors for `bias` (mean estimate
minus original estimate), `mse` (mean squared error), and `variance`
(mean squared deviation from the mean simulated estimate).

If the original fit requested MCMC or standard errors, the list also
contains `mcmc_ci_coverage` or `se_ci_coverage`, respectively. Coverage
is the proportion of available refit intervals that contain the original
estimate, or `NA` when no interval is available for that effect. MCMC
coverage uses the original fit's quantile probabilities. Standard-error
coverage uses 95% normal intervals.
