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

With `estimator_properties = FALSE`, a data frame of simulated estimates
with one row per effect and one column per seed, named `sim_1`, `sim_2`
and so on. Row names are the effect names.

With `estimator_properties = TRUE`, a list of two data frames:
`estimated_effects`, exactly as described above, and
`estimator_properties`, which has one row per effect in the same order
and the following columns:

- `expected`: the original fitted coefficient, used as the reference
  value for that effect.

- `bias`: mean simulated estimate minus `expected`.

- `mse`: mean squared difference between the simulated estimates and
  `expected`.

- `variance`: sample variance of the simulated estimates, using the
  `n - 1` denominator.

- `mcmc_ci_coverage`: present only when the original fit used
  `MCMC > 0`.

- `se_ci_coverage`: present only when the original fit used
  `se.fit = TRUE`.

- `relative_bias`: `bias` divided by `abs(expected)`, with non-finite
  values replaced by `NA`, which happens when `expected` is zero.

Both coverage columns hold the proportion of simulated estimates falling
inside the original fit's confidence interval for that effect, or `NA`
when that interval is unavailable. `mcmc_ci_coverage` uses the original
fit's MCMC interval, at the quantile probabilities that fit requested.
`se_ci_coverage` uses the original estimate plus or minus 1.96 standard
errors. Note that this is the proportion of estimates covered by one
fixed interval, not the usual simulation-study coverage of a reference
value by each replicate's own interval.
