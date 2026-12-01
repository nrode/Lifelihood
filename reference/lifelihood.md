# Individual life history modelling

Computes the joined likelihood of all the events in an individual
life-history (time of maturity, reproductive events, death) and
estimates the parameters of the model using maximum likelihood. Each row
of `lifelihoodData$dist` is fitted independently.

## Usage

``` r
lifelihood(
  lifelihoodData,
  config = NULL,
  path_to_Lifelihood = NULL,
  n_fit = 1,
  param_bounds_df = NULL,
  group_by_group = FALSE,
  MCMC = 0,
  interval = 25,
  se.fit = FALSE,
  saveprobevent = 0,
  r = 0,
  seeds = NULL,
  ntr = 2,
  nst = 2,
  To = 50,
  Tf = 1,
  climbrate = 1,
  precision = 0.001,
  ratiomax = 10,
  tc = 20,
  tinf = 1000,
  sub_interval = 0.3,
  raise_estimation_warning = TRUE,
  delete_temp_files = TRUE,
  path_config = NULL,
  prob = c(0.025, 0.975)
)
```

## Arguments

- lifelihoodData:

  `lifelihoodData` object created with
  [`as_lifelihoodData()`](https://nrode.github.io/Lifelihood/reference/as_lifelihoodData.md).

- config:

  An existing YAML configuration file path or a named configuration
  list. Missing sections and parameters default to `"not_fitted"`. The
  same configuration is used for every model. When `dist` has multiple
  rows, second parameters are set to `"not_fitted"` for exponential
  events in each model. With a single row, a warning is raised before
  disabling a second parameter for an exponential event.

- path_to_Lifelihood:

  A character string specifying the path to the compiled Lifelihood
  program (default is `NULL`).

- n_fit:

  Number of replicates per row of `lifelihoodData$dist` to check
  convergence through consistency in log-likelihood values. The `seeds`
  argument should be `NULL` when `n_fit` \> 1.

- param_bounds_df:

  Data frame with parameter boundaries, applied to all models. If
  `NULL`, each model uses its own distribution-specific defaults.

- group_by_group:

  Boolean option to fit the full factorial model with all the
  interactions between each of the factors

- MCMC:

  Perform MCMC sampling of the parameters after convergence to estimate
  their confidence intervals.

- interval:

  TBD - Check the actual meaning

- se.fit:

  If TRUE, Lifelihood computes the standard error of each parameter
  using the variance-covariance matrix (approximated by the inverse of
  the negative of the Hessian matrix).

- saveprobevent:

  TBD - Check the actual meaning

- r:

  Reparameterize the model so that one parameter represents the
  intrinsic rate of increase.

- seeds:

  Vector of length four with seed integers used to reproduce results
  using Mersenne Twister pseudorandom number generator (same seeds =
  same results). This argument should be `NULL` (default) when `n_fit`
  \> 1. [Learn more](https://en.wikipedia.org/wiki/Random_seed).

- ntr:

  Number of temperature steps in each simulated annealing run. The
  temperature decreases from `To` to `Tf` in exactly `ntr` steps, with
  `nst` Metropolis trials at each step.

- nst:

  Simulated annealing tuning parameter. Increasing `nst` makes the
  search more thorough at each temperature, improving the chance of
  finding the global maximum but slowing the fit.

- To:

  Initial temperature for the simulated annealing

- Tf:

  Initial temperature for the simulated annealing

- climbrate:

  Initial cooling rate of the adaptive annealing schedule: scales how
  fast the temperature is lowered between annealing runs (self-adjusting
  during the fit).

- precision:

  Convergence tolerance of the final local search: fitting stops when an
  additional batch of local-search iterations improves the
  log-likelihood by less than this amount.

- ratiomax:

  Maximum multiplicative factor for clutch size in models with
  reproductive senescence.

- tc:

  Critical age (after the juvenile mortality peak) at which the survival
  model starts to be fitted.

- tinf:

  Maximum censoring time. It should be greater than the age of the
  oldest individual observed dead in the dataset.

- sub_interval:

  sub-interval used to integrate the left and right censoring dates of
  each event

- raise_estimation_warning:

  Whether or not to raise a warning when the estimate of a parameter is
  too close to its minimum or maximum bound. Default is TRUE.

- delete_temp_files:

  Indicates whether temporary files should be deleted. TRUE by default
  and recommended.

- path_config:

  Deprecated alias for `config`. A warning is raised when this argument
  is used.

- prob:

  Numeric vector of length two with the lower and upper probabilities
  used to compute the MCMC confidence interval of each parameter. Only
  used when `MCMC > 0`. Default is `c(0.025, 0.975)`, i.e. a 95%
  confidence interval.

## Value

A `lifelihoodResults` object for the fit with the highest log-likelihood
across all models and replicates. Its `dist` and `lifelihoodData$dist`
contain only the fitted model's row. Its `all_models` element retains
every fit, named `lifelihood_fit_<replicate>_<model row>`. Use
`summary(results$all_models)` to compare them by AICc and access
individual fits with `results$all_models[[i]]`. The same behavior
applies when `group_by_group = TRUE`.
