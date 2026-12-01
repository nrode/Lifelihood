# Simulate from a fitted model and refit it on the simulated data

Simulate from a fitted model and refit it on the simulated data

## Usage

``` r
compare_simulation_with_model(results, seed, visits, n_fit, MCMC, se.fit)
```

## Arguments

- results:

  A fitted `lifelihoodResults` object.

- seed:

  Integer seed for simulation and refitting.

- visits:

  Optional visit schedule used to censor the simulated events.

- n_fit:

  Number of optimization runs per simulated dataset.

- MCMC, se.fit:

  Settings passed to
  [`lifelihood()`](https://nrode.github.io/Lifelihood/reference/lifelihood.md)
  to obtain intervals.

## Value

A fitted `lifelihoodResults` object for the simulated dataset.
