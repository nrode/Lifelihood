# lifelihood

`lifelihood` is an R package for continuous-time, multi-event models
that provide the joint likelihood of all events in an individual’s life
history (maturity, reproduction, and death).

[Documentation](https://nrode.github.io/Lifelihood/)

It requires R 4.1.0 or later and works on:

- macOS (arm64 and x86)
- Linux (arm64 and x86)
- Windows (x86)

\

## Installation

\
`pak``::`[`pak`](https://pak.r-lib.org/reference/pak.html)`(``"nrode/Lifelihood"``)`

\

## Quick start

`dist` is a data frame with columns `mortality`, `maturity`, and
`reproduction`. Each row specifies one model; the example below fits a
single model.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`lifelihood`](https://nrode.github.io/Lifelihood/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`\
\
`df`` ``<-`` ``datadaphnia`` ``|>`\
`  `[`as_tibble`](https://tibble.tidyverse.org/reference/as_tibble.html)`(``)`` ``|>`\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`    par ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``par``)``,`\
`    geno ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``geno``)``,`\
`    spore ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``spore``)`\
`  ``)`\
\
`clutchs`` ``<-`` `[`generate_clutch_vector`](https://nrode.github.io/Lifelihood/reference/generate_clutch_vector.md)`(``28``)`\
\
`dataLFH`` ``<-`` `[`as_lifelihoodData`](https://nrode.github.io/Lifelihood/reference/as_lifelihoodData.md)`(`\
`  df ``=`` ``df``,`\
`  matclutch ``=`` ``FALSE``,`\
`  sex ``=`` ``"sex"``,`\
`  sex_start ``=`` ``"sex_start"``,`\
`  sex_end ``=`` ``"sex_end"``,`\
`  maturity_start ``=`` ``"mat_start"``,`\
`  maturity_end ``=`` ``"mat_end"``,`\
`  clutchs ``=`` ``clutchs``,`\
`  mortality_start ``=`` ``"death_start"``,`\
`  mortality_end ``=`` ``"death_end"``,`\
`  covariates ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"geno"``, ``"par"``)``,`\
`  dist ``=`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``mortality ``=`` ``"gam"``, maturity ``=`` ``"lgn"``, reproduction ``=`` ``"wei"``)`\
`)`\
\
`results`` ``<-`` `[`lifelihood`](https://nrode.github.io/Lifelihood/reference/lifelihood.md)`(`\
`  lifelihoodData ``=`` ``dataLFH``,`\
`  config ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    mortality ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``expt_death ``=`` ``"geno + par"``, survival_param2 ``=`` ``1``)``,`\
`    maturity ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``expt_maturity ``=`` ``"geno + par"``, maturity_param2 ``=`` ``1``)``,`\
`    reproduction ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``expt_reproduction ``=`` ``"geno"``, reproduction_param2 ``=`` ``1``)`\
`  ``)``,`\
`  seeds ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``2``, ``3``, ``4``)`\
`)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``results``)`\
`#> === LIFELIHOOD RESULTS ===`\
`#>`\
`#> Sample size: 550`\
`#>`\
`#> --- Model Fit ---`\
`#> Log-likelihood:  -30491.599`\
`#> AIC:             61019.2`\
`#> BIC:             61096.8`\
`#>`\
`#> --- Key Parameters ---`\
`#>`\
`#> Mortality:`\
`#>   expt_death (Intercept)    -0.912 (0.000)`\
`#>   expt_death eff_expt_death_par_1 -0.455 (0.000)`\
`#>   expt_death eff_expt_death_par_2 0.121 (0.000)`\
`#>   expt_death eff_expt_death_spore_1 -0.373 (0.000)`\
`#>   expt_death eff_expt_death_spore_2 -0.303 (0.000)`\
`#>   expt_death eff_expt_death_spore_3 -0.927 (0.000)`\
`#>   survival_param2 (Intercept) -0.480 (0.000)`\
`#>`\
`#> Maturity:`\
`#>   expt_maturity (Intercept) -1.527 (0.000)`\
`#>   expt_maturity eff_expt_maturity_par_1 0.134 (0.000)`\
`#>   expt_maturity eff_expt_maturity_par_2 0.074 (0.000)`\
`#>   maturity_param2 (Intercept) -5.900 (0.000)`\
`#>`\
`#> Reproduction:`\
`#>   expt_reproduction (Intercept) -1.780 (0.000)`\
`#>   expt_reproduction eff_expt_reproduction_par_1 -1.742 (0.000)`\
`#>   expt_reproduction eff_expt_reproduction_par_2 -1.166 (0.000)`\
`#>   reproduction_param2 (Intercept) -7.517 (0.000)`\
`#>   reproduction_param2 eff_reproduction_param2_par_1 0.222 (0.000)`\
`#>   reproduction_param2 eff_reproduction_param2_par_2 0.776 (0.000)`\
`#>   n_offspring (Intercept)   -2.543 (0.000)`\
`#>`\
`#> --- Convergence ---`\
`#> All parameters within bounds`\
`#>`\
`#> ======================`

## Fit multiple models

\
`dataLFH``$``dist`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`  mortality ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"wei"``, ``"exp"``)``,`\
`  maturity ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"gam"``, ``"exp"``)``,`\
`  reproduction ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"lgn"``, ``"exp"``)`\
`)`\
\
`results_multiple`` ``<-`` `[`lifelihood`](https://nrode.github.io/Lifelihood/reference/lifelihood.md)`(`\
`  lifelihoodData ``=`` ``dataLFH``,`\
`  config ``=`` ``results``$``config``,`\
`  n_fit ``=`` ``2`\
`)`\
`comparison`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``results_multiple``$``all_models``)`\
`best_aicc`` ``<-`` ``results_multiple``$``all_models``[[``comparison``$``fit``[``1``]``]``]`

`n_fit` replicates are run for each row, so this example fits four
models in total. Leave `seeds = NULL` when `n_fit > 1`. In a batch,
second parameters are automatically disabled for exponential events.
Each model uses its own default parameter boundaries; supplied custom
boundaries apply to all models.

The returned result has the highest log-likelihood. `all_models` retains
every fit, and its summary compares them by AICc. Each fit stores its
own distributions for prediction, simulation, and goodness-of-fit. See
the [first-model
vignette](https://nrode.github.io/Lifelihood/articles/fitting-your-first-model-in-lifelihood.html)
for more details.

## Goodness of fit

\
[`coeff`](https://nrode.github.io/Lifelihood/reference/coef.md)`(``results``, ``"expt_death"``)`\
`#> int_expt_death  eff_expt_death_par_1  eff_expt_death_par_2  eff_expt_death_spore_1  eff_expt_death_spore_2  eff_expt_death_spore_3`\
`#> -0.9116360      -0.4551437            0.1214695             -0.3729372              -0.3028974              -0.9274529`\
\
[`AIC`](https://rdrr.io/r/stats/AIC.html)`(``results``)`\
`#> 61019.2`\
\
[`BIC`](https://rdrr.io/r/stats/AIC.html)`(``results``)`\
`#> 61096.78`\
\
[`logLik`](https://rdrr.io/r/stats/logLik.html)`(``results``)`\
`#> -30491.6`

## Prediction

\
[`prediction`](https://nrode.github.io/Lifelihood/reference/prediction.md)`(``results``, ``"expt_death"``, type ``=`` ``"response"``)`` ``|>`` `[`head`](https://rdrr.io/r/utils/head.html)`(``)`\
`#> 92.88023 92.88023 92.88023 92.88023 92.88023 92.88023`

## Visualization

\
[`plot_fitted_event_rate`](https://nrode.github.io/Lifelihood/reference/plot_event_rate.md)`(`\
`  ``results``,`\
`  interval_width ``=`` ``2``,`\
`  event ``=`` ``"mortality"``,`\
`  use_facet ``=`` ``TRUE``,`\
`  groupby ``=`` ``"par"``,`\
`  xlab ``=`` ``"Age (days)"``,`\
`  ylab ``=`` ``"Fitted Mortality Rate"``,`\
`)`

![](img/example-1.png)

\
\

Learn more and find more examples in the
[documentation](https://nrode.github.io/Lifelihood/).
