# Instruction for LLMs when working on lifelihood

`lifelihood` is an R package and a class of continuous time multi-event
models which provide the joined likelihood of all the events in an
individual life-history (time of maturity, reproductive events, death).

## Development

- Github issues live here: <https://github.com/nrode/Lifelihood/issues>
- Browse relevant github issues for more information
- Ask for more information if you don’t have all required details
- Do not try to compile entire project unless asked to
- Use Air (`air format . --check`) and Jarl (`jarl check .`) to check
  for code quality
- Always use devtools and never pkgdown or testthat
- Never manually updates \*.rd files, always use
  [`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
- Use
  [`devtools::load_all()`](https://devtools.r-lib.org/reference/load_all.html)
  for loading latest version
- Use
  [`devtools::test()`](https://devtools.r-lib.org/reference/test.html)
  for testing
- Since testing suite takes a lot of time, only test relevant files
  unless it’s necessary
- Do not make changes other than the one asked. If you find issues in
  code, mention them as the end of your task and summarize what is wrong
  and could we possibly fix it.

## Usage

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`lifelihood`](https://nrode.github.io/Lifelihood/)`)`\
\
`df`` ``<-`` ``fakesample`\
[`head`](https://rdrr.io/r/utils/head.html)`(``df``)`\
`df``$``type`` ``<-`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``df``$``type``)`\
`df``$``geno`` ``<-`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``df``$``geno``)`\
\
`clutchs`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`  ``"clutch_start1"``, ``"clutch_end1"``, ``"clutch_size1"``,`\
`  ``"clutch_start2"``, ``"clutch_end2"``, ``"clutch_size2"`\
`)`\
\
`dataLFH`` ``<-`` `[`as_lifelihoodData`](https://nrode.github.io/Lifelihood/reference/as_lifelihoodData.md)`(`\
`  df ``=`` ``df``,`\
`  sex ``=`` ``"sex"``,`\
`  matclutch ``=`` ``FALSE``,`\
`  sex_start ``=`` ``"sex_start"``,`\
`  sex_end ``=`` ``"sex_end"``,`\
`  maturity_start ``=`` ``"mat_start"``,`\
`  maturity_end ``=`` ``"mat_end"``,`\
`  clutchs ``=`` ``clutchs``,`\
`  mortality_start ``=`` ``"death_start"``,`\
`  mortality_end ``=`` ``"death_end"``,`\
`  covariates ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"geno"``, ``"type"``)``,`\
`  dist ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``mortality ``=`` ``"gam"``, maturity ``=`` ``"lgn"``, reproduction ``=`` ``"wei"``)`\
`)`\
\
`results`` ``<-`` `[`lifelihood`](https://nrode.github.io/Lifelihood/reference/lifelihood.md)`(`\
`  lifelihoodData ``=`` ``dataLFH``,`\
`  path_config ``=`` `[`system.file`](https://rdrr.io/r/base/system.file.html)`(``"configs/config.yaml"``, package ``=`` ``"lifelihood"``)``,`\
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
`#> ======================`\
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
`#> -30491.6`\
\
[`prediction`](https://nrode.github.io/Lifelihood/reference/prediction.md)`(``results``, ``"expt_death"``, type ``=`` ``"response"``)`` ``|>`` `[`head`](https://rdrr.io/r/utils/head.html)`(``)`\
`#> 92.88023 92.88023 92.88023 92.88023 92.88023 92.88023`\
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
