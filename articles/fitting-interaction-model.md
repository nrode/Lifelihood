# Fit interaction model using `group_by_group = TRUE`

## Create a `lifelihoodData` object

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`lifelihood`](https://nrode.github.io/Lifelihood/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`tidyverse`](https://tidyverse.tidyverse.org)`)`\
`#> ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──`\
`#> ✔ dplyr     1.2.1     ✔ readr     2.2.0`\
`#> ✔ forcats   1.0.1     ✔ stringr   1.6.0`\
`#> ✔ ggplot2   4.0.4     ✔ tibble    3.3.1`\
`#> ✔ lubridate 1.9.5     ✔ tidyr     1.3.2`\
`#> ✔ purrr     1.2.2     `\
`#> ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──`\
`#> ✖ dplyr::filter() masks stats::filter()`\
`#> ✖ dplyr::lag()    masks stats::lag()`\
`#> ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors`\
\
`df`` ``<-`` ``datapierrick`` ``|>`\
`  `[`as_tibble`](https://tibble.tidyverse.org/reference/as_tibble.html)`(``)`` ``|>`\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`    par ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``par``)``,`\
`    geno ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``geno``)``,`\
`    spore ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``spore``)`\
`  ``)`\
\
`clutchs`` ``<-`` `[`generate_clutch_vector`](https://nrode.github.io/Lifelihood/reference/generate_clutch_vector.md)`(``28``)`\
\
`lifelihoodData`` ``<-`` `[`as_lifelihoodData`](https://nrode.github.io/Lifelihood/reference/as_lifelihoodData.md)`(`\
`  df ``=`` ``df``,`\
`  matclutch ``=`` ``FALSE``,`\
`  sex ``=`` ``"sex"``,`\
`  sex_start ``=`` ``"sex_start"``,`\
`  sex_end ``=`` ``"sex_end"``,`\
`  maturity_start ``=`` ``"maturity_start"``,`\
`  maturity_end ``=`` ``"maturity_end"``,`\
`  clutchs ``=`` ``clutchs``,`\
`  mortality_start ``=`` ``"mortality_start"``,`\
`  mortality_end ``=`` ``"mortality_end"``,`\
`  covariates ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"par"``, ``"geno"``)``,`\
`  dist ``=`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``mortality ``=`` ``"wei"``, maturity ``=`` ``"gam"``, reproduction ``=`` ``"lgn"``)`\
`)`\
\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``42``)`

## Difference between default and interaction models

- Default model

\
`time_default`` ``<-`` `[`system.time`](https://rdrr.io/r/base/system.time.html)`(``{`\
`  ``results_default`` ``<-`` `[`lifelihood`](https://nrode.github.io/Lifelihood/reference/lifelihood.md)`(`\
`    ``lifelihoodData``,`\
`    config ``=`` `[`use_test_config`](https://nrode.github.io/Lifelihood/reference/use_test_config.md)`(``"config_gbg"``)``,`\
`    group_by_group ``=`` ``FALSE`` ``# Default value`\
`  ``)`\
`}``)`\
`time_default`\
`#>    user  system elapsed `\
`#>   9.034   0.069   9.393`

- Interaction model using the `group_by_group` argument (which defaults
  to `FALSE`)

\
`time_gbg`` ``<-`` `[`system.time`](https://rdrr.io/r/base/system.time.html)`(``{`\
`  ``results_gbg`` ``<-`` `[`lifelihood`](https://nrode.github.io/Lifelihood/reference/lifelihood.md)`(`\
`    ``lifelihoodData``,`\
`    config ``=`` `[`use_test_config`](https://nrode.github.io/Lifelihood/reference/use_test_config.md)`(``"config_gbg"``)``,`\
`    group_by_group ``=`` ``TRUE`\
`  ``)`\
`}``)`\
`time_gbg`\
`#>    user  system elapsed `\
`#>   0.627   0.038   0.736`

Fitting the interaction model with `group_by_group = TRUE` is faster
than fitting the default model.

- Comparison

\
`results_default``$``likelihood`\
`#> [1] -2458.396`\
`results_gbg``$``likelihood`\
`#> [1] -2455.379`

The log-likelihood is also higher with `group_by_group = TRUE`,
indicating better convergence toward the maximum log-likelihood.
