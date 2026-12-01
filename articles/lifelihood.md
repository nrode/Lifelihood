# Overview of all features in `lifelihood`

### Load lifelihood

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
`#> ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors`

### Data preparation

\
`df`` ``<-`` ``datapierrick`` ``|>`\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`    geno ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``geno``)``,`\
`    par ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``par``)``,`\
`    spore ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``spore``)`\
`  ``)`\
\
`clutchs`` ``<-`` `[`generate_clutch_vector`](https://nrode.github.io/Lifelihood/reference/generate_clutch_vector.md)`(``28``)`\
`df`` ``|>`` `[`head`](https://rdrr.io/r/utils/head.html)`(``)`\
`#>   par geno spore sex_start sex_end sex maturity_start maturity_end mat`\
`#> 1   0    0     0        13    1000   0             12           13   6`\
`#> 2   0    0     0        13    1000   0             12           13   3`\
`#> 3   0    0     0        15    1000   0             14           15   1`\
`#> 4   0    0     0        14    1000   0             13           14   6`\
`#> 5   0    0     0        19    1000   0             18           19   2`\
`#> 6   0    0     0        12    1000   0             11           12   1`\
`#>   clutch_start_1 clutch_end_1 clutch_size_1 clutch_start_2 clutch_end_2`\
`#> 1             20           21             3             23           24`\
`#> 2             19           20             5             23           24`\
`#> 3             18           19             5             22           23`\
`#> 4             20           21             7             24           25`\
`#> 5             21           22             9             25           26`\
`#> 6             18           19             6             23           24`\
`#>   clutch_size_2 clutch_start_3 clutch_end_3 clutch_size_3 clutch_start_4`\
`#> 1             9             26           27             3             30`\
`#> 2             6             27           28             3             31`\
`#> 3            10             25           26             5             29`\
`#> 4             6             27           28             5             31`\
`#> 5             6             29           30             6             33`\
`#> 6             6             26           27             4             30`\
`#>   clutch_end_4 clutch_size_4 clutch_start_5 clutch_end_5 clutch_size_5`\
`#> 1           31             2             33           34             8`\
`#> 2           32             6             35           36             9`\
`#> 3           30             5             33           34             6`\
`#> 4           32             8             35           36             8`\
`#> 5           34             6             38           39             3`\
`#> 6           31             4             34           35             5`\
`#>   clutch_start_6 clutch_end_6 clutch_size_6 clutch_start_7 clutch_end_7`\
`#> 1             37           38             5             41           42`\
`#> 2             39           40             9             43           44`\
`#> 3             37           38             4             41           42`\
`#> 4             39           40             7             43           44`\
`#> 5             41           42             9             45           46`\
`#> 6             38           39             8             42           43`\
`#>   clutch_size_7 clutch_start_8 clutch_end_8 clutch_size_8 clutch_start_9`\
`#> 1             5             45           46             7             48`\
`#> 2             4             47           48             7             51`\
`#> 3             8             45           46             6             49`\
`#> 4             7             47           48             8             51`\
`#> 5             6             49           50             2             54`\
`#> 6             6             46           47             7             51`\
`#>   clutch_end_9 clutch_size_9 clutch_start_10 clutch_end_10 clutch_size_10`\
`#> 1           49             3              53            54              4`\
`#> 2           52             2              56            57              3`\
`#> 3           50             3              54            55              2`\
`#> 4           52             5              57            58              3`\
`#> 5           55             3              58            59              6`\
`#> 6           52             5              56            57              4`\
`#>   clutch_start_11 clutch_end_11 clutch_size_11 clutch_start_12 clutch_end_12`\
`#> 1              58            59              3              62            63`\
`#> 2              60            61              4              65            66`\
`#> 3              57            58              4              62            63`\
`#> 4              61            62              2              65            66`\
`#> 5              65            66              1              68            69`\
`#> 6              60            61              4              65            66`\
`#>   clutch_size_12 clutch_start_13 clutch_end_13 clutch_size_13 clutch_start_14`\
`#> 1              4              67            68              3              72`\
`#> 2              3              70            71              2              74`\
`#> 3              5              66            67              3              72`\
`#> 4              3              NA            NA             NA              NA`\
`#> 5              4              73            74              2              77`\
`#> 6              2              NA            NA             NA              NA`\
`#>   clutch_end_14 clutch_size_14 clutch_start_15 clutch_end_15 clutch_size_15`\
`#> 1            73              2              77            78              2`\
`#> 2            75              7              80            81              3`\
`#> 3            73              2              76            77              5`\
`#> 4            NA             NA              NA            NA             NA`\
`#> 5            78              2              82            83              4`\
`#> 6            NA             NA              NA            NA             NA`\
`#>   clutch_start_16 clutch_end_16 clutch_size_16 clutch_start_17 clutch_end_17`\
`#> 1              82            83              2              87            88`\
`#> 2              84            85              2              90            91`\
`#> 3              NA            NA             NA              NA            NA`\
`#> 4              NA            NA             NA              NA            NA`\
`#> 5              87            88              2              93            94`\
`#> 6              NA            NA             NA              NA            NA`\
`#>   clutch_size_17 clutch_start_18 clutch_end_18 clutch_size_18 clutch_start_19`\
`#> 1              3              92            93              3              97`\
`#> 2              1              NA            NA             NA              NA`\
`#> 3             NA              NA            NA             NA              NA`\
`#> 4             NA              NA            NA             NA              NA`\
`#> 5              2              97            98              6             103`\
`#> 6             NA              NA            NA             NA              NA`\
`#>   clutch_end_19 clutch_size_19 clutch_start_20 clutch_end_20 clutch_size_20`\
`#> 1            98              3              NA            NA             NA`\
`#> 2            NA             NA              NA            NA             NA`\
`#> 3            NA             NA              NA            NA             NA`\
`#> 4            NA             NA              NA            NA             NA`\
`#> 5           104              3             124           125              4`\
`#> 6            NA             NA              NA            NA             NA`\
`#>   clutch_start_21 clutch_end_21 clutch_size_21 clutch_start_22 clutch_end_22`\
`#> 1              NA            NA             NA              NA            NA`\
`#> 2              NA            NA             NA              NA            NA`\
`#> 3              NA            NA             NA              NA            NA`\
`#> 4              NA            NA             NA              NA            NA`\
`#> 5             128           129              4              NA            NA`\
`#> 6              NA            NA             NA              NA            NA`\
`#>   clutch_size_22 clutch_start_23 clutch_end_23 clutch_size_23 clutch_start_24`\
`#> 1             NA              NA            NA             NA              NA`\
`#> 2             NA              NA            NA             NA              NA`\
`#> 3             NA              NA            NA             NA              NA`\
`#> 4             NA              NA            NA             NA              NA`\
`#> 5             NA              NA            NA             NA              NA`\
`#> 6             NA              NA            NA             NA              NA`\
`#>   clutch_end_24 clutch_size_24 clutch_start_25 clutch_end_25 clutch_size_25`\
`#> 1            NA             NA              NA            NA             NA`\
`#> 2            NA             NA              NA            NA             NA`\
`#> 3            NA             NA              NA            NA             NA`\
`#> 4            NA             NA              NA            NA             NA`\
`#> 5            NA             NA              NA            NA             NA`\
`#> 6            NA             NA              NA            NA             NA`\
`#>   clutch_start_26 clutch_end_26 clutch_size_26 clutch_start_27 clutch_end_27`\
`#> 1              NA            NA             NA              NA            NA`\
`#> 2              NA            NA             NA              NA            NA`\
`#> 3              NA            NA             NA              NA            NA`\
`#> 4              NA            NA             NA              NA            NA`\
`#> 5              NA            NA             NA              NA            NA`\
`#> 6              NA            NA             NA              NA            NA`\
`#>   clutch_size_27 clutch_start_28 clutch_end_28 clutch_size_28 mortality_start`\
`#> 1             NA              NA            NA             NA             102`\
`#> 2             NA              NA            NA             NA              95`\
`#> 3             NA              NA            NA             NA              78`\
`#> 4             NA              NA            NA             NA              66`\
`#> 5             NA              NA            NA             NA             135`\
`#> 6             NA              NA            NA             NA              74`\
`#>   mortality_end`\
`#> 1           103`\
`#> 2            96`\
`#> 3            79`\
`#> 4            67`\
`#> 5           136`\
`#> 6            75`

### Create a lifelihood data object

\
`dataLFH`` ``<-`` `[`as_lifelihoodData`](https://nrode.github.io/Lifelihood/reference/as_lifelihoodData.md)`(`\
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
`  covariates ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"par"``, ``"spore"``)``,`\
`  dist ``=`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``mortality ``=`` ``"wei"``, maturity ``=`` ``"lgn"``, reproduction ``=`` ``"wei"``)`\
`)`

### Estimation

\
`config`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`  mortality ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``expt_death ``=`` ``"par"``, survival_param2 ``=`` ``1``, ratio_expt_death ``=`` ``1``)``,`\
`  maturity ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``expt_maturity ``=`` ``1``, maturity_param2 ``=`` ``1``)``,`\
`  reproduction ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    expt_reproduction ``=`` ``1``,`\
`    reproduction_param2 ``=`` ``1``,`\
`    n_offspring ``=`` ``1`\
`  ``)`\
`)`\
\
`results`` ``<-`` ``dataLFH`` ``|>`\
`  `[`lifelihood`](https://nrode.github.io/Lifelihood/reference/lifelihood.md)`(``config ``=`` ``config``)`

### AIC & BIC

\
[`AIC`](https://rdrr.io/r/stats/AIC.html)`(``results``)`\
`#> [1] 64971.16`\
[`BIC`](https://rdrr.io/r/stats/AIC.html)`(``results``)`\
`#> [1] 65014.26`

### Summary results

\
[`coef`](https://nrode.github.io/Lifelihood/reference/coef.md)`(``results``)`\
`#>          int_expt_death    eff_expt_death_par_1    eff_expt_death_par_2 `\
`#>              -0.9148435              -2.3752133              -2.4116416 `\
`#>     int_survival_param2    int_ratio_expt_death       int_expt_maturity `\
`#>              -4.9124824              -3.0963164              -1.4006026 `\
`#>     int_maturity_param2   int_expt_reproduction int_reproduction_param2 `\
`#>              -3.3020991              -4.2602187              -5.3492796 `\
`#>         int_n_offspring `\
`#>              -2.5527641`\
[`coeff`](https://nrode.github.io/Lifelihood/reference/coef.md)`(``results``, ``"expt_death"``)`\
`#>       int_expt_death eff_expt_death_par_1 eff_expt_death_par_2 `\
`#>           -0.9148435           -2.3752133           -2.4116416`\
[`coeff`](https://nrode.github.io/Lifelihood/reference/coef.md)`(``results``, ``"survival_param2"``)`\
`#> int_survival_param2 `\
`#>           -4.912482`\
\
[`AIC`](https://rdrr.io/r/stats/AIC.html)`(``results``)`\
`#> [1] 64971.16`\
[`BIC`](https://rdrr.io/r/stats/AIC.html)`(``results``)`\
`#> [1] 65014.26`\
\
[`logLik`](https://rdrr.io/r/stats/logLik.html)`(``results``)`\
`#> [1] -32475.58`

### Prediction on new data

\
`newdata`` ``<-`` `[`tibble`](https://tibble.tidyverse.org/reference/tibble.html)`(`\
`  par ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``1``, ``2``, ``0``, ``1``, ``2``, ``1``)``,`\
`  spore ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``1``, ``2``, ``1``, ``0``, ``1``, ``1``)`\
`)`` ``|>`\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`    par ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``par``)``,`\
`    spore ``=`` `[`as.factor`](https://rdrr.io/r/base/factor.html)`(``spore``)`\
`  ``)`\
\
[`prediction`](https://nrode.github.io/Lifelihood/reference/prediction.md)`(``results``, ``"expt_death"``, newdata ``=`` ``newdata``)`\
`#> [1] -0.9148435 -3.2900568 -3.3264851 -0.9148435 -3.2900568 -3.3264851 -3.2900568`\
[`prediction`](https://nrode.github.io/Lifelihood/reference/prediction.md)`(``results``, ``"expt_death"``, newdata ``=`` ``newdata``, type ``=`` ``"response"``)`\
`#> numeric(0)`
