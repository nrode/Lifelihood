# Get a data frame of default parameter boundaries

Once you have created your `lifelihoodData` object with
[`as_lifelihoodData()`](https://nrode.github.io/Lifelihood/reference/as_lifelihoodData.md),
you can call the `default_bounds_df()` function to generate (and load) a
data frame with default parameter bounds. This is useful when you want
to customise these bounds and then pass this data frame to
[`lifelihood()`](https://nrode.github.io/Lifelihood/reference/lifelihood.md)
via the `param_bounds_df` argument. If you do not supply it, the
function generates a data frame with the default values.

## Usage

``` r
default_bounds_df(lifelihoodData)
```

## Arguments

- lifelihoodData:

  `lifelihoodData` object created with
  [`as_lifelihoodData()`](https://nrode.github.io/Lifelihood/reference/as_lifelihoodData.md).
  Its `dist` must contain one row. To customise bounds for a particular
  model, first subset `lifelihoodData$dist` to that row with
  `drop = FALSE`.

## Value

A data frame with the default parameter boundaries.

## Examples

``` r
library(lifelihood)
library(tidyverse)
#> ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
#> ✔ dplyr     1.2.1     ✔ readr     2.2.0
#> ✔ forcats   1.0.1     ✔ stringr   1.6.0
#> ✔ ggplot2   4.0.4     ✔ tibble    3.3.1
#> ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
#> ✔ purrr     1.2.2     
#> ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
#> ✖ dplyr::filter() masks stats::filter()
#> ✖ dplyr::lag()    masks stats::lag()
#> ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

df <- fakesample |>
  mutate(
    geno = as.factor(geno),
    type = as.factor(type)
  )
head(df)
#>   type geno sex_start sex_end sex mat_start mat_end clutch_start1 clutch_end1
#> 1    1    0         0    1000   0         0    1000            NA          NA
#> 2    2    0         0    1000   0         2       3             4           3
#> 3    0    1         0    1000   0         3       4             2           4
#> 4    0    1         0    1000   0         3       4             2           4
#> 5    0    1         0    1000   0         3       4             2           4
#> 6    1    0         0    1000   0         0    1000            NA          NA
#>   clutch_size1 clutch_start2 clutch_end2 clutch_size2 death_start death_end
#> 1           NA            NA          NA           NA         0.1         1
#> 2            4             2           4            5         9.0        10
#> 3            5            NA          NA           NA         5.0         6
#> 4            5            NA          NA           NA         5.0         6
#> 5            5            NA          NA           NA         5.0         6
#> 6           NA            NA          NA           NA         0.1         1

clutchs <- c(
  "clutch_start1", "clutch_end1", "clutch_size1",
  "clutch_start2", "clutch_end2", "clutch_size2"
)

dataLFH <- as_lifelihoodData(
  df = df,
  sex = "sex",
  sex_start = "sex_start",
  sex_end = "sex_end",
  maturity_start = "mat_start",
  maturity_end = "mat_end",
  clutchs = clutchs,
  mortality_start = "death_start",
  mortality_end = "death_end",
  covariates = c("geno", "type"),
  matclutch = FALSE,
  dist = data.frame(mortality = "gam", maturity = "lgn", reproduction = "wei")
)

bounds_df <- default_bounds_df(dataLFH)
head(bounds_df)
#>              param   min     max
#> 1       expt_death 0.001      40
#> 2  survival_param2 0.005     600
#> 3 ratio_expt_death  0.01     100
#> 4       prob_death 1e-05 0.99999
#> 5        sex_ratio 1e-05 0.99999
#> 6    expt_maturity 0.001       8

# for example, we want to change this value
bounds_df[bounds_df$name == "increase_death_hazard", "max"] <- 80

# then we pass it to lifelihood()
results <- lifelihood(
  lifelihoodData = dataLFH,
  config = list(
    mortality = list(expt_death = "geno + type", survival_param2 = 1),
    maturity = list(expt_maturity = "geno * type", maturity_param2 = 1),
    reproduction = list(
      expt_reproduction = "geno",
      reproduction_param2 = 1,
      n_offspring = "geno"
    )
  ),
  param_bounds_df = bounds_df,
  raise_estimation_warning = FALSE
)
```
