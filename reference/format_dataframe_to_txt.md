# Create the input data file from a data frame

Takes a data frame (the `df` argument in
[`as_lifelihoodData()`](https://nrode.github.io/Lifelihood/reference/as_lifelihoodData.md))
and applies
[`format_row()`](https://nrode.github.io/Lifelihood/reference/format_row.md)
to each row to create the input data file.

## Usage

``` r
format_dataframe_to_txt(
  df,
  sex,
  sex_start,
  sex_end,
  maturity_start,
  maturity_end,
  matclutch,
  matclutch_size,
  clutchs,
  mortality_start,
  mortality_end,
  covariates,
  dist,
  config,
  temp_dir,
  right_censoring_date = 1000
)
```

## Arguments

- df:

  Data frame containing life-history data. It should have one row per
  life history / observation.

- sex:

  Column name containing the sex of the observations.

- sex_start:

  Column name containing the first date of the interval in which the sex
  was determined.

- sex_end:

  Column name containing the second date of the interval in which the
  sex was determined.

- maturity_start:

  Column name containing the first date of the interval in which the
  maturity was determined.

- maturity_end:

  Column name containing the second date of the interval in which the
  maturity was determined.

- matclutch:

  Whether the maturity event (designated by `maturity_start` and
  `maturity_end`) is a clutch event or not.

- matclutch_size:

  Column name containing the size of the clutch for the maturity event.
  Only used (and required) if `matclutch` is `TRUE`.

- clutchs:

  Vector containing the names of the clutch columns.

- mortality_start:

  Column name containing the first date of the interval in which the
  death was determined.

- mortality_end:

  Column name containing the second date of the interval in which the
  death was determined.

- covariates:

  Vector containing the names of the covariates.

- dist:

  One-row data frame with selected event columns from `mortality`,
  `maturity`, and `reproduction`. Missing event columns are encoded with
  an exponential family in the fixed-width input format.

- config:

  A complete configuration list.

- temp_dir:

  Name of the temporary directory with temporary files.

- right_censoring_date:

  Value used for event intervals that were not supplied because that
  event is not being fitted.
