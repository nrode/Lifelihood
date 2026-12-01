# Format a data frame row for the input data file

Takes a row from a data frame with input data (sex, maturity, clutch
date and death) in interval format and transform it into a large string
(required format for the data input file).

## Usage

``` r
format_row(
  row,
  sex,
  sex_start,
  sex_end,
  maturity_start,
  maturity_end,
  clutchs,
  mortality_start,
  mortality_end,
  covariates,
  matclutch = FALSE,
  matclutch_size = NULL
)
```

## Arguments

- row:

  A row of the data frame provided by the user (`df` argument in
  [`as_lifelihoodData()`](https://nrode.github.io/Lifelihood/reference/as_lifelihoodData.md)
  function).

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

- matclutch:

  Whether the maturity event is also a clutch event.

- matclutch_size:

  Column name containing the clutch size for the maturity event.

## Value

A string of the well formated row.
