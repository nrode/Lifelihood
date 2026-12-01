#' @title Get a data frame of default parameter boundaries
#'
#' @description
#' Once you have created your `lifelihoodData` object with
#' [as_lifelihoodData()], you can call the `default_bounds_df()`
#' function to generate (and load) a data frame with default
#' parameter bounds.
#' This is useful when you want to customise these bounds and
#' then pass this data frame to [lifelihood()] via the
#' `param_bounds_df` argument. If you do not supply it, the function
#' generates a data frame with the default values.
#'
#' @param lifelihoodData `lifelihoodData` object created with
#' [as_lifelihoodData()].
#' Its `dist` must contain one row. To customise bounds for a particular model,
#' first subset `lifelihoodData$dist` to that row with `drop = FALSE`.
#'
#' @return A data frame with the default parameter boundaries.
#'
#' @export
#'
#' @examples
#' library(lifelihood)
#' library(tidyverse)
#'
#' df <- fakesample |>
#'   mutate(
#'     geno = as.factor(geno),
#'     type = as.factor(type)
#'   )
#' head(df)
#'
#' clutchs <- c(
#'   "clutch_start1", "clutch_end1", "clutch_size1",
#'   "clutch_start2", "clutch_end2", "clutch_size2"
#' )
#'
#' dataLFH <- as_lifelihoodData(
#'   df = df,
#'   sex = "sex",
#'   sex_start = "sex_start",
#'   sex_end = "sex_end",
#'   maturity_start = "mat_start",
#'   maturity_end = "mat_end",
#'   clutchs = clutchs,
#'   mortality_start = "death_start",
#'   mortality_end = "death_end",
#'   covariates = c("geno", "type"),
#'   matclutch = FALSE,
#'   dist = data.frame(mortality = "gam", maturity = "lgn", reproduction = "wei")
#' )
#'
#' bounds_df <- default_bounds_df(dataLFH)
#' head(bounds_df)
#'
#' # for example, we want to change this value
#' bounds_df[bounds_df$name == "increase_death_hazard", "max"] <- 80
#'
#' # then we pass it to lifelihood()
#' results <- lifelihood(
#'   lifelihoodData = dataLFH,
#'   config = list(
#'     mortality = list(expt_death = "geno + type", survival_param2 = 1),
#'     maturity = list(expt_maturity = "geno * type", maturity_param2 = 1),
#'     reproduction = list(
#'       expt_reproduction = "geno",
#'       reproduction_param2 = 1,
#'       n_offspring = "geno"
#'     )
#'   ),
#'   param_bounds_df = bounds_df,
#'   raise_estimation_warning = FALSE
#' )
default_bounds_df <- function(lifelihoodData) {
  if (!inherits(lifelihoodData, "lifelihoodData")) {
    stop("lifelihoodData must be of class lifelihoodData")
  }

  df <- lifelihoodData$df
  mortality_end <- lifelihoodData$mortality_end
  maturity_end <- lifelihoodData$maturity_end
  clutchs <- lifelihoodData$clutchs
  dist <- lifelihoodData$dist
  if (nrow(dist) != 1) {
    stop(
      "`default_bounds_df()` requires one model; subset `lifelihoodData$dist` ",
      "to one row with `drop = FALSE`.",
      call. = FALSE
    )
  }
  right_censoring_date <- lifelihoodData$right_censoring_date

  max_event_time <- function(column) {
    if (is.null(column)) {
      return(right_censoring_date * 2)
    }
    max(df[df[[column]] < right_censoring_date, column], na.rm = TRUE) * 2
  }
  max_death <- max_event_time(mortality_end)
  max_maturity <- max_event_time(maturity_end)

  models_bounds <- data.frame(
    name = c("wei", "gam", "lgn", "exp"),
    min_default = c(0.05, 0.005, 0.0025, 0.05),
    max_default = c(500, 600, 10, 1000)
  )

  # Each shape parameter uses the family of its own event in this model.
  dist <- complete_dist(dist)
  mortality_model <- dist[["mortality"]]
  mortality_specs <- subset(models_bounds, name == mortality_model)
  death_shape_min <- mortality_specs$min_default
  death_shape_max <- mortality_specs$max_default

  maturity_model <- dist[["maturity"]]
  maturity_specs <- subset(models_bounds, name == maturity_model)
  maturity_param2_min <- maturity_specs$min_default
  maturity_param2_max <- maturity_specs$max_default

  reproduction_model <- dist[["reproduction"]]
  reproduction_specs <- subset(models_bounds, name == reproduction_model)
  clutch_shape_min <- reproduction_specs$min_default
  clutch_shape_max <- reproduction_specs$max_default

  boundaries <- list(
    expt_death = c(name = "expt_death", min = 0.001, max = max_death),
    survival_param2 = c(
      name = "survival_param2",
      min = death_shape_min,
      max = death_shape_max
    ),
    ratio_expt_death = c(name = "ratio_expt_death", min = 0.01, max = 100),
    prob_death = c(name = "prob_death", min = 0 + 0.00001, max = 1 - 0.00001),
    sex_ratio = c(name = "sex_ratio", min = 0 + 0.00001, max = 1 - 0.00001),
    expt_maturity = c(name = "expt_maturity", min = 0.001, max = max_maturity),
    maturity_param2 = c(
      name = "maturity_param2",
      min = maturity_param2_min,
      max = maturity_param2_max
    ),
    ratio_expt_maturity = c(
      name = "ratio_expt_maturity",
      min = 0.01,
      max = 100
    ),
    expt_reproduction = c(
      name = "expt_reproduction",
      min = 0.001,
      max = max_death
    ),
    reproduction_param2 = c(
      name = "reproduction_param2",
      min = clutch_shape_min,
      max = clutch_shape_max
    ),
    n_offspring = c(
      name = "n_offspring",
      min = 1,
      max = 50
    ),
    increase_death_hazard = c(
      name = "increase_death_hazard",
      min = 1e-05,
      max = 10
    ),
    tof_decay = c(name = "tof_decay", min = 1e-07, max = 10),
    increase_death_hazard_n_offspring = c(
      name = "increase_death_hazard_n_offspring",
      min = 1e-07,
      max = 10
    ),
    lin_decrease_hazard = c(name = "lin_decrease_hazard", min = -20, max = 20),
    quad_decrease_hazard = c(
      name = "quad_decrease_hazard",
      min = -10,
      max = 10
    ),
    lin_change_n_offspring = c(
      name = "lin_change_n_offspring",
      min = -10,
      max = 10
    ),
    quad_change_n_offspring = c(
      name = "quad_change_n_offspring",
      min = -10,
      max = 10
    ),
    tof_n_offspring = c(name = "tof_n_offspring", min = -10, max = 10),
    fitness = c(name = "fitness", min = 0.001, max = 1000) # chnager max
  )
  boundaries_df <- data.frame(
    param = sapply(boundaries, function(x) x["name"]),
    min = sapply(boundaries, function(x) x["min"]),
    max = sapply(boundaries, function(x) x["max"]),
    row.names = NULL
  )
  return(boundaries_df)
}
