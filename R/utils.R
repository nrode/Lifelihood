# Avoid false positives from tidy-evaluation column names in R CMD check.
utils::globalVariables(c(
  ".clutch",
  ".clutch_size",
  ".clutch_slot",
  ".visit_end",
  ".visit_mask_row",
  ".visit_start",
  "CI_2.5%",
  "CI_97.5%",
  "Event_Rate",
  "Group_tmp",
  "LL",
  "Mean_Interval",
  "bias",
  "clutch",
  "clutch_1",
  "clutch_end_1",
  "clutch_size",
  "clutch_size_1",
  "clutch_start_1",
  "coverage_label",
  "df",
  "effect",
  "error",
  "estimate",
  "expected",
  "group",
  "id",
  "last_clutch_interval",
  "last_clutch_interval2",
  "loglikelihood",
  "maturity",
  "maturity_end",
  "maturity_start",
  "mcmc_estimation",
  "mcmc_lower",
  "mcmc_stderror",
  "mcmc_upper",
  "mortality",
  "mortality_end",
  "mortality_start",
  "name",
  "param",
  "parameter",
  "relative_bias",
  "time",
  "value",
  "visit"
))

#' @title Make the design matrix
#'
#' @keywords internal
#'
#' @description
#' Create the design matrix for the expected death and
#' the survival shape.
#'
#' @inheritParams lifelihood
#'
#' @importFrom stats as.formula model.matrix pgamma plnorm quantile setNames
#'
#' @export
make_design_matrix <- function(covariates, data) {
  if (!all(covariates %in% names(data))) {
    stop("Some covariate names are not present in the data.")
  }

  factor_levels <- lapply(covariates, function(cov) {
    if (is.factor(data[[cov]])) {
      levels(data[[cov]])
    } else {
      unique(data[[cov]])
    }
  })
  factor_levels

  names(factor_levels) <- covariates
  fitted_data <- do.call(expand.grid, factor_levels)
  formula_str <- paste("~", paste(covariates, collapse = " + "))
  formula <- as.formula(formula_str)

  mat_expt_death <- model.matrix(formula, fitted_data)
  mat_survival_param2 <- model.matrix(formula, fitted_data)

  return(list(
    fitted_data = fitted_data,
    mat_expt_death = mat_expt_death,
    mat_survival_param2 = mat_survival_param2
  ))
}

#' @title Weibull survival function
#'
#' @description
#' Weibull survival function
#'
#' @keywords internal
#'
#' @param t Numeric. The time to event
#' @param expt_time_to_event Numeric. The expected longevity or time to maturity.
#' @param shape Numeric. The shape parameter
#'
#' @return The survival probability (numeric)
#'
#' @export
SurvWei <- function(t, expt_time_to_event, shape) {
  scale <- expt_time_to_event / gamma(1 + 1 / shape)
  return(exp(-(t / scale)^shape))
}

#' @title Probability of dying between t and t+dt afer living until t.
#'
#' @keywords internal
#'
#' @param t Numeric. The time to event
#' @param dt Interval
#' @param param1 Numeric. The expected longevity or time to maturity.
#' @param param2 Numeric. The second parameter returned by lifelihood.
#' @param family One of "exp", "wei", "gam", "lgn"
#'
#' @return The survival probability (numeric)
#'
#' @export
prob_event_interval_dt <- function(t, dt, param1, param2, family) {
  (surv(t, param1, param2, family) -
    surv(t + dt, param1, param2, family)) /
    surv(t, param1, param2, family)
}

#' @title Probability of dying between t and t+dt afer living until t.
#'
#' @keywords internal
#'
#' @param t Numeric. The time to event
#' @param param1 Numeric. The expected longevity or time to maturity.
#' @param param2 Numeric. The second parameter returned by lifelihood.
#' @param family One of "exp", "wei", "gam", "lgn"
#'
#' @return The probability of event (being alive or not mature) at time t.
surv <- function(
  t,
  param1,
  param2,
  family = c("exp", "wei", "gam", "lgn")
) {
  family <- match.arg(family)
  if (family == "wei") {
    return(SurvWei(t = t, expt_time_to_event = param1, shape = param2))
  } else if (family == "gam") {
    return(SurvGam(t = t, expt_time_to_event = param1, scale = param2))
  } else if (family == "lgn") {
    return(SurvLgn(t = t, expt_time_to_event = param1, vp1 = param2))
  } else if (family == "exp") {
    return(SurvExp(t = t, expt_time_to_event = param1))
  }
}

#' @title Log-normal survival function
#'
#' @description
#' Log-normal survival function
#'
#' @keywords internal
#'
#' @param t Numeric. The time to event
#' @param expt_time_to_event Numeric. The expected longevity or time to maturity.
#' @param vp1 Numeric. The vp1 parameter
#'
#' @return The survival probability (numeric)
#'
#' @export
SurvLgn <- function(t, expt_time_to_event, vp1) {
  mu <- log(expt_time_to_event) - 0.5 * log(1 + vp1 / (expt_time_to_event^2))
  sigma <- sqrt(log(1 + vp1 / (expt_time_to_event^2)))
  plnorm(t, meanlog = mu, sdlog = sigma, lower.tail = FALSE, log.p = FALSE)
}

#' @title Gamma survival function
#'
#' @description
#' Gamma survival function
#'
#' @keywords internal
#'
#' @param t Numeric. The time to event
#' @param expt_time_to_event Numeric. The expected longevity or time to maturity.
#' @param scale Numeric. The scale parameter
#'
#' @return The survival probability (numeric)
#'
#' @export
SurvGam <- function(t, expt_time_to_event, scale) {
  shape <- expt_time_to_event / scale
  pgamma(t, shape = shape, scale = scale, lower.tail = FALSE, log.p = FALSE)
}

#' @title Exponential survival function
#'
#' @description
#' Exponential survival function
#'
#' @keywords internal
#'
#' @param t Numeric. The time to event
#' @param expt_time_to_event Numeric. The expected longevity or time to maturity.
#'
#' @return The survival probability (numeric)
#'
#' @export
SurvExp <- function(t, expt_time_to_event) {
  exp(-(t / expt_time_to_event))
}

#' @title Find the operating system of the user
#'
#' @description
#' `detect_os()` finds the operating system name
#'
#' @keywords internal
#'
#' @return String with the name of the operating system, either "Windows" or "Unix-like"
#'
#' @examples
#' detect_os()
#'
#' @export
detect_os <- function() {
  compatible_oses <- c("Windows", "Darwin", "Linux")
  os <- Sys.info()["sysname"]
  if (os %in% compatible_oses) {
    return(os)
  } else {
    stop(
      "lifelihood only works with MacOS, Windows, and Linux at the moment, not: ",
      os
    )
  }
}

#' @title Get the path to a built-in configuration file.
#'
#' @description
#' `lifelihood` embeds a few configuration files, and
#' this function is a simple tool to access one of them.
#'
#' It takes the name one of the available configuration
#' and returns the path to it.
#'
#' For more info about configuration files, see
#' \code{vignette("setting-up-the-configuration-file", package = "lifelihood")}
#'
#' @param config_name Configuration name. Currently available options:
#' - config
#' - config_with_tradeoff
#' - config_without_tradeoff
#' - config_gbg
#' By default, it will use "config".
#'
#' @return Absolute path to the configuration file
#'
#' @examples
#' use_test_config("config")
#'
#' @export
use_test_config <- function(
  config_name = c(
    "config",
    "config_with_tradeoff",
    "config_without_tradeoff",
    "config_gbg"
  )
) {
  config_name <- match.arg(config_name)

  config_path <- system.file(
    "configs",
    paste0(config_name, ".yaml"),
    package = "lifelihood"
  )

  return(config_path)
}

#' @title Check that an object is of class `lifelihoodResults`
#'
#' @description
#' Internally, `lifelihood` has to check multiple times
#' that the passed object is the expected one.
#'
#' It basically raises an explicit error if the object
#' is not of class `lifelihoodResults`.
#'
#' @param object An object to test.
#'
#' @examples
#' \dontrun{
#' # raise an error
#' obj <- c(1,2,3)
#' check_lifelihoodResults(obj)
#'
#' # works (does nothing)
#' class(obj) = "lifelihoodResults"
#' check_lifelihoodResults(obj)
#' }
#'
#' @keywords internal
check_lifelihoodResults <- function(object) {
  if (!(inherits(object, "lifelihoodResults"))) {
    stop(paste0(
      "`object` expects a 'lifelihoodResults' object, not: '",
      class(object),
      "'"
    ))
  }
}

#' @title Check that an object is of class `lifelihoodData`
#'
#' @description
#' Internally, `lifelihood` has to check multiple times
#' that the passed object is the expected one.
#'
#' It basically raises an explicit error if the object
#' is not of class `lifelihoodData`.
#'
#' @param object An object to test.
#'
#' @examples
#' \dontrun{
#' # raise an error
#' obj <- c(1,2,3)
#' check_lifelihoodData(obj)
#'
#' # works (does nothing)
#' class(obj) = "lifelihoodData"
#' check_lifelihoodData(obj)
#' }
#'
#' @keywords internal
check_lifelihoodData <- function(object) {
  if (!(inherits(object, "lifelihoodData"))) {
    stop(paste0(
      "`object` expects a 'lifelihoodData' object, not: '",
      class(object),
      "'"
    ))
  }
}

#' @keywords internal
require_event_data <- function(object, event) {
  columns <- switch(
    event,
    mortality = c(object$mortality_start, object$mortality_end),
    maturity = c(object$maturity_start, object$maturity_end),
    reproduction = c(
      object$maturity_start,
      object$maturity_end,
      object$mortality_start,
      object$mortality_end,
      object$clutchs
    ),
    stop("Unknown event: ", event, call. = FALSE)
  )
  if (length(columns) == 0 || anyNA(columns) || any(columns == "")) {
    stop("Data for the `", event, "` event was not supplied.", call. = FALSE)
  }
  missing_columns <- setdiff(columns, names(object$df))
  if (length(missing_columns) > 0) {
    stop(
      "Data for the `",
      event,
      "` event is missing column(s): ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(object)
}

#' @title Convert a vector to factor codes
#'
#' @description
#' Convert values to 0-based factor codes for the Pascal program.
#'
#' @param x A vector
#'
#' @returns Numeric vector of 0-based factor codes
#'
#' @keywords internal
factor_to_num <- function(x) {
  as.numeric(as.factor(x)) - 1
}

#' @title Count total number of parameter to fit
#'
#' @description
#' Simple utility function that parses the config yaml file
#' and count the total number of parameter that will be fit.
#'
#' @param x Config file parsed by [`yaml::yaml.load_file()`].
#'
#' @returns Total number of parameter to fit.
#'
#' @keywords internal
count_parameters <- function(x) {
  leaves <- unlist(x, recursive = TRUE, use.names = FALSE)

  leaves <- leaves[leaves != "not_fitted"]

  sum(vapply(
    leaves,
    function(v) {
      if (is.numeric(v)) {
        1
      } else {
        length(expand_formula_terms(v))
      }
    },
    integer(1)
  ))
}

#' @title Utility to generate vector of clutch names.
#'
#' @param N Number of clutch slots to include in the returned vector.
#'
#' @export
generate_clutch_vector <- function(N) {
  return(paste(
    "clutch",
    rep(c("start", "end", "size"), N),
    rep(1:N, each = 3),
    sep = "_"
  ))
}


#' @title Validate the probabilities of a confidence interval
#'
#' @description
#' Ensures that `prob` is a numeric vector of length two with strictly
#' increasing values in `[0, 1]`.
#'
#' @keywords internal
#'
#' @param prob Numeric vector of length two with the lower and upper
#' probabilities of the confidence interval.
#'
#' @return The validated `prob` vector.
validate_prob <- function(prob) {
  if (!is.numeric(prob) || length(prob) != 2L || anyNA(prob)) {
    stop(
      "`prob` must be a numeric vector of length 2 without missing values.",
      call. = FALSE
    )
  }
  if (any(prob < 0) || any(prob > 1)) {
    stop("`prob` values must be between 0 and 1.", call. = FALSE)
  }
  if (prob[1] >= prob[2]) {
    stop(
      "The first element of `prob` must be smaller than the second one.",
      call. = FALSE
    )
  }
  prob
}
