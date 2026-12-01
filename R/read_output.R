#' @title Read and format the output file of the program
#'
#' @description
#' Takes the file path of the output file and read the
#' results using parsers from [lifelihood::parse_output()].
#'
#' @keywords internal
#'
#' @param file_path Location of the output file of the program.
#' @param covariates Vector containing the names of the covariates.
#' @param config A complete configuration list.
#' @param MCMC Perform MCMC sampling of the parameter after
#' convergence to estimate their confidence interval.
#' @param prob Numeric vector of length two with the lower and upper
#' probabilities used to compute the MCMC confidence interval of each
#' parameter. Only used when `MCMC > 0`. Default is `c(0.025, 0.975)`,
#' i.e. a 95% confidence interval.
#' @param path_config Deprecated alias for `config`.
#'
#' @return An object of class `lifelihoodResults` with all results
#' from the output file.
#'
#' @export
read_output_from_file <- function(
  file_path,
  covariates = NULL,
  config = NULL,
  MCMC,
  path_config = NULL,
  prob = c(0.025, 0.975)
) {
  prob <- validate_prob(prob)

  if (!is.null(path_config)) {
    if (!is.null(config)) {
      stop("Supply only one of `config` and deprecated `path_config`.")
    }
    warning(
      "`path_config` is deprecated; use `config` instead.",
      call. = FALSE
    )
    config <- path_config
  }
  config <- validate_config_input(config)

  lines <- readLines(file_path)
  results <- list()

  seeds <- parse_output(lines, "seeds")
  likelihood <- parse_output(lines, "likelihood")
  effects <- parse_output(lines, "effects")
  parameter_ranges <- parse_output(lines, "parameter_ranges")
  ratiomax <- parse_output(lines, "ratio_max")
  inverse_hessian <- parse_output(lines, "hessian")

  if (MCMC > 0) {
    mcmc <- parse_output(lines, "mcmc")
  }

  get_event_covariates <- function(str_formula) {
    if (trimws(as.character(str_formula)) == "1") {
      covar_names <- c("intercept")
    } else if (str_formula == "not_fitted") {
      covar_names <- c()
    } else {
      covar_names <- expand_formula_terms(str_formula)
    }
    return(covar_names)
  }

  results$config <- config

  sections <- list(
    mortality = c(
      "expt_death",
      "survival_param2",
      "ratio_expt_death",
      "prob_death",
      "sex_ratio"
    ),
    maturity = c("expt_maturity", "maturity_param2", "ratio_expt_maturity"),
    reproduction = c(
      "expt_reproduction",
      "reproduction_param2",
      "n_offspring",
      "increase_death_hazard",
      "tof_decay",
      "increase_death_hazard_n_offspring",
      "lin_decrease_hazard",
      "quad_decrease_hazard",
      "lin_change_n_offspring",
      "quad_change_n_offspring",
      "tof_n_offspring",
      "fitness"
    )
  )

  for (section in names(sections)) {
    for (var in sections[[section]]) {
      results$formula[[var]] <- get_event_covariates(results$config[[section]][[
        var
      ]])
    }
  }

  results$covariates <- covariates
  results$seeds <- seeds
  results$likelihood <- likelihood
  results$effects <- effects
  results$effects$parameter <- sapply(results$effects$name, map_parameter_name)
  results$effects$kind <- sapply(results$effects$name, find_parameter_kind)
  results$effects$event <- sapply(results$effects$parameter, find_event_type)
  results$parameter_ranges <- parameter_ranges
  results$ratiomax <- ratiomax

  if (!is.null(inverse_hessian)) {
    results$vcov <- -inverse_hessian
    variances <- diag(results$vcov)
    variances[variances < 0] <- NA_real_
    results$se <- stats::setNames(sqrt(variances), results$effects$name)
  }

  if (MCMC > 0) {
    results$mcmc_loglikelihood <- as.data.frame(t(mcmc))$LL
    mcmc_sample <- as.data.frame(t(mcmc)) |> dplyr::select(-LL)
    rownames(mcmc_sample) <- NULL
    results$mcmc_sample <- mcmc_sample
    mcmc <- lifelihood_mcmcse(results$mcmc_sample)
    results$mcmc_vcov <- mcmc$vcov
    mcmc$vcov <- NULL

    mcmc_se_df <- data.frame(
      name = names(mcmc_sample),
      mcmc_estimation = as.numeric(mcmc$est),
      mcmc_stderror = mcmc$se
    )

    results$mcmc_se <- mcmc_se_df

    results$mcmc_prob <- prob
    mcmc_ci <- apply(
      results$mcmc_sample,
      2,
      stats::quantile,
      probs = prob,
      na.rm = TRUE
    )
    mcmc_ci_df <- data.frame(
      name = colnames(results$mcmc_sample),
      mcmc_lower = as.numeric(mcmc_ci[1, ]),
      mcmc_upper = as.numeric(mcmc_ci[2, ])
    )
    results$mcmc_ci <- mcmc_ci_df

    results$effects <- results$effects |>
      left_join(
        results$mcmc_se,
        by = "name"
      ) |>
      left_join(
        results$mcmc_ci,
        by = "name"
      ) |>
      relocate(
        mcmc_estimation,
        mcmc_stderror,
        mcmc_lower,
        mcmc_upper,
        .before = parameter
      )
  }

  class(results) <- "lifelihoodResults"
  return(results)
}
