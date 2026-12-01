#' @title Individual life history modelling
#'
#' @description
#' Computes the joined likelihood of all the events in
#' an individual life-history (time of maturity, reproductive
#' events, death) and estimates the parameters of the model
#' using maximum likelihood.
#' Each row of `lifelihoodData$dist` is fitted independently.
#'
#' @param lifelihoodData `lifelihoodData` object created with [as_lifelihoodData()].
#' @param config An existing YAML configuration file path or a named
#'   configuration list. Missing sections and parameters default to
#'   `"not_fitted"`. The same configuration is used for every model. When
#'   `dist` has multiple rows, second parameters are set to `"not_fitted"`
#'   for exponential events in each model. With a single row, a warning is
#'   raised before disabling a second parameter for an exponential event.
#' @param path_config Deprecated alias for `config`. A warning is raised when
#'   this argument is used.
#' @param path_to_Lifelihood A character string specifying the path to the compiled Lifelihood program (default is `NULL`).
#' @param n_fit Number of replicates per row of `lifelihoodData$dist` to check
#'   convergence through consistency in log-likelihood values. The `seeds`
#'   argument should be `NULL` when `n_fit` > 1.
#' @param param_bounds_df Data frame with parameter boundaries, applied to all
#'   models. If `NULL`, each model uses its own distribution-specific defaults.
#' @param group_by_group Boolean option to fit the full factorial model with all the interactions between each of the factors
#' @param MCMC Perform MCMC sampling of the parameters after convergence to estimate their confidence intervals.
#' @param prob Numeric vector of length two with the lower and upper probabilities used to compute the MCMC confidence interval of each parameter. Only used when `MCMC > 0`. Default is `c(0.025, 0.975)`, i.e. a 95% confidence interval.
#' @param interval TBD - Check the actual meaning
#' @param se.fit If TRUE, Lifelihood computes the standard error of each parameter using the variance-covariance matrix (approximated by the inverse of the negative of the Hessian matrix).
#' @param saveprobevent TBD - Check the actual meaning
#' @param r Reparameterize the model so that one parameter represents the intrinsic rate of increase.
#' @param seeds Vector of length four with seed integers used to reproduce results using Mersenne Twister pseudorandom number generator (same seeds = same results). This argument should be `NULL` (default) when `n_fit` > 1. [Learn more](https://en.wikipedia.org/wiki/Random_seed).
#' @param ratiomax Maximum multiplicative factor for clutch size in models with reproductive senescence.
#' @param tc Critical age (after the juvenile mortality peak) at which the survival model starts to be fitted.
#' @param tinf Maximum censoring time. It should be greater than the age of the oldest individual observed dead in the dataset.
#' @param sub_interval sub-interval used to integrate the left and right censoring dates of each event
#' @param ntr Number of temperature steps in each simulated annealing run. The temperature decreases from `To` to `Tf` in exactly `ntr` steps, with `nst` Metropolis trials at each step.
#' @param nst Simulated annealing tuning parameter. Increasing `nst` makes the search more thorough at each temperature, improving the chance of finding the global maximum but slowing the fit.
#' @param To Initial temperature for the simulated annealing
#' @param Tf Initial temperature for the simulated annealing
#' @param climbrate Initial cooling rate of the adaptive annealing schedule: scales how fast the temperature is lowered between annealing runs (self-adjusting during the fit).
#' @param precision Convergence tolerance of the final local search: fitting stops when an additional batch of local-search iterations improves the log-likelihood by less than this amount.
#' @param raise_estimation_warning Whether or not to raise a warning when the estimate of a parameter is too close to its minimum or maximum bound. Default is TRUE.
#' @param delete_temp_files Indicates whether temporary files should be deleted. TRUE by default and recommended.
#'
#' @return A `lifelihoodResults` object for the fit with the highest
#'   log-likelihood across all models and replicates. Its `dist` and
#'   `lifelihoodData$dist` contain only the fitted model's row. Its `all_models`
#'   element retains every fit, named `lifelihood_fit_<replicate>_<model row>`.
#'   Use `summary(results$all_models)` to compare them by AICc and access
#'   individual fits with `results$all_models[[i]]`. The same behavior applies
#'   when `group_by_group = TRUE`.
#'
#' @importFrom utils write.table
#' @importFrom stats AIC logLik
#'
#' @export
lifelihood <- function(
  lifelihoodData,
  config = NULL,
  path_to_Lifelihood = NULL,
  n_fit = 1,
  param_bounds_df = NULL,
  group_by_group = FALSE,
  MCMC = 0,
  interval = 25,
  se.fit = FALSE,
  saveprobevent = 0,
  r = 0,
  seeds = NULL,
  ntr = 2,
  nst = 2,
  To = 50,
  Tf = 1,
  climbrate = 1,
  precision = 0.001,
  ratiomax = 10,
  tc = 20,
  tinf = 1000,
  sub_interval = 0.3,
  raise_estimation_warning = TRUE,
  delete_temp_files = TRUE,
  path_config = NULL,
  prob = c(0.025, 0.975)
) {
  check_lifelihoodData(lifelihoodData)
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
  lifelihoodData$dist <- validate_dist(lifelihoodData$dist)

  # we force generate seeds here because it would not make sense
  # to use n times the same seeds.
  if (!is.null(seeds) && n_fit > 1) {
    stop("Can't set `seeds` with `n_fit` > 1.")
  }

  all_results <- list()

  for (j in seq_len(nrow(lifelihoodData$dist))) {
    temp_lifelihoodData <- lifelihoodData
    temp_lifelihoodData$dist <- lifelihoodData$dist[j, , drop = FALSE]
    model_config <- config

    # When fitting multiple models, we don't want to raise
    # the parameter 2 warning with an exponential distribution, so we replace
    # it with a not_fitted
    if (nrow(lifelihoodData$dist) > 1) {
      second_parameters <- c(
        mortality = "survival_param2",
        maturity = "maturity_param2",
        reproduction = "reproduction_param2"
      )
      for (event in intersect(
        names(second_parameters),
        names(temp_lifelihoodData$dist)
      )) {
        if (temp_lifelihoodData$dist[[event]] == "exp") {
          model_config[[event]][[second_parameters[[event]]]] <- "not_fitted"
        }
      }
    }
    model_config <- validate_config_input(
      model_config,
      temp_lifelihoodData$dist
    )
    model_results <- list()

    for (i in seq_len(n_fit)) {
      fit_seeds <- seeds
      if (is.null(fit_seeds)) {
        fit_seeds <- sample(1:10000, 4, replace = TRUE)
      }

      temp_dir <- if (delete_temp_files) {
        tempfile("lifelihood_")
      } else {
        file.path(
          here::here(),
          paste0(
            "lifelihood_",
            paste(fit_seeds, collapse = "_"),
            if (nrow(lifelihoodData$dist) > 1) paste0("_model_", j) else ""
          )
        )
      }

      fit_args <- list(
        lifelihoodData = temp_lifelihoodData,
        config = model_config,
        path_to_Lifelihood = path_to_Lifelihood,
        param_bounds_df = param_bounds_df,
        group_by_group = group_by_group,
        MCMC = MCMC,
        prob = prob,
        interval = interval,
        se.fit = se.fit,
        saveprobevent = saveprobevent,
        r = r,
        ntr = ntr,
        nst = nst,
        To = To,
        Tf = Tf,
        climbrate = climbrate,
        precision = precision,
        ratiomax = ratiomax,
        tc = tc,
        tinf = tinf,
        sub_interval = sub_interval,
        raise_estimation_warning = raise_estimation_warning,
        delete_temp_files = delete_temp_files,
        seeds = fit_seeds,
        temp_dir = temp_dir
      )
      fit_function <- lifelihood_fit
      if (isTRUE(group_by_group)) {
        fit_function <- lifelihood_fit_group_by_group
        fit_args$group_by_group <- NULL
        fit_args$raise_estimation_warning <- NULL
        fit_args$temp_dir <- NULL
        fit_args$n_fit <- 1
      }
      results <- do.call(fit_function, fit_args)
      if (isTRUE(group_by_group)) {
        results$effects <- results$effects |> arrange(parameter)
      }
      model_results[[i]] <- results
      all_results[[glue::glue("lifelihood_fit_{i}_{j}")]] <- results
    }

    # Compare replicates of this model to check convergence.
    if (length(model_results) > 1) {
      likelihoods <- sort(
        vapply(model_results, function(x) x$likelihood, numeric(1)),
        decreasing = TRUE
      )
      diff_best <- likelihoods[1] - likelihoods[2]
      if (diff_best > 0.1) {
        warning(glue::glue(
          "Best and second-best likelihoods for model row {j} differ by ",
          "{round(diff_best, 3)} (> 0.1). Consider increasing n_fit ",
          "(currently {n_fit}) to be sure of model convergence ",
          "and find the model with highest log-likelihood."
        ))
      }
    }
  }

  likelihoods <- sapply(all_results, function(x) x$likelihood)
  ord <- order(likelihoods, decreasing = TRUE)

  best_fit <- all_results[[ord[1]]]
  best_fit$all_models <- all_results
  class(best_fit$all_models) <- "all_models"

  return(best_fit)
}

#' @title Fit lifelihood one time.
#'
#' @description
#' This function fits [`lifelihood()`] once. It is used internally
#' to fit `lifelihood()` multiple times.
#'
#' @inheritParams lifelihood
#' @param temp_dir An optional temporary directory.
#'
#' @import glue
#'
#' @keywords internal
#'
#' @return `lifelihoodResults`
lifelihood_fit <- function(
  lifelihoodData,
  config,
  path_to_Lifelihood = NULL,
  param_bounds_df = NULL,
  group_by_group = FALSE,
  MCMC = 0,
  prob = c(0.025, 0.975),
  interval = 25,
  se.fit = FALSE,
  saveprobevent = 0,
  r = 0,
  seeds = NULL,
  ntr = 2,
  nst = 2,
  To = 50,
  Tf = 1,
  climbrate = 1,
  precision = 0.001,
  ratiomax = 10,
  tc = 20,
  tinf = 1000,
  sub_interval = 0.3,
  raise_estimation_warning = TRUE,
  delete_temp_files = TRUE,
  temp_dir = NULL
) {
  if (!is.null(seeds) && length(seeds) != 4) {
    stop("`seeds` must be an integer vector of length 4.")
  }
  if (is.null(seeds)) {
    seeds <- sample(1:10000, 4, replace = TRUE)
  }

  if (is.null(temp_dir)) {
    temp_dir <- file.path(
      here::here(),
      paste0(paste0("lifelihood_", paste(seeds, collapse = "_")))
    )
  }
  dir.create(temp_dir, showWarnings = FALSE)
  if (delete_temp_files) {
    on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
  }

  if (is.null(param_bounds_df)) {
    param_bounds_df <- default_bounds_df(lifelihoodData)
  }

  path_param_range <- file.path(temp_dir, "temp_param_range_path.txt")
  write.table(
    param_bounds_df,
    file = path_param_range,
    sep = "\t",
    row.names = FALSE,
    col.names = FALSE,
    quote = FALSE
  )

  # encode covariates to integers
  df <- lifelihoodData$df
  translator <- create_translator(df, cols = lifelihoodData$covariates)
  df_encoded <- encode(translator, df)

  # check is any numeric variable
  numeric_vars <- df |>
    select(any_of(lifelihoodData$covariates)) |>
    select(where(is.numeric))
  if (ncol(numeric_vars) > 0) {
    numeric_vec <- c()
    for (col in colnames(df |> select(lifelihoodData$covariates))) {
      unique_values <- df |>
        dplyr::pull(col) |>
        unique() |>
        sort() |>
        paste0(collapse = " ")
      numeric_vec <- c(numeric_vec, unique_values)
    }
    path_continuous_var <- file.path(temp_dir, "temp_continuous_variables.txt")
    writeLines(numeric_vec, con = path_continuous_var)
  } else {
    path_continuous_var <- "NULL"
  }

  df_encoded <- df_encoded |>
    mutate(across(all_of(colnames(numeric_vars)), factor_to_num))

  data_path <- format_dataframe_to_txt(
    df = df_encoded,
    sex = lifelihoodData$sex,
    sex_start = lifelihoodData$sex_start,
    sex_end = lifelihoodData$sex_end,
    maturity_start = lifelihoodData$maturity_start,
    maturity_end = lifelihoodData$maturity_end,
    clutchs = lifelihoodData$clutchs,
    mortality_start = lifelihoodData$mortality_start,
    mortality_end = lifelihoodData$mortality_end,
    covariates = lifelihoodData$covariates,
    matclutch = lifelihoodData$matclutch,
    matclutch_size = lifelihoodData$matclutch_size,
    dist = lifelihoodData$dist,
    config = config,
    temp_dir = temp_dir,
    right_censoring_date = lifelihoodData$right_censoring_date
  )

  # we deduce fitness from the configuration file
  if (read_formula(config, "fitness") != "not_fitted") {
    if (read_formula(config, "n_offspring") != "not_fitted") {
      stop(
        "Configuration is not identifiable: you should either fit 'fitness' ",
        "or 'n_offspring' in your model, not both."
      )
    }
    fitness <- TRUE
  } else {
    fitness <- FALSE
  }

  # Validate MCMC iterations vs number of parameters
  if (MCMC > 0) {
    n_params <- count_parameters(config)
    if (MCMC < (n_params + 1)) {
      stop(
        "The number of MCMC iterations (",
        MCMC,
        ") should be higher than the number of parameters + 1 (",
        n_params + 1,
        ")."
      )
    }
  }

  execute_bin(
    path_to_Lifelihood = path_to_Lifelihood,
    path_input_data = data_path,
    path_param_bounds = path_param_range,
    MCMC = MCMC,
    interval = interval,
    se.fit = se.fit,
    saveprobevent = saveprobevent,
    fitness = fitness,
    r = r,
    seed1 = seeds[1],
    seed2 = seeds[2],
    seed3 = seeds[3],
    seed4 = seeds[4],
    ratiomax = ratiomax,
    tc = tc,
    tinf = tinf,
    sub_interval = sub_interval,
    path_continuous_var = path_continuous_var,
    ntr = ntr,
    nst = nst,
    To = To,
    Tf = Tf,
    climbrate = climbrate,
    precision = precision
  )

  output_path <- file.path(
    temp_dir,
    paste0(
      sub("\\.txt$", "", basename(data_path)),
      ".out"
    )
  )

  # decode the encoded factor levels in output file
  output_path <- decode_file_with_translator(output_path, translator)

  results <- read_output_from_file(
    output_path,
    covariates = lifelihoodData$covariates,
    config = config,
    MCMC = MCMC,
    prob = prob
  )

  results$MCMC <- MCMC
  results$se.fit <- se.fit
  results$lifelihoodData <- lifelihoodData
  results$sample_size <- nrow(lifelihoodData$df)
  results$param_bounds_df <- param_bounds_df
  results$dist <- lifelihoodData$dist

  if (raise_estimation_warning) {
    check_estimation(results)
  }

  return(results)
}


#' @title Coefficient estimates
#'
#' @name coef
#'
#' @description
#' `coef()` retrieves all coefficients from the output of [lifelihood()].
#'
#' @param object output of [lifelihood()]
#' @param ... Ignored
#'
#' @return A nested list of coefficient estimates
#'
#' @export
#'
#' @importFrom stats coef
coef.lifelihoodResults <- function(object, ...) {
  check_lifelihoodResults(object)

  coefs <- object$effects$estimation
  names(coefs) <- object$effects$name

  return(coefs)
}

#' @title Coefficient estimates
#'
#' @name coef
#'
#' @description
#' `coeff()` retrieves the coefficients for one parameter from the
#' output of [lifelihood()].
#'
#' @param object output of [lifelihood()]
#' @param parameter_name
#' Name of the parameter whose estimates should be extracted. To
#' extract all parameter estimates, use `coef()`. All parameters can be found
#' [here](/articles/setting-up-the-configuration-file.html#parameters).
#'
#' @return A list of coefficient estimates
#'
#' @export
coeff <- function(object, parameter_name) {
  check_lifelihoodResults(object)

  effects <- object$effects
  parameter_data <- which(effects$parameter == parameter_name)
  range <- parameter_data[1]:parameter_data[length(parameter_data)]
  coefs <- effects$estimation[range]
  names(coefs) <- effects$name[range]

  return(coefs)
}

#' @title Likelihood
#'
#' @description
#' S3 method to retrieve likelihood from the output of [lifelihood()]
#'
#' @param object output of [lifelihood()]
#' @param ... Ignored
#'
#' @return A number with the value of maximum likelihood found.
#'
#' @export
logLik.lifelihoodResults <- function(object, ...) {
  check_lifelihoodResults(object)
  return(object$likelihood)
}

#' @title Covariance matrix
#'
#' @description
#' S3 method to retrieve the covariance matrix
#' from the output of [lifelihood()]
#'
#' @param object output of [lifelihood()]
#' @param ... Ignored
#'
#' @return A covariance matrix
#'
#' @export
vcov.lifelihoodResults <- function(object, ...) {
  check_lifelihoodResults(object)
  return(object$vcov)
}

#' @title MCMC
#'
#' @description
#' Retrieve the MCMC samples from the output of [lifelihood()].
#'
#' @param object output of [lifelihood()]
#'
#' @return A covariance matrix
#'
#' @export
mcmc <- function(object) {
  check_lifelihoodResults(object)
  return(object$mcmc_sample)
}

#' @title Akaike Information Criterion
#'
#' @description
#' S3 method to compute AIC (Akaike Information Criterion).
#'
#' @param object output of [lifelihood()]
#' @param ... Ignored
#' @param k Number of estimated parameters in the model. Defaults to `length(coef(object))`.
#'
#' @return The AIC
#'
#' @seealso [AICc()], [BIC()]
#'
#' @export
AIC.lifelihoodResults <- function(object, ..., k = length(coef(object))) {
  L <- object$likelihood
  AIC <- -2 * L + 2 * k
  return(AIC)
}

#' @title Akaike Information Criterion for small sample size
#'
#' @description
#' S3 method to compute AICc (Akaike Information Criterion
#' corrected for small sample size, see Hurvich and Tsai 1989).
#'
#' @param object Output of [lifelihood()].
#' @param ... Ignored.
#' @param k Number of estimated parameters in the model. Defaults
#' to `length(coef(object))`.
#'
#' @return The AICc
#'
#' @seealso [AIC()], [BIC()]
#'
#' @export
AICc <- function(object, ..., k = length(coef(object))) {
  check_lifelihoodResults(object)

  L <- object$likelihood
  n <- object$sample_size
  AICc <- -2 * L + 2 * k + (2 * k * (k + 1)) / (n - k - 1)
  return(AICc)
}

#' @title Bayesian Information Criterion
#'
#' @description
#' S3 method to compute BIC (Bayesian Information Criterion).
#'
#' @param object output of [lifelihood()]
#' @param ... Ignored
#'
#' @return The BIC
#'
#' @seealso [AIC()], [AICc()]
#'
#' @importFrom stats BIC
#'
#' @export
BIC.lifelihoodResults <- function(object, ...) {
  k <- length(coef(object))
  L <- object$likelihood
  n <- object$sample_size
  BIC <- k * log(n) - 2 * L
  return(BIC)
}

#' @title Simple summary for lifelihoodResults objects
#'
#' @description
#' S3 method to display key results of the lifelihood program in a concise format.
#'
#' @param object Output of [lifelihood()]
#' @param digits Number of significant digits to display (default: 3)
#' @param ... Ignored
#'
#' @return Invisibly returns the object
#'
#' @export
summary.lifelihoodResults <- function(object, digits = 3, ...) {
  check_lifelihoodResults(object)

  cat("\n")
  cat("=== LIFELIHOOD RESULTS ===\n\n")

  # 1. BASIC INFO
  if (!is.null(object$sample_size)) {
    cat("Sample size:", object$sample_size, "\n")
  }

  if (isTRUE(object$group_by_group)) {
    cat("Fitting method: group-by-group\n")
    cat("Number of groups:", length(object$group_names), "\n")
    cat("Groups:", paste(object$group_names, collapse = ", "), "\n")
    cat("\n--- Per-group Likelihoods ---\n")
    for (i in seq_along(object$group_names)) {
      cat(sprintf(
        "  %-25s %.3f\n",
        object$group_names[i],
        object$group_likelihoods[i]
      ))
    }
  }

  # 2. MODEL FIT
  cat("\n--- Model Fit ---\n")
  cat(sprintf("Log-likelihood:  %.3f\n", object$likelihood))
  cat(sprintf("AIC:             %.1f\n", AIC(object)))
  cat(sprintf("BIC:             %.1f\n", BIC(object)))

  # 3. KEY PARAMETERS (most important ones)
  cat("\n--- Key Parameters ---\n")

  if (!is.null(object$effects)) {
    # Group by parameter and show only main effects (not all covariates)
    effects <- object$effects

    # Show mortality parameters
    mortal <- effects[effects$event == "mortality", ]
    if (nrow(mortal) > 0) {
      cat("\nMortality:\n")
      print_coef_table(mortal, digits)
    }

    # Show maturity parameters
    mat <- effects[effects$event == "maturity", ]
    if (nrow(mat) > 0) {
      cat("\nMaturity:\n")
      print_coef_table(mat, digits)
    }

    # Show reproduction parameters
    repro <- effects[effects$event == "reproduction", ]
    if (nrow(repro) > 0) {
      cat("\nReproduction:\n")
      print_coef_table(repro, digits)
    }
  }

  # 4. CONVERGENCE STATUS
  cat("\n--- Convergence ---\n")

  # Check boundary conditions
  if (!is.null(object$param_bounds_df) && !is.null(object$effects)) {
    near_boundary <- check_boundaries_simple(object, threshold = 0.05)
    if (length(near_boundary) > 0) {
      cat("Warning:", length(near_boundary), "parameter(s) near boundary:\n")
      cat(paste(near_boundary, collapse = ", "), "\n")
    } else {
      cat("All parameters within bounds\n")
    }
  }

  # Check MCMC-MLE consistency if available
  if (!is.null(object$mcmc_se) && nrow(object$mcmc_se) > 0) {
    if (
      !is.null(object$effects) &&
        "mcmc_estimation" %in% colnames(object$effects)
    ) {
      consistent <- check_mcmc_consistency(object, threshold = 0.05)
      if (!consistent) {
        cat("Note: MCMC and MLE estimates differ >5%\n")
      }
    }
  }

  cat("\n======================\n")

  invisible(object)
}

#' @title Compare all fitted models and replicates
#'
#' @description
#' Summarises every fit retained by [lifelihood()], including the model's
#' distribution families, random seeds, parameter estimates, and fit criteria.
#' Rows are sorted by increasing AICc. The first row can differ from the fit
#' returned by [lifelihood()], which selects the highest log-likelihood.
#'
#' @param object The `all_models` element of a [lifelihood()] result.
#' @param ... Ignored.
#'
#' @return A tibble with one row per fit, sorted by AICc. `fit` identifies the
#'   corresponding entry in `all_models`. The delta AICc column gives the
#'   difference from the lowest AICc in the table.
#'
#' @export
summary.all_models <- function(object, ...) {
  dist_or_na <- function(dist, event) {
    if (event %in% names(dist)) dist[[event]] else NA_character_
  }
  df <- tibble::tibble()
  for (i in seq_along(object)) {
    model <- object[[i]]
    df_model <- data.frame(
      fit = names(object)[i],
      seeds = paste0(model$seeds, collapse = "_"),
      dist_maturity = dist_or_na(model$dist, "maturity"),
      dist_reproduction = dist_or_na(model$dist, "reproduction"),
      dist_mortality = dist_or_na(model$dist, "mortality"),
      n_parameters = nrow(model$effects),
      likelihood = model$likelihood,
      AIC = AIC(model),
      AICc = AICc(model)
    )
    if (nrow(model$effects) > 0) {
      df_model <- bind_cols(
        df_model,
        model$effects |>
          select(all_of(c("name", "estimation"))) |>
          tidyr::pivot_wider(names_from = "name", values_from = "estimation")
      )
    }
    df <- bind_rows(df, df_model)
  }

  df <- arrange(df, AICc)
  min_AICc <- min(df$AICc)
  df[["\u0394AICc"]] <- df$AICc - min_AICc
  relocate(df, any_of("\u0394AICc"), .after = "AICc")
}

#' @title Print simplified coefficient table
#'
#' @description
#' Helper function to print a clean coefficient table.
#'
#' @param df Data frame containing effects.
#' @param digits Number of digits to display
#'
#' @keywords internal
print_coef_table <- function(df, digits = 3) {
  # Simplify parameter names
  df$display_name <- sapply(seq_len(nrow(df)), function(i) {
    if (df$kind[i] == "intercept") {
      return(paste(df$parameter[i], "(Intercept)"))
    } else {
      return(paste(df$parameter[i], df$name[i]))
    }
  })

  # Format estimates
  for (i in seq_len(nrow(df))) {
    est <- sprintf("%.*f", digits, df$estimation[i])

    # Add SE if available
    if ("stderror" %in% colnames(df) && !is.na(df$stderror[i])) {
      est <- paste0(est, " (", sprintf("%.*f", digits, df$stderror[i]), ")")
    }

    cat(sprintf("  %-25s %s\n", df$display_name[i], est))
  }
}

#' @title Simple boundary check
#'
#' @description
#' Check if parameters are near boundaries
#'
#' @param object lifelihoodResults object
#' @param threshold Threshold for warning (default: 5%)
#'
#' @return Vector of parameter names near boundaries
#'
#' @keywords internal
check_boundaries_simple <- function(object, threshold = 0.05) {
  near_bounds <- c()

  for (i in seq_len(nrow(object$effects))) {
    param_name <- object$effects$name[i]
    estimate <- object$effects$estimation[i]

    bounds_row <- object$param_bounds_df[
      object$param_bounds_df$name == param_name,
    ]

    if (nrow(bounds_row) == 1) {
      lower <- bounds_row$lower
      upper <- bounds_row$upper

      if (!is.na(lower) && !is.na(upper)) {
        range <- upper - lower
        if (range > 0) {
          dist_lower <- abs(estimate - lower) / range
          dist_upper <- abs(upper - estimate) / range

          if (dist_lower < threshold || dist_upper < threshold) {
            near_bounds <- c(near_bounds, param_name)
          }
        }
      }
    }
  }

  return(near_bounds)
}

#' @title Check MCMC consistency
#'
#' @description
#' Check if MCMC estimates are consistent with MLE
#'
#' @param object lifelihoodResults object
#' @param threshold Maximum relative difference (default: 5%)
#'
#' @return TRUE if consistent, FALSE if not
#'
#' @keywords internal
check_mcmc_consistency <- function(object, threshold = 0.05) {
  consistent <- TRUE

  for (i in seq_len(nrow(object$effects))) {
    mle <- object$effects$estimation[i]
    mcmc <- object$effects$mcmc_estimation[i]

    if (!is.na(mcmc) && !is.na(mle)) {
      rel_diff <- abs(mcmc - mle) / abs(mle)
      if (rel_diff > threshold) {
        consistent <- FALSE
        break
      }
    }
  }

  return(consistent)
}
