#' @title Simulate from a fitted model and refit it on the simulated data
#'
#' @param results A fitted `lifelihoodResults` object.
#' @param seed Integer seed for simulation and refitting.
#' @param visits Optional visit schedule used to censor the simulated events.
#' @param n_fit Number of optimization runs per simulated dataset.
#'
#' @return A fitted `lifelihoodResults` object for the simulated dataset.
#' @keywords internal
compare_simulation_with_model <- function(
  results,
  seed,
  visits,
  n_fit
) {
  withr::with_seed(seed, {
    events <- unique(results$effects$event)
    simulation <- simulate_life_history(
      results,
      event = events,
      visits = visits
    )

    simulated_data <- results$lifelihoodData
    censoring_date <- simulated_data$right_censoring_date
    for (event in intersect(events, c("maturity", "mortality"))) {
      columns <- paste0(event, c("_start", "_end"))
      if (is.null(visits)) {
        intervals <- to_integer_intervals(
          simulation[[columns[1]]],
          censoring_date
        )
        simulation[columns] <- intervals
      } else {
        simulation[[columns[2]]][is.na(simulation[[columns[
          2
        ]]])] <- censoring_date
      }
      simulated_data[columns] <- as.list(columns)
    }

    if ("reproduction" %in% events) {
      clutch_starts <- grep(
        "^clutch_start_[0-9]+$",
        names(simulation),
        value = TRUE
      )
      slots <- sub("^clutch_start_", "", clutch_starts)
      simulated_data$clutchs <- unlist(lapply(slots, function(slot) {
        paste0(c("clutch_start_", "clutch_end_", "clutch_size_"), slot)
      }))
      if (is.null(visits)) {
        for (start in clutch_starts) {
          end <- sub("start", "end", start)
          intervals <- to_integer_intervals(
            simulation[[start]],
            censoring_date,
            keep_na = TRUE
          )
          simulation[c(start, end)] <- intervals
        }
      }
    }

    simulated_data$df[names(simulation)] <- simulation
    lifelihood(
      lifelihoodData = simulated_data,
      config = results$config,
      param_bounds_df = results$param_bounds_df,
      n_fit = n_fit,
      prob = if (is.null(results$mcmc_prob)) {
        c(0.025, 0.975)
      } else {
        results$mcmc_prob
      },
      raise_estimation_warning = FALSE
    )
  })
}

#' @title Assess estimation quality by simulation
#'
#' @description
#' Runs a parametric bootstrap. For each seed, [simulate_life_history()] simulates
#' a dataset from the fitted model and [lifelihood()] refits the same model.
#' Each original coefficient serves as the reference value for that effect.
#'
#' @param results A fitted `lifelihoodResults` object from [lifelihood()].
#'   Group-by-group fits and fits with `matclutch = TRUE` are unsupported.
#' @param parallel_seeds A non-empty vector of integers. Each seed controls
#'   both simulation and refitting for one replicate.
#' @param visits Optional visit schedule, as documented in
#'   [simulate_life_history()]. With `NULL` (the default), simulated event ages
#'   are rounded outward to integer bounds for fitting.
#' @param estimator_properties Logical. Whether to compute estimator properties
#'   in addition to the simulated estimates.
#' @param n_fit Number of optimization runs per simulated dataset. Defaults to 3.
#'
#' @return
#' With `estimator_properties = FALSE`, a data frame of simulated estimates
#' with one row per effect and one column per seed, named `sim_1`, `sim_2`
#' and so on. Row names are the effect names.
#'
#' With `estimator_properties = TRUE`, a list of two data frames:
#' `estimated_effects`, exactly as described above, and
#' `estimator_properties`, which has one row per effect in the same order and
#' the following columns:
#'
#' - `expected`: the original fitted coefficient, used as the reference value
#'   for that effect.
#' - `bias`: mean simulated estimate minus `expected`.
#' - `mse`: mean squared difference between the simulated estimates and
#'   `expected`.
#' - `variance`: sample variance of the simulated estimates, using the
#'   `n - 1` denominator; `NA` with only one replicate.
#' - `mcmc_ci_coverage`: present only when the original fit used `MCMC > 0`.
#' - `se_ci_coverage`: present only when the original fit used
#'   `se.fit = TRUE`.
#' - `relative_bias`: `bias` divided by `abs(expected)`, with non-finite
#'   values replaced by `NA`, which happens when `expected` is zero.
#'
#' Both coverage columns hold the proportion of simulated estimates falling
#' inside the original fit's confidence interval for that effect, or `NA`
#' when that interval is unavailable. `mcmc_ci_coverage` uses the original
#' fit's MCMC interval, at the quantile probabilities that fit requested.
#' `se_ci_coverage` uses the original estimate plus or minus 1.96 standard
#' errors. Note that this is the proportion of estimates covered by one fixed
#' interval, not the usual simulation-study coverage of a reference value by
#' each replicate's own interval.
#' @export
parallel_simulation <- function(
  results,
  parallel_seeds,
  visits = NULL,
  estimator_properties = FALSE,
  n_fit = 3
) {
  check_lifelihoodResults(results)
  if (
    !is.numeric(parallel_seeds) ||
      is.complex(parallel_seeds) ||
      length(parallel_seeds) == 0 ||
      anyNA(parallel_seeds) ||
      !all(is.finite(parallel_seeds)) ||
      any(abs(parallel_seeds) > .Machine$integer.max) ||
      any(parallel_seeds != trunc(parallel_seeds))
  ) {
    stop(
      "`parallel_seeds` must be a non-empty vector of integers.",
      call. = FALSE
    )
  }
  if (
    !is.numeric(n_fit) ||
      is.complex(n_fit) ||
      length(n_fit) != 1 ||
      is.na(n_fit) ||
      !is.finite(n_fit) ||
      n_fit < 1 ||
      n_fit != trunc(n_fit)
  ) {
    stop("`n_fit` must be a single positive integer.", call. = FALSE)
  }
  if (
    isTRUE(results$group_by_group) || isTRUE(results$lifelihoodData$matclutch)
  ) {
    stop(
      "Group-by-group fits and fits with `matclutch = TRUE` are unsupported.",
      call. = FALSE
    )
  }

  expected <- coef(results)
  effect_names <- names(expected)
  MCMC <- if (estimator_properties && isTRUE(results$MCMC > 0)) {
    results$MCMC
  } else {
    0
  }
  se.fit <- estimator_properties && isTRUE(results$se.fit)
  simulations <- lapply(parallel_seeds, function(seed) {
    fit <- compare_simulation_with_model(
      results,
      seed,
      visits,
      n_fit
    )
    fit_effects <- coef(fit)[effect_names]

    output <- list(estimate = fit_effects)
    if (MCMC > 0) {
      ci <- results$mcmc_ci
      output$mcmc_covered <- rep(NA, length(expected))
      if (!is.null(ci)) {
        ci <- ci[match(effect_names, ci$name), ]
        output$mcmc_covered <- ci$mcmc_lower <= fit_effects &
          fit_effects <= ci$mcmc_upper
      }
    }
    if (se.fit) {
      output$se_covered <- rep(NA, length(expected))
      if (!is.null(results$se)) {
        margin <- stats::qnorm(0.975) * results$se[effect_names]
        output$se_covered <- abs(fit_effects - expected) <= margin
      }
    }
    output
  })

  estimates <- do.call(cbind, lapply(simulations, "[[", "estimate"))
  colnames(estimates) <- paste0("sim_", seq_along(simulations))
  estimated_effects <- as.data.frame(estimates)
  if (!estimator_properties) {
    return(estimated_effects)
  }

  errors <- estimates - expected
  bias <- rowMeans(errors)
  n <- length(parallel_seeds)
  output <- list(
    estimated_effects = estimated_effects,
    estimator_properties = data.frame(
      expected = expected,
      bias = bias,
      mse = rowMeans(errors^2),
      variance = if (n > 1) {
        rowMeans((errors - bias)^2) * n / (n - 1)
      } else {
        rep(NA_real_, length(expected))
      }
    )
  )

  # Compute the proportion of estimates within the confidence interval
  coverage <- function(field) {
    intervals <- do.call(cbind, lapply(simulations, "[[", field))
    proportion <- rowMeans(intervals, na.rm = TRUE)
    proportion[is.nan(proportion)] <- NA_real_
    stats::setNames(proportion, effect_names)
  }

  if (MCMC > 0) {
    output$estimator_properties$mcmc_ci_coverage <- coverage("mcmc_covered")
  }
  if (se.fit) {
    output$estimator_properties$se_ci_coverage <- coverage("se_covered")
  }

  output$estimator_properties <- output$estimator_properties |>
    mutate(
      relative_bias = bias / abs(expected),
      relative_bias = ifelse(is.infinite(relative_bias), NA, relative_bias)
    )

  output
}
