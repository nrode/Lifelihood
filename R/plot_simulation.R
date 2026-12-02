#' @title Plot estimator properties
#'
#' @description
#' Displays the distribution of simulated estimation errors, together with
#' empirical confidence interval coverage. Each small point is one simulated
#' dataset, the violin summarises their distribution, and the white point
#' marks their mean, which is the estimator bias. The spread of the cloud is
#' the precision of the estimator.
#'
#' The violin is only meaningful with enough replicates. With fewer than
#' roughly 20 seeds in [parallel_simulation()], read the individual points
#' rather than the shape.
#'
#' @param simulation Output of [parallel_simulation()] with
#'   `estimator_properties = TRUE`.
#' @param relative Logical. Whether to scale errors by the absolute value of
#'   the reference coefficient.
#' @param coverage Confidence interval method used for the coverage labels.
#'   `"auto"` (the default) uses MCMC coverage when available, then standard
#'   error coverage, then `"none"`.
#'
#' @import ggplot2
#'
#' @return A `ggplot` object.
#' @export
plot_estimator_properties <- function(
  simulation,
  relative = TRUE,
  coverage = c("auto", "mcmc", "se", "none")
) {
  coverage <- match.arg(coverage)

  properties <- simulation$estimator_properties
  expected <- properties$expected

  if (relative && any(expected == 0, na.rm = TRUE)) {
    warning(
      "Relative bias is undefined for zero reference coefficients."
    )
  }

  coverage <- validate_coverage_arg(simulation, coverage)

  effect_names <- rownames(properties)

  # Estimates from all simulations
  estimates <- simulation$estimated_effects |>
    tibble::rownames_to_column("effect") |>
    tidyr::pivot_longer(
      -effect,
      names_to = "sim",
      values_to = "estimate"
    ) |>
    mutate(
      expected = properties$expected[match(effect, effect_names)],
      error = estimate - expected,
      value = if (relative) error / abs(expected) else error,
      effect = factor(effect, levels = rev(effect_names))
    )

  summary_df <- properties |>
    mutate(
      effect = factor(effect_names, levels = effect_names),
      value = if (relative) relative_bias else bias
    )

  p <- ggplot(estimates, aes(y = effect, x = value)) +
    geom_vline(xintercept = 0, linetype = "dotted") +
    geom_violin(
      aes(group = effect),
      orientation = "y",
      fill = "grey70",
      colour = NA,
      width = 5
    ) +
    geom_point(
      position = position_jitter(height = 0.08, width = 0, seed = 1L),
      size = 0.6,
      alpha = 0.4
    ) +
    geom_point(
      data = summary_df,
      shape = 21,
      fill = "white",
      size = 2.5
    ) +
    labs(
      y = NULL,
      x = if (relative) "Relative Error" else "Error"
    ) +
    theme_classic() +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      axis.ticks.y = element_blank()
    )

  ci_coverage <- switch(
    coverage,
    mcmc = properties$mcmc_ci_coverage,
    se = properties$se_ci_coverage,
    none = NULL
  )

  if (!is.null(ci_coverage)) {
    summary_df$coverage_label <- ifelse(
      is.na(ci_coverage),
      "NA",
      sprintf("%.1f%%", 100 * ci_coverage)
    )

    p <- p +
      geom_text(
        data = summary_df,
        aes(y = effect, x = Inf, label = coverage_label),
        inherit.aes = FALSE,
        hjust = 1.5,
        size = 3
      ) +
      labs(
        subtitle = "Labels: proportion of refit estimate within the original confidence intervals"
      )
  }

  p +
    labs(title = "Estimator Properties") +
    scale_x_continuous(expand = expansion(mult = c(0.1, 0.25)))
}

#' @keywords internal
validate_coverage_arg <- function(simulation, coverage) {
  if (coverage == "auto") {
    coverage <- if (
      !is.null(simulation$estimator_properties$mcmc_ci_coverage)
    ) {
      "mcmc"
    } else if (!is.null(simulation$estimator_properties$se_ci_coverage)) {
      "se"
    } else {
      "none"
    }
  } else if (
    # jarl-ignore vector_logic: performance are fine here
    coverage == "mcmc" &
      is.null(simulation$estimator_properties$mcmc_ci_coverage)
  ) {
    warning(
      "MCMC not fitted, coverage cannot be estimated. Refit `lifelihood()` model with MCMC > 0."
    )
    coverage <- "none"
  } else if (
    # jarl-ignore vector_logic: performance are fine here
    coverage == "se" &
      is.null(simulation$estimator_properties$se_ci_coverage)
  ) {
    warning(
      "SE not fitted, coverage cannot be estimated. Refit `lifelihood()` model with se.fit=TRUE."
    )
    coverage <- "none"
  }

  coverage
}
