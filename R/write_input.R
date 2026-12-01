#' @title Create the input data file from a data frame
#'
#' @description
#' Takes a data frame (the `df` argument in [as_lifelihoodData()])
#' and applies [format_row()] to each row to create the
#' input data file.
#'
#' @keywords internal
#'
#' @param df Data frame containing life-history data. It should
#' have one row per life history / observation.
#' @param sex Column name containing the sex of the observations.
#' @param sex_start Column name containing the first date of the
#' interval in which the sex was determined.
#' @param sex_end Column name containing the second date of the
#' interval in which the sex was determined.
#' @param maturity_start Column name containing the first date of
#' the interval in which the maturity was determined.
#' @param maturity_end Column name containing the second date of
#' the interval in which the maturity was determined.
#' @param matclutch Whether the maturity event (designated by
#' `maturity_start` and `maturity_end`) is a clutch event or not.
#' @param matclutch_size Column name containing the size of the
#' clutch for the maturity event. Only used (and required) if
#' `matclutch` is `TRUE`.
#' @param clutchs Vector containing the names of the clutch columns.
#' @param mortality_start Column name containing the first date of the
#' interval in which the death was determined.
#' @param mortality_end Column name containing the second date of the
#' interval in which the death was determined.
#' @param covariates Vector containing the names of the covariates.
#' @param dist One-row data frame with selected event columns from `mortality`,
#' `maturity`, and `reproduction`. Missing event columns are encoded with an
#' exponential family in the fixed-width input format.
#' @param config A complete configuration list.
#' @param temp_dir Name of the temporary directory with temporary
#' files.
#' @param right_censoring_date Value used for event intervals that were not
#' supplied because that event is not being fitted.
#'
format_dataframe_to_txt <- function(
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
) {
  placeholders <- list(
    maturity_start = maturity_start,
    maturity_end = maturity_end,
    mortality_start = mortality_start,
    mortality_end = mortality_end
  )
  missing_placeholders <- names(placeholders)[vapply(
    placeholders,
    is.null,
    logical(1)
  )]
  for (column in missing_placeholders) {
    placeholder <- paste0(".lifelihood_", column)
    df[[placeholder]] <- right_censoring_date
    placeholders[[column]] <- placeholder
  }
  maturity_start <- placeholders[["maturity_start"]]
  maturity_end <- placeholders[["maturity_end"]]
  mortality_start <- placeholders[["mortality_start"]]
  mortality_end <- placeholders[["mortality_end"]]

  all_column_names <- c(
    sex,
    sex_start,
    sex_end,
    covariates,
    maturity_start,
    maturity_end,
    mortality_start,
    mortality_end,
    clutchs
  )
  if (isTRUE(matclutch)) {
    all_column_names <- c(all_column_names, matclutch_size)
  }

  for (column_name in all_column_names) {
    if (!(column_name %in% colnames(df))) {
      matches <- agrep(
        column_name,
        colnames(df),
        value = TRUE,
        max.distance = 0.2
      )
      match <- ifelse(length(matches) > 1, matches[1], matches)

      message_display <- paste(
        "'",
        column_name,
        "'",
        " is not a column in the passed dataframe.",
        " Did you mean: ",
        match,
        "?\n",
        sep = ""
      )
      warning(message_display)
    }
  }

  formatted_rows <- apply(
    df,
    1,
    function(row) {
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
        matclutch = matclutch,
        matclutch_size = matclutch_size
      )
    }
  )

  header_line <- "*******data*********"
  formatted_rows <- c(header_line, formatted_rows)

  covar_types <- c()
  for (cov in covariates) {
    if (is.numeric(df[[cov]])) {
      covar_types <- c(covar_types, "num")
    } else {
      covar_types <- c(covar_types, "cat")
    }
  }
  config_file_info <- format_config(
    config = config,
    covariates = covariates,
    covar_types = covar_types
  )
  model_info <- c(
    "****modele******",
    paste(
      unlist(complete_dist(dist)[c("mortality", "maturity", "reproduction")]),
      collapse = " "
    ),
    config_file_info
  )
  formatted_rows <- c(model_info, formatted_rows)

  matclutch <- ifelse(matclutch, "true", "false")
  n_cat_covariates <- c()
  for (cov in covariates) {
    n_cat <- length(unique(df[[cov]]))
    n_cat_covariates <- c(n_cat_covariates, n_cat)
  }
  covariate_header <- if (length(covariates) == 0L) {
    "none"
  } else {
    c(
      paste(covariates, collapse = " "),
      paste(n_cat_covariates, collapse = " ")
    )
  }
  data_struct_info <- c(
    "*******data struct****",
    paste("matclutch", matclutch),
    covariate_header
  )
  formatted_rows <- c(data_struct_info, formatted_rows)

  path_to_data <- file.path(temp_dir, "temp_file_data_lifelihood.txt")
  writeLines(formatted_rows, con = path_to_data)
  return(path_to_data)
}


#' @title Format a data frame row for the input data file
#'
#' @description
#' Takes a row from a data frame with input data (sex, maturity,
#' clutch date and death) in interval format and transform it
#' into a large string (required format for the data input file).
#'
#' @keywords internal
#'
#' @param row A row of the data frame provided by the user
#' (`df` argument in [as_lifelihoodData()] function).
#' @param sex Column name containing the sex of the observations.
#' @param sex_start Column name containing the first date of the
#' interval in which the sex was determined.
#' @param sex_end Column name containing the second date of the
#' interval in which the sex was determined.
#' @param maturity_start Column name containing the first date of
#' the interval in which the maturity was determined.
#' @param maturity_end Column name containing the second date of
#' the interval in which the maturity was determined.
#' @param clutchs Vector containing the names of the clutch columns.
#' @param mortality_start Column name containing the first date of the
#' interval in which the death was determined.
#' @param mortality_end Column name containing the second date of the
#' interval in which the death was determined.
#' @param covariates Vector containing the names of the covariates.
#' @param matclutch Whether the maturity event is also a clutch event.
#' @param matclutch_size Column name containing the clutch size for the
#' maturity event.
#'
#' @return A string of the well formated row.
format_row <- function(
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
) {
  # add variables from covariate columns
  cov_values <- ""
  for (cov in covariates) {
    cov_values <- paste(cov_values, row[cov])
  }

  # add the sex col and maturity event
  formatted_row <- paste(
    cov_values,
    "sex",
    row[sex_start],
    row[sex_end],
    row[sex],
    "mat",
    row[maturity_start],
    row[maturity_end]
  )
  if (isTRUE(matclutch)) {
    formatted_row <- paste(formatted_row, row[matclutch_size])
  }

  # extract clutch columns dynamically
  clutch_cols <- clutchs
  for (i in seq_along(clutch_cols)[seq_along(clutch_cols) %% 3 == 1]) {
    clutch_start <- gsub("[[:space:]]", "", row[[clutch_cols[i]]])
    clutch_end <- gsub("[[:space:]]", "", row[[clutch_cols[i + 1]]])
    clutch_size <- gsub("[[:space:]]", "", row[[clutch_cols[i + 2]]])
    if (!(is.na(clutch_start) || is.na(clutch_end) || is.na(clutch_size))) {
      if (clutch_start != "NA" && clutch_end != "NA" && clutch_size != "NA") {
        formatted_row <- paste(
          formatted_row,
          "pon",
          clutch_start,
          clutch_end,
          clutch_size
        )
      }
    }
  }

  # add the death events
  mortality_start_value <- row[mortality_start]
  mortality_end_value <- row[mortality_end]
  formatted_row <- paste(
    formatted_row,
    "mor",
    mortality_start_value,
    mortality_end_value
  )

  formatted_row <- gsub("\\s+", " ", formatted_row)
  formatted_row <- sub("^\\s+", "", formatted_row)

  # return the well formatted row
  return(formatted_row)
}
