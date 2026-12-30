# validation_helpers.R
# Member 4: Input validation helpers
#
# These functions are intended to be called from Shiny server/render functions.
# Shiny's req(), validate(), and need() are deliberately called inside the
# functions, not when this file is sourced.

# Check that a dataset exists and contains enough observations.
validate_dataset <- function(data, min_rows = 2) {
  shiny::req(data)
  shiny::validate(
    shiny::need(is.data.frame(data), "The input must be a data frame."),
    shiny::need(nrow(data) >= min_rows,
                paste("The dataset must contain at least", min_rows, "rows."))
  )
  invisible(TRUE)
}


# Check that selected columns exist, are numeric, and contain finite values.
validate_numeric_variables <- function(data, variables, min_variables = 2) {
  shiny::req(data, variables)
  shiny::validate(
    shiny::need(is.data.frame(data), "The input must be a data frame."),
    shiny::need(length(variables) >= min_variables,
                paste("Select at least", min_variables, "numeric variables.")),
    shiny::need(all(variables %in% names(data)),
                "One or more selected variables do not exist in the dataset.")
  )

  if (all(variables %in% names(data))) {
    numeric_columns <- vapply(data[variables], is.numeric, logical(1))
    shiny::validate(
      shiny::need(all(numeric_columns),
                  "All selected variables must be numeric."),
      shiny::need(
        all(vapply(data[variables], function(x) all(is.finite(x)), logical(1))),
        "Selected numeric variables must not contain NA, NaN, or infinite values."
      )
    )
  }

  invisible(TRUE)
}


# Check that a grouping column exists and has the required number of groups.
validate_group_variable <- function(data, group_variable, exact_groups = NULL) {
  shiny::req(data, group_variable)
  shiny::validate(
    shiny::need(is.data.frame(data), "The input must be a data frame."),
    shiny::need(group_variable %in% names(data),
                "The selected grouping variable was not found.")
  )

  if (group_variable %in% names(data)) {
    group_values <- data[[group_variable]]
    number_groups <- length(unique(stats::na.omit(group_values)))

    shiny::validate(
      shiny::need(number_groups >= 2,
                  "The grouping variable must contain at least two groups.")
    )

    if (!is.null(exact_groups)) {
      shiny::validate(
        shiny::need(number_groups == exact_groups,
                    paste("The grouping variable must contain exactly",
                          exact_groups, "groups."))
      )
    }
  }

  invisible(TRUE)
}


# Check that the significance level is valid.
validate_alpha <- function(alpha) {
  shiny::req(alpha)
  shiny::validate(
    shiny::need(
      length(alpha) == 1 && is.numeric(alpha) &&
        is.finite(alpha) && alpha > 0 && alpha < 1,
      "Significance level alpha must be a single number between 0 and 1."
    )
  )
  invisible(TRUE)
}


# Validation for a one-sample Hotelling's T-squared test.
validate_hotelling_data <- function(data, variables, mu0 = NULL) {
  validate_dataset(data, min_rows = 2)
  validate_numeric_variables(data, variables, min_variables = 2)

  p <- length(variables)
  n <- nrow(data)

  shiny::validate(
    shiny::need(n > p,
                "For one-sample Hotelling's test, sample size n must be greater than the number of variables p.")
  )

  if (n > p && all(variables %in% names(data))) {
    covariance_matrix <- stats::cov(data[variables])
    shiny::validate(
      shiny::need(
        qr(covariance_matrix)$rank == p,
        "The covariance matrix is singular. Check for duplicate or linearly dependent variables."
      )
    )
  }

  if (!is.null(mu0)) {
    shiny::validate(
      shiny::need(
        is.numeric(mu0) && length(mu0) == p && all(is.finite(mu0)),
        paste("The hypothesised mean vector mu0 must contain", p,
              "finite numeric values.")
      )
    )
  }

  invisible(TRUE)
}


# Validation for a two-sample Hotelling's T-squared test.
validate_two_sample_data <- function(data1, data2, variables) {
  validate_dataset(data1, min_rows = 2)
  validate_dataset(data2, min_rows = 2)
  validate_numeric_variables(data1, variables, min_variables = 2)
  validate_numeric_variables(data2, variables, min_variables = 2)

  p <- length(variables)
  n1 <- nrow(data1)
  n2 <- nrow(data2)

  shiny::validate(
    shiny::need(
      n1 + n2 > p + 1,
      "The combined sample size must be greater than p + 1."
    )
  )

  if (n1 + n2 > p + 1) {
    s1 <- stats::cov(data1[variables])
    s2 <- stats::cov(data2[variables])
    pooled_covariance <- ((n1 - 1) * s1 + (n2 - 1) * s2) /
      (n1 + n2 - 2)

    shiny::validate(
      shiny::need(
        qr(pooled_covariance)$rank == p,
        "The pooled covariance matrix is singular. Check the selected variables."
      )
    )
  }

  invisible(TRUE)
}


# Validation for one-way MANOVA.
validate_manova_data <- function(data, response_variables, group_variable) {
  validate_dataset(data, min_rows = 2)
  validate_numeric_variables(data, response_variables, min_variables = 2)
  validate_group_variable(data, group_variable)

  selected <- data[, c(response_variables, group_variable), drop = FALSE]
  selected <- stats::na.omit(selected)
  selected[[group_variable]] <- as.factor(selected[[group_variable]])

  p <- length(response_variables)
  g <- nlevels(selected[[group_variable]])
  n <- nrow(selected)

  shiny::validate(
    shiny::need(n > g,
                "After removing missing values, there are too few observations for the number of groups."),
    shiny::need(g >= 2,
                "MANOVA requires at least two groups."),
    shiny::need(
      all(table(selected[[group_variable]]) > p),
      "Each group must have more observations than the number of response variables."
    ),
    shiny::need(
      n > p + g,
      "There are too few complete observations for the selected MANOVA model."
    )
  )

  invisible(selected)
}
