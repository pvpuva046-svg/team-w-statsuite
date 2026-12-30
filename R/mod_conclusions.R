# mod_conclusions.R
# Member 4: Automated Conclusions
#
# Source this file after the analysis modules:
# source("R/mod_conclusions.R")
#
# The functions below turn test results into plain-English conclusions.
# They do not run the statistical tests themselves.

generate_conclusion <- function(
  test_name,
  statistic_name,
  statistic,
  F_value,
  df1,
  df2,
  p_value,
  alpha = 0.05
) {
  # Basic input checks (base R, so this function can also be tested in Console).
  if (length(alpha) != 1 || !is.numeric(alpha) ||
      !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    stop("alpha must be one finite number between 0 and 1.", call. = FALSE)
  }

  numeric_values <- list(
    statistic = statistic,
    F_value = F_value,
    df1 = df1,
    df2 = df2,
    p_value = p_value
  )

  for (nm in names(numeric_values)) {
    x <- numeric_values[[nm]]
    if (length(x) != 1 || !is.numeric(x) || !is.finite(x)) {
      stop(paste0(nm, " must be one finite numeric value."), call. = FALSE)
    }
  }

  if (df1 <= 0 || df2 <= 0) {
    stop("Degrees of freedom must be greater than zero.", call. = FALSE)
  }
  if (p_value < 0 || p_value > 1) {
    stop("p_value must be between 0 and 1.", call. = FALSE)
  }

  decision <- if (p_value < alpha) "Reject H0" else "Fail to Reject H0"

  interpretation <- if (p_value < alpha) {
    paste0(
      "Since the p-value (", format.pval(p_value, digits = 4),
      ") is less than alpha (", alpha,
      "), there is sufficient statistical evidence to reject the null hypothesis."
    )
  } else {
    paste0(
      "Since the p-value (", format.pval(p_value, digits = 4),
      ") is greater than or equal to alpha (", alpha,
      "), there is insufficient statistical evidence to reject the null hypothesis."
    )
  }

  paste0(
    "Test: ", test_name, "\n",
    statistic_name, ": ", round(statistic, 4), "\n",
    "Approximate F: ", round(F_value, 4), "\n",
    "Degrees of freedom: (", df1, ", ", df2, ")\n",
    "p-value: ", format.pval(p_value, digits = 4), "\n",
    "Significance level (alpha): ", alpha, "\n",
    "Decision: ", decision, "\n",
    "Conclusion: ", interpretation
  )
}


# One-sample Hotelling's T-squared result.
# Expected result fields: T2, F_statistic, df1, df2, p_value.
hotelling_one_conclusion <- function(result, alpha = 0.05) {
  required <- c("T2", "F_statistic", "df1", "df2", "p_value")
  missing_fields <- setdiff(required, names(result))

  if (length(missing_fields) > 0) {
    stop(
      paste("Missing field(s) in one-sample Hotelling result:",
            paste(missing_fields, collapse = ", ")),
      call. = FALSE
    )
  }

  generate_conclusion(
    test_name = "One-Sample Hotelling's T-squared Test",
    statistic_name = "T-squared",
    statistic = result$T2,
    F_value = result$F_statistic,
    df1 = result$df1,
    df2 = result$df2,
    p_value = result$p_value,
    alpha = alpha
  )
}


# Two-sample Hotelling's T-squared result.
# Expected result fields: T2, F_statistic, df1, df2, p_value.
hotelling_two_conclusion <- function(result, alpha = 0.05) {
  required <- c("T2", "F_statistic", "df1", "df2", "p_value")
  missing_fields <- setdiff(required, names(result))

  if (length(missing_fields) > 0) {
    stop(
      paste("Missing field(s) in two-sample Hotelling result:",
            paste(missing_fields, collapse = ", ")),
      call. = FALSE
    )
  }

  generate_conclusion(
    test_name = "Two-Sample Hotelling's T-squared Test",
    statistic_name = "T-squared",
    statistic = result$T2,
    F_value = result$F_statistic,
    df1 = result$df1,
    df2 = result$df2,
    p_value = result$p_value,
    alpha = alpha
  )
}


# MANOVA conclusions for the four commonly reported multivariate statistics.
# 'model' must be an object returned by stats::manova().
manova_conclusions <- function(model, alpha = 0.05) {
  if (length(alpha) != 1 || !is.numeric(alpha) ||
      !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    stop("alpha must be one finite number between 0 and 1.", call. = FALSE)
  }

  tests <- c("Pillai", "Wilks", "Hotelling-Lawley", "Roy")

  output <- lapply(tests, function(test_name) {
    stats_table <- summary(model, test = test_name)$stats

    if (is.null(stats_table) || nrow(stats_table) < 1 ||
        ncol(stats_table) < 6) {
      stop(
        paste("Could not extract the MANOVA statistics for", test_name),
        call. = FALSE
      )
    }

    # In summary.manova(), the columns are:
    # Df, test statistic, approx F, num Df, den Df, Pr(>F).
    statistic <- as.numeric(stats_table[1, 2])
    f_value <- as.numeric(stats_table[1, 3])
    df1 <- as.numeric(stats_table[1, 4])
    df2 <- as.numeric(stats_table[1, 5])
    p_value <- as.numeric(stats_table[1, 6])

    generate_conclusion(
      test_name = paste("MANOVA", test_name, "Test"),
      statistic_name = paste(test_name, "statistic"),
      statistic = statistic,
      F_value = f_value,
      df1 = df1,
      df2 = df2,
      p_value = p_value,
      alpha = alpha
    )
  })

  names(output) <- tests
  output
}
