# =====================================================
# MEMBER 1: HOTELLING'S T-SQUARED MODULE (GENERIC)
# Works with any uploaded or built-in dataset
# =====================================================

library(shiny)

# Helper: find valid grouping columns (prioritizes categorical, includes
# low-cardinality numeric columns so datasets like mtcars also work)
get_group_cols <- function(df) {
  n_uniq <- sapply(df, function(x) length(unique(na.omit(x))))
  is_cat <- sapply(df, function(x) is.factor(x) || is.character(x) || is.logical(x))
  is_num <- sapply(df, is.numeric)
  
  cat_small <- names(df)[is_cat & n_uniq >= 2 & n_uniq <= 15]
  num_small <- names(df)[is_num & n_uniq >= 2 & n_uniq <= 10]
  cat_large <- names(df)[is_cat & n_uniq > 15]
  
  unique(c(cat_small, num_small, cat_large))
}

# Helper: build a unique, Shiny-safe input ID for each variable's mu0 box
make_mu_id <- function(col_name, df_names) {
  idx <- match(col_name, df_names)
  safe_nm <- gsub("[^A-Za-z0-9_]", "_", col_name)
  paste0("mu0_", idx, "_", safe_nm)
}

# Helper: ordered unique non-NA group labels as character
get_group_levels <- function(col) {
  vals <- unique(na.omit(col))
  if (is.numeric(col)) {
    as.character(sort(vals))
  } else {
    sort(as.character(vals))
  }
}

# ONE-SAMPLE HOTELLING'S T-SQUARED TEST
one_sample_hotelling <- function(data, mu0) {
  X <- as.matrix(data)
  n <- nrow(X)
  p <- ncol(X)
  
  if (length(mu0) != p) {
    stop("Length of hypothesized mean vector (mu0) must match the number of variables.")
  }
  if (n <= p) {
    stop(paste0("Sample size (n = ", n, ") must be greater than the number of variables (p = ", p, ")."))
  }
  
  sample_mean <- colMeans(X)
  S <- cov(X)
  
  S_inv <- tryCatch(
    solve(S),
    error = function(e) {
      stop("Covariance matrix is singular (variables may be constant or perfectly correlated). Remove redundant variables or use a larger sample.")
    }
  )
  
  difference <- sample_mean - mu0
  T2 <- as.numeric(n * t(difference) %*% S_inv %*% difference)
  
  F_stat <- ((n - p) / (p * (n - 1))) * T2
  df1 <- p
  df2 <- n - p
  p_value <- pf(F_stat, df1, df2, lower.tail = FALSE)
  
  list(
    mean_vector       = sample_mean,
    covariance_matrix = S,
    T2                = T2,
    F_statistic       = F_stat,
    df1               = df1,
    df2               = df2,
    p_value           = p_value
  )
}

# TWO-SAMPLE HOTELLING'S T-SQUARED TEST
two_sample_hotelling <- function(data1, data2) {
  X1 <- as.matrix(data1)
  X2 <- as.matrix(data2)
  
  n1 <- nrow(X1)
  n2 <- nrow(X2)
  p  <- ncol(X1)
  
  if (ncol(X2) != p) {
    stop("Both groups must have the same number of response variables.")
  }
  if (n1 < 2 || n2 < 2) {
    stop(paste0("Each group needs at least 2 complete observations (got n1 = ", n1, ", n2 = ", n2, ")."))
  }
  if (n1 + n2 <= p + 1) {
    stop(paste0("Combined sample size (n1 + n2 = ", n1 + n2, ") must exceed p + 1 (", p + 1, ")."))
  }
  
  mean1 <- colMeans(X1)
  mean2 <- colMeans(X2)
  
  S1 <- cov(X1)
  S2 <- cov(X2)
  
  Sp <- ((n1 - 1) * S1 + (n2 - 1) * S2) / (n1 + n2 - 2)
  
  Sp_inv <- tryCatch(
    solve(Sp),
    error = function(e) {
      stop("Pooled covariance matrix is singular (variables may be constant within groups or perfectly correlated). Remove redundant variables.")
    }
  )
  
  difference <- mean1 - mean2
  T2 <- as.numeric((n1 * n2 / (n1 + n2)) * t(difference) %*% Sp_inv %*% difference)
  
  F_stat <- ((n1 + n2 - p - 1) / (p * (n1 + n2 - 2))) * T2
  df1 <- p
  df2 <- n1 + n2 - p - 1
  p_value <- pf(F_stat, df1, df2, lower.tail = FALSE)
  
  list(
    mean_group1       = mean1,
    mean_group2       = mean2,
    pooled_covariance = Sp,
    T2                = T2,
    F_statistic       = F_stat,
    df1               = df1,
    df2               = df2,
    p_value           = p_value
  )
}

# HOTELLING MODULE UI
mod_hotelling_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    # --- ONE-SAMPLE SECTION ---
    h4("One-Sample Hotelling's T²"),
    fluidRow(
      column(
        width = 5,
        uiOutput(ns("one_vars_ui")),
        uiOutput(ns("one_group_var_ui")),
        uiOutput(ns("one_group_level_ui")),
        uiOutput(ns("one_mu0_ui")),
        br(),
        actionButton(ns("run_one"), "Run One-Sample Test", class = "btn-primary w-100")
      ),
      column(
        width = 7,
        verbatimTextOutput(ns("one_output"))
      )
    ),
    
    hr(),
    
    # --- TWO-SAMPLE SECTION ---
    h4("Two-Sample Hotelling's T²"),
    fluidRow(
      column(
        width = 5,
        uiOutput(ns("two_group_var_ui")),
        uiOutput(ns("two_groups_ui")),
        uiOutput(ns("two_vars_ui")),
        br(),
        actionButton(ns("run_two"), "Run Two-Sample Test", class = "btn-primary w-100")
      ),
      column(
        width = 7,
        verbatimTextOutput(ns("two_output"))
      )
    )
  )
}

# HOTELLING MODULE SERVER
mod_hotelling_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ---------- ONE-SAMPLE DYNAMIC CONTROLS ----------
    output$one_vars_ui <- renderUI({
      df <- req(data())
      num_cols <- names(df)[sapply(df, is.numeric)]
      validate(need(length(num_cols) >= 2, "Dataset must contain at least 2 numeric variables."))
      
      selectizeInput(
        ns("one_vars"),
        "Numeric Response Variables (p ≥ 2):",
        choices  = num_cols,
        selected = head(num_cols, min(4, length(num_cols))),
        multiple = TRUE
      )
    })
    
    output$one_group_var_ui <- renderUI({
      df <- req(data())
      grp_cols <- get_group_cols(df)
      choices  <- c("None (Use All Rows)" = "__ALL__", setNames(grp_cols, grp_cols))
      selectInput(
        ns("one_group_var"),
        "Optional Subset by Group:",
        choices  = choices,
        selected = "__ALL__"
      )
    })
    
    output$one_group_level_ui <- renderUI({
      df <- req(data())
      grp_var <- input$one_group_var
      if (is.null(grp_var) || grp_var == "__ALL__" || !(grp_var %in% names(df))) {
        return(NULL)
      }
      lvls <- get_group_levels(df[[grp_var]])
      selectInput(
        ns("one_group_level"),
        paste0("Select ", grp_var, " Level:"),
        choices  = lvls,
        selected = lvls[1]
      )
    })
    
    output$one_mu0_ui <- renderUI({
      df <- req(data())
      vars <- intersect(input$one_vars, names(df))
      if (length(vars) == 0) {
        return(helpText("Select at least 2 numeric variables to enter hypothesized means (μ₀)."))
      }
      
      inputs <- lapply(vars, function(v) {
        in_id <- make_mu_id(v, names(df))
        prev  <- isolate(input[[in_id]])
        default_val <- if (!is.null(prev) && is.finite(prev)) {
          prev
        } else {
          m <- mean(df[[v]], na.rm = TRUE)
          if (is.finite(m)) signif(m, 3) else 0
        }
        column(
          width = 6,
          numericInput(ns(in_id), label = paste0("μ₀ (", v, "):"), value = default_val)
        )
      })
      
      tagList(
        tags$label("Hypothesized Mean Vector (μ₀):", class = "fw-semibold mb-1"),
        helpText("Pre-filled near each variable's sample mean; edit to test your hypothesized values."),
        do.call(fluidRow, inputs)
      )
    })
    
    # ---------- ONE-SAMPLE CALCULATION ----------
    one_result <- eventReactive(input$run_one, {
      df <- req(data())
      vars <- intersect(input$one_vars, names(df))
      
      validate(
        need(length(vars) >= 2, "Please select at least 2 numeric variables for One-Sample Hotelling's T².")
      )
      
      # Optional subset filter
      if (!is.null(input$one_group_var) &&
          input$one_group_var != "__ALL__" &&
          input$one_group_var %in% names(df)) {
        req(input$one_group_level)
        grp_col <- as.character(df[[input$one_group_var]])
        df <- df[!is.na(grp_col) & grp_col == input$one_group_level, , drop = FALSE]
      }
      
      sub_df <- na.omit(df[, vars, drop = FALSE])
      validate(
        need(
          nrow(sub_df) > length(vars),
          paste0("Need more complete rows (n) than selected variables (p = ", length(vars), "). Currently n = ", nrow(sub_df), ".")
        )
      )
      
      sds <- apply(sub_df, 2, sd)
      validate(
        need(
          all(is.finite(sds) & sds > 0),
          paste0(
            "Constant (zero-variance) variable(s) found: ",
            paste(vars[!is.finite(sds) | sds == 0], collapse = ", "),
            ". Please remove them from the selection."
          )
        )
      )
      
      mu0 <- sapply(vars, function(v) {
        val <- input[[make_mu_id(v, names(data()))]]
        if (is.null(val)) NA_real_ else as.numeric(val)
      })
      validate(
        need(
          length(mu0) == length(vars) && all(is.finite(mu0)),
          "Please enter valid numeric values for all hypothesized means (μ₀)."
        )
      )
      
      tryCatch(
        one_sample_hotelling(sub_df, mu0),
        error = function(e) validate(need(FALSE, e$message))
      )
    })
    
    output$one_output <- renderPrint({
      one_result()
    })
    
    # ---------- TWO-SAMPLE DYNAMIC CONTROLS ----------
    output$two_group_var_ui <- renderUI({
      df <- req(data())
      grp_cols <- get_group_cols(df)
      validate(
        need(
          length(grp_cols) >= 1,
          "No valid grouping variable found (need a categorical column or a numeric column with 2–10 unique values)."
        )
      )
      selectInput(
        ns("two_group_var"),
        "Grouping Variable:",
        choices  = grp_cols,
        selected = grp_cols[1]
      )
    })
    
    output$two_groups_ui <- renderUI({
      df <- req(data())
      grp_var <- input$two_group_var
      req(grp_var, grp_var %in% names(df))
      
      lvls <- get_group_levels(df[[grp_var]])
      validate(need(length(lvls) >= 2, "Selected grouping variable needs at least 2 distinct levels."))
      
      fluidRow(
        column(
          width = 6,
          selectInput(ns("two_grp1"), "Group 1:", choices = lvls, selected = lvls[1])
        ),
        column(
          width = 6,
          selectInput(ns("two_grp2"), "Group 2:", choices = lvls, selected = lvls[2])
        )
      )
    })
    
    output$two_vars_ui <- renderUI({
      df <- req(data())
      num_cols <- names(df)[sapply(df, is.numeric)]
      grp_var  <- input$two_group_var
      avail    <- if (!is.null(grp_var) && grp_var %in% num_cols) {
        setdiff(num_cols, grp_var)
      } else {
        num_cols
      }
      validate(need(length(avail) >= 2, "Need at least 2 numeric response variables (excluding the grouping variable)."))
      
      prev <- isolate(input$two_vars)
      sel  <- if (!is.null(prev) && length(intersect(prev, avail)) >= 2) {
        intersect(prev, avail)
      } else {
        head(avail, min(4, length(avail)))
      }
      
      selectizeInput(
        ns("two_vars"),
        "Numeric Response Variables (p ≥ 2):",
        choices  = avail,
        selected = sel,
        multiple = TRUE
      )
    })
    
    # ---------- TWO-SAMPLE CALCULATION ----------
    two_result <- eventReactive(input$run_two, {
      df <- req(data())
      grp_var <- input$two_group_var
      validate(
        need(!is.null(grp_var) && grp_var %in% names(df), "Please select a valid grouping variable.")
      )
      req(input$two_grp1, input$two_grp2)
      validate(
        need(input$two_grp1 != input$two_grp2, "Group 1 and Group 2 must be different levels.")
      )
      
      vars <- intersect(input$two_vars, names(df))
      validate(
        need(length(vars) >= 2, "Please select at least 2 numeric variables for Two-Sample Hotelling's T².")
      )
      
      grp_col <- as.character(df[[grp_var]])
      data1 <- na.omit(df[!is.na(grp_col) & grp_col == input$two_grp1, vars, drop = FALSE])
      data2 <- na.omit(df[!is.na(grp_col) & grp_col == input$two_grp2, vars, drop = FALSE])
      
      validate(
        need(
          nrow(data1) >= 2 && nrow(data2) >= 2,
          paste0("Each group needs at least 2 complete rows (got n1 = ", nrow(data1), ", n2 = ", nrow(data2), ").")
        ),
        need(
          nrow(data1) + nrow(data2) > length(vars) + 1,
          paste0("Combined sample size (", nrow(data1) + nrow(data2), ") must exceed p + 1 (", length(vars) + 1, ").")
        )
      )
      
      tryCatch(
        two_sample_hotelling(data1, data2),
        error = function(e) validate(need(FALSE, e$message))
      )
    })
    
    output$two_output <- renderPrint({
      two_result()
    })
    
    # Return reactive results for Member 4 (Conclusions) & Member 5 (CSV Export)
    return(list(
      one = one_result,
      two = two_result
    ))
  })
}
  