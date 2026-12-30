# ==============================================================================
# MODULE 2: DESCRIPTIVE STATISTICS & UPDATED USER GUIDE (StatSuite v2.0)
# File: TEAM W app/R/module2_stats.R
# ==============================================================================

library(shiny)
library(bslib)
library(DT)

# ------------------------------------------------------------------------------
# 1. DESCRIPTIVE STATISTICS UI (m2_ui)
# ------------------------------------------------------------------------------
m2_ui <- layout_sidebar(
  sidebar = sidebar(
    title = "Variable Selection",
    width = 300,
    helpText("All matching variables from Data Setup are pre-selected. Add or remove columns to update the tables."),
    uiOutput("m2_quant_selector"),
    hr(),
    uiOutput("m2_qual_selector")
  ),
  layout_columns(
    col_widths = c(12, 12),
    card(
      full_screen = TRUE,
      card_header(
        tags$span(icon("calculator"), tags$strong(" Quantitative Summary Statistics"))
      ),
      card_body(
        DT::DTOutput("m2_quant_table")
      )
    ),
    card(
      full_screen = TRUE,
      card_header(
        tags$span(icon("list-ul"), tags$strong(" Qualitative Summary Statistics"))
      ),
      card_body(
        DT::DTOutput("m2_qual_table")
      )
    )
  )
)

# ------------------------------------------------------------------------------
# 2. UPDATED IN-APP USER GUIDE UI (m2_guide_ui) — v1.0 + v2.0
# ------------------------------------------------------------------------------
m2_guide_ui <- tagList(
  card(
    card_header(
      tags$span(
        icon("book-open"),
        tags$strong(" StatSuite v2.0 — User Guide & Onboarding"),
        tags$span("TEAM W", class = "badge bg-primary ms-2", style = "font-size: 0.72em;")
      )
    ),
    card_body(
      p(
        "Welcome to ", strong("StatSuite v2.0"),
        ", your unified R Shiny application combining the original v1.0 univariate suite ",
        "with the v2.0 multivariate inference modules. Toggle between light and dark mode ",
        "using the switch at the top right, and use the expand icon on result cards to view ",
        "tables or plots full screen."
      ),
      layout_columns(
        col_widths = c(4, 4, 4),
        card(
          class = "border-primary",
          card_body(
            h6(icon("database"), " Step 1: Load Data Once"),
            p(
              "Start in ", strong("Data Setup"),
              " to pick a built-in demo dataset (", tags$code("iris"), " or ", tags$code("mtcars"),
              ") or upload a ", tags$code(".csv"),
              " file. All v1.0 and v2.0 dropdowns update automatically.",
              class = "mb-0 small"
            )
          )
        ),
        card(
          class = "border-info",
          card_body(
            h6(icon("flask"), " Step 2: Explore v1.0 Suite"),
            p(
              "Run Descriptive Statistics, Dynamic Histograms/Bar Charts, One- & Two-Sample ",
              "t-/z-Tests, and Correlation/Regression with 4-panel residual diagnostics.",
              class = "mb-0 small"
            )
          )
        ),
        card(
          class = "border-success",
          card_body(
            h6(icon("layer-group"), " Step 3: Run v2.0 Inference"),
            p(
              "Use generic Hotelling's T², One-Way MANOVA, and 95% Confidence Ellipses, ",
              "then read automated conclusions and export CSV summaries.",
              class = "mb-0 small"
            )
          )
        )
      )
    )
  ),
  
  accordion(
    open = "Data Setup & Preparation",
    multiple = TRUE,
    
    accordion_panel(
      "Data Setup & Preparation",
      icon = icon("database"),
      tags$ol(
        tags$li(strong("Check KPI Value Boxes:"), " Confirm ", strong("Observations (N)"), ", ",
                strong("Total Variables"), ", and ", strong("Numeric Variables"),
                " at the top of ", strong("Data Setup"), "."),
        tags$li(strong("Choose Dataset Source:"), " Select a built-in demo dataset (",
                tags$code("iris"), " or ", tags$code("mtcars"), ") or switch to ",
                strong("Upload CSV File"), " and upload your ", tags$code(".csv"), " file."),
        tags$li(strong("Clean Numeric Columns:"), " Avoid text values (such as ",
                tags$code('"UNKNOWN"'), " or ", tags$code('"ERROR"'),
                ") inside continuous columns—text causes R to treat the column as categorical."),
        tags$li(strong("Confirm Load:"), " Watch for the toast notification showing rows × columns and ",
                "inspect the preview table headers before running tests.")
      )
    ),
    
    accordion_panel(
      "v1.0 Suite — Univariate & Bivariate Modules",
      icon = icon("flask"),
      tags$ul(
        tags$li(strong("Descriptive Statistics:"), " Select one or more numerical and categorical variables ",
                "(all matching columns are pre-selected). Quantitative tables report Count (n), Mean, Median, ",
                "Std Dev, Variance, Minimum, and Maximum; qualitative tables report Category, Frequency, and Percentage (%)."),
        tags$li(strong("Dynamic Visualizations:"), " Pick a numerical variable and drag the ",
                strong("Histogram Bins"), " slider (5–50, default 20) to view its histogram; ",
                "pick a categorical variable to render its bar chart."),
        tags$li(strong("One & Two-Sample Tests:"), " Choose One-Sample (enter hypothesized mean μ₀) or Two-Sample ",
                "(compare two numerical columns), select T-Test or Z-Test, set α (0.001–0.20, default 0.05) ",
                "and alternative hypothesis (≠, <, >), then click ", strong("Run Hypothesis Test"),
                " for statistical output, color-coded decision box, and interpretation."),
        tags$li(strong("Regression & Correlation:"), " Choose Pearson or Spearman correlation to view ",
                "r, p-value, significance at α = 0.05, and a scatter plot with trend line. Select Y and X ",
                "for linear regression to view the fitted equation, coefficients table, R² / Adjusted R², ",
                "and 4-panel residual diagnostic plots (Residuals vs. Fitted, Normal Q-Q, Scale-Location, Residuals vs. Leverage).")
      )
    ),
    
    accordion_panel(
      "v2.0 Suite — Hotelling's T² (Generic, Any Dataset)",
      icon = icon("bullseye"),
      p(strong("One-Sample Hotelling's T² (H₀: μ = μ₀):")),
      tags$ol(
        tags$li("Select at least 2 numeric response variables (p ≥ 2)."),
        tags$li("(Optional) Filter to a single subgroup using ", strong("Optional Subset by Group"),
                ", or leave as ", tags$code("None (Use All Rows)"), "."),
        tags$li("Edit the ", strong("Hypothesized Mean Vector (μ₀)"),
                " boxes (pre-filled near each sample mean). Example for Urban Air Quality: ",
                tags$code("pm25_ug_m3 = 15, no2_ppb = 25, o3_ppb = 40, co_ppm = 0.80"), "."),
        tags$li("Click ", strong("Run One-Sample Test"),
                " to view the sample mean vector, covariance matrix (S), T², F-statistic, df, and p-value.")
      ),
      p(strong("Two-Sample Hotelling's T² (H₀: μ₁ = μ₂):")),
      tags$ol(
        tags$li("Pick a ", strong("Grouping Variable"),
                " (categorical columns, or numeric columns with 2–10 unique values such as ",
                tags$code("am"), " or ", tags$code("cyl"), ")."),
        tags$li("Select two distinct levels for ", strong("Group 1"), " and ", strong("Group 2"), "."),
        tags$li("Select 2 or more numeric response variables (p ≥ 2) and click ",
                strong("Run Two-Sample Test"), "."),
        tags$li("Review the ", strong("Automated Plain-English Conclusions"),
                " card (adjust α as needed) and click ", strong("Export One-Sample T² (.csv)"),
                " or ", strong("Export Two-Sample T² (.csv)"), " to download formatted results.")
      ),
      p(tags$em("Requirements: Complete cases must satisfy n > p (One-Sample), n₁ ≥ 2, n₂ ≥ 2, and n₁ + n₂ > p + 1 (Two-Sample)."))
    ),
    
    accordion_panel(
      "v2.0 Suite — One-Way MANOVA & 95% Confidence Ellipses",
      icon = icon("sitemap"),
      tags$ul(
        tags$li(strong("One-Way MANOVA:"), " Open ", strong("Multivariate Inference (v2.0) → One-Way MANOVA"),
                ", select your grouping factor and numeric response variables inside the card, and inspect ",
                "the omnibus MANOVA results and univariate follow-ups."),
        tags$li(strong("MANOVA Conclusions & Export:"), " Adjust ", strong("Significance Level (α)"),
                " (default 0.05) to update plain-English interpretations, then click ",
                strong("Export MANOVA Summary (.csv)"),
                " to save Pillai, Wilks, Hotelling-Lawley, and Roy statistics."),
        tags$li(strong("95% Confidence Ellipses:"), " Open ", strong("Multivariate Inference (v2.0) → 95% Confidence Ellipses"),
                ", select a grouping variable and variable pair, and inspect overlap/orientation. ",
                "Use the full-screen expand button when saving figures for your report.")
      )
    ),
    
    accordion_panel(
      "Troubleshooting & Quick Fixes",
      icon = icon("exclamation-circle"),
      tags$ul(
        tags$li(strong("layout_sidebar error on launch:"), " Ensure the empty file ",
                tags$code("TEAM W app/R/_disable_autoload.R"),
                " is present and run ", tags$code('shiny::runApp("TEAM W app")'), "."),
        tags$li(strong("Singular covariance / constant variable:"),
                " Remove constant or perfectly correlated columns, or ensure sample size exceeds p (or p + 1 for two-sample)."),
        tags$li(strong("Still asks for Air Quality CSV:"),
                " Confirm the generic code replaced all of ", tags$code("TEAM W app/R/mod_hotelling.R"),
                ", save the file, stop Shiny, and relaunch ", tags$code("TEAM W app/app.R"), "."),
        tags$li(strong("Blank numeric dropdowns:"),
                " Load a dataset in ", strong("Data Setup"),
                " first and remove text strings from continuous columns.")
      )
    )
  )
)

# ------------------------------------------------------------------------------
# 3. DESCRIPTIVE STATISTICS SERVER (m2_server)
# ------------------------------------------------------------------------------
m2_server <- function(input, output, session, data) {
  
  # Dynamic selector for quantitative (numeric) columns
  output$m2_quant_selector <- renderUI({
    df <- req(data())
    num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
    
    if (length(num_cols) == 0) {
      return(helpText("No quantitative (numeric) columns found in this dataset."))
    }
    
    selectizeInput(
      inputId  = "m2_quant_vars",
      label    = "Quantitative Variables:",
      choices  = num_cols,
      selected = num_cols,
      multiple = TRUE,
      options  = list(placeholder = "Select numeric variables...")
    )
  })
  
  # Dynamic selector for qualitative (categorical) columns
  output$m2_qual_selector <- renderUI({
    df <- req(data())
    cat_cols <- names(df)[vapply(df, function(x) {
      is.factor(x) || is.character(x) || is.logical(x)
    }, logical(1))]
    
    if (length(cat_cols) == 0) {
      return(helpText("No qualitative (categorical) columns found in this dataset."))
    }
    
    selectizeInput(
      inputId  = "m2_qual_vars",
      label    = "Qualitative Variables:",
      choices  = cat_cols,
      selected = cat_cols,
      multiple = TRUE,
      options  = list(placeholder = "Select categorical variables...")
    )
  })
  
  # Quantitative summary statistics table
  output$m2_quant_table <- DT::renderDT({
    df <- req(data())
    sel_vars <- intersect(input$m2_quant_vars, names(df))
    sel_vars <- sel_vars[vapply(sel_vars, function(v) is.numeric(df[[v]]), logical(1))]
    
    validate(
      need(
        length(sel_vars) > 0,
        "Select at least one quantitative variable in the sidebar to view summary statistics."
      )
    )
    
    stats_list <- lapply(sel_vars, function(v) {
      vals <- df[[v]]
      vals <- vals[!is.na(vals) & is.finite(vals)]
      n <- length(vals)
      
      data.frame(
        Variable  = v,
        Count     = n,
        Mean      = if (n > 0) round(mean(vals), 2) else NA_real_,
        Median    = if (n > 0) round(stats::median(vals), 2) else NA_real_,
        `Std Dev` = if (n > 1) round(stats::sd(vals), 2) else NA_real_,
        Variance  = if (n > 1) round(stats::var(vals), 2) else NA_real_,
        Minimum   = if (n > 0) round(min(vals), 2) else NA_real_,
        Maximum   = if (n > 0) round(max(vals), 2) else NA_real_,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })
    
    summary_df <- do.call(rbind, stats_list)
    
    DT::datatable(
      summary_df,
      rownames = FALSE,
      options = list(
        pageLength      = 10,
        scrollX         = TRUE,
        autoWidth       = TRUE,
        searchHighlight = TRUE
      )
    )
  })
  
  # Qualitative frequency and percentage table
  output$m2_qual_table <- DT::renderDT({
    df <- req(data())
    sel_vars <- intersect(input$m2_qual_vars, names(df))
    sel_vars <- sel_vars[vapply(sel_vars, function(v) {
      is.factor(df[[v]]) || is.character(df[[v]]) || is.logical(df[[v]])
    }, logical(1))]
    
    validate(
      need(
        length(sel_vars) > 0,
        "Select at least one qualitative variable in the sidebar (or load a dataset containing categorical columns)."
      )
    )
    
    freq_list <- lapply(sel_vars, function(v) {
      vals <- as.character(df[[v]])
      vals <- vals[!is.na(vals) & nzchar(trimws(vals))]
      
      if (length(vals) == 0) {
        return(data.frame(
          Variable         = v,
          Category         = "(No non-missing values)",
          Frequency        = 0L,
          `Percentage (%)` = 0,
          check.names      = FALSE,
          stringsAsFactors = FALSE
        ))
      }
      
      tab   <- sort(table(vals), decreasing = TRUE)
      total <- sum(tab)
      
      data.frame(
        Variable         = v,
        Category         = names(tab),
        Frequency        = as.integer(tab),
        `Percentage (%)` = round(as.numeric(tab) / total * 100, 2),
        check.names      = FALSE,
        stringsAsFactors = FALSE
      )
    })
    
    freq_df <- do.call(rbind, freq_list)
    
    DT::datatable(
      freq_df,
      rownames = FALSE,
      options = list(
        pageLength      = 10,
        scrollX         = TRUE,
        autoWidth       = TRUE,
        searchHighlight = TRUE
      )
    )
  })
}
