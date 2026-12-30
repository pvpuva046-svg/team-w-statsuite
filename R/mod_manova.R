# R/mod_manova.R
# Member 2: One-Way MANOVA & Univariate Follow-Up ANOVA Module

library(shiny)

mod_manova_ui <- function(id) {
  ns <- NS(id)
  
  sidebarLayout(
    sidebarPanel(
      h4("One-Way MANOVA Configuration"),
      uiOutput(ns("resp_vars_ui")),
      uiOutput(ns("group_var_ui")),
      tags$hr(),
      actionButton(
        inputId = ns("run_manova"),
        label   = "Run One-Way MANOVA",
        class   = "btn-primary w-100"
      )
    ),
    
    mainPanel(
      h4("Multivariate Test Statistics (Pillai, Wilks, Hotelling-Lawley, Roy)"),
      tableOutput(ns("manova_summary_tbl")),
      tags$hr(),
      h4("Univariate Follow-Up ANOVA Summaries"),
      verbatimTextOutput(ns("univariate_aov_out"))
    )
  )
}

mod_manova_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Dynamic numeric response variable selector (p >= 2)
    output$resp_vars_ui <- renderUI({
      df <- req(data())
      num_cols <- names(df)[sapply(df, is.numeric)]
      selectizeInput(
        inputId  = ns("resp_vars"),
        label    = "Select Numeric Response Variables (p ≥ 2):",
        choices  = num_cols,
        selected = head(num_cols, 2),
        multiple = TRUE
      )
    })
    
    # Dynamic categorical grouping variable selector (g >= 2)
    output$group_var_ui <- renderUI({
      df <- req(data())
      cat_cols <- names(df)[sapply(df, function(x) is.factor(x) || is.character(x))]
      selectInput(
        inputId = ns("group_var"),
        label   = "Select Categorical Grouping Variable (g ≥ 2):",
        choices = cat_cols
      )
    })
    
    # Core MANOVA calculation
    manova_res <- eventReactive(input$run_manova, {
      df <- req(data())
      resp_vars <- input$resp_vars
      grp_var   <- input$group_var
      
      # Use Member 4's validation helper
      clean_df <- validate_manova_data(df, resp_vars, grp_var)
      
      Y <- as.matrix(clean_df[, resp_vars, drop = FALSE])
      G <- clean_df[[grp_var]]
      
      fit <- manova(Y ~ G)
      
      # Extract all four multivariate test statistics
      tests <- c("Pillai", "Wilks", "Hotelling-Lawley", "Roy")
      stats_list <- lapply(tests, function(t_name) {
        st <- summary(fit, test = t_name)$stats[1, ]
        data.frame(
          Test_Statistic = t_name,
          Value          = round(as.numeric(st[2]), 4),
          Approx_F       = round(as.numeric(st[3]), 4),
          Num_Df         = as.numeric(st[4]),
          Den_Df         = as.numeric(st[5]),
          p_value        = format.pval(as.numeric(st[6]), digits = 4, eps = 0.0001),
          stringsAsFactors = FALSE
        )
      })
      summary_df <- do.call(rbind, stats_list)
      
      list(
        model       = fit,
        summary_tbl = summary_df,
        aov_summary = summary.aov(fit)
      )
    })
    
    output$manova_summary_tbl <- renderTable({
      req(manova_res())$summary_tbl
    }, striped = TRUE, bordered = TRUE)
    
    output$univariate_aov_out <- renderPrint({
      req(manova_res())$aov_summary
    })
    
    # Return reactive list for Member 4 (Conclusions) & Member 5 (CSV Export)
    return(manova_res)
  })
}