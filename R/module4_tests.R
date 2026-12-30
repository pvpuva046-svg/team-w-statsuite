# ==============================================================================
# MODULE 4: AUTOMATED HYPOTHESIS TESTING
# ==============================================================================

# Module 4 UI
m4_ui <- layout_sidebar(
  sidebar = sidebar(
    title = "Hypothesis Test Settings",
    width = 300,
    
    radioButtons(
      "m4_sample_type",
      "Sample Structure:",
      choices = c(
        "One-Sample" = "one",
        "Two-Sample" = "two"
      ),
      selected = "one"
    ),
    
    uiOutput("m4_variable_selection"),
    
    conditionalPanel(
      condition = "input.m4_sample_type == 'one'",
      numericInput(
        "m4_hypothesis_mean",
        "Hypothesized Mean (μ₀):",
        value = 0
      )
    ),
    
    selectInput(
      "m4_test_type",
      "Test Type:",
      choices = c(
        "T-Test" = "t",
        "Z-Test" = "z"
      ),
      selected = "t"
    ),
    
    numericInput(
      "m4_alpha",
      "Significance Level (α):",
      value = 0.05,
      min = 0.001,
      max = 0.20,
      step = 0.01
    ),
    
    selectInput(
      "m4_alternative",
      "Alternative Hypothesis:",
      choices = c(
        "Two-Sided (≠)" = "two.sided",
        "Less Than (<)" = "less",
        "Greater Than (>)" = "greater"
      ),
      selected = "two.sided"
    ),
    
    br(),
    
    actionButton(
      "m4_run_test",
      "Run Hypothesis Test",
      class = "btn-primary w-100"
    )
  ),
  
  card(
    card_header("Hypothesis Test Results"),
    
    h5("Statistical Output"),
    verbatimTextOutput("m4_result"),
    
    hr(),
    
    h5("Decision"),
    uiOutput("m4_decision"),
    
    hr(),
    
    h5("Interpretation"),
    uiOutput("m4_interpretation")
  )
)

# Module 4 Server Logic
m4_server <- function(input, output, session, uploaded_data) {
  
  # Dynamic Variable Dropdown UI
  output$m4_variable_selection <- renderUI({
    req(uploaded_data())
    df <- uploaded_data()
    
    numeric_vars <- names(df)[sapply(df, is.numeric)]
    
    if (length(numeric_vars) == 0) {
      return(p("No numerical variables found.", style = "color:red;"))
    }
    
    if (input$m4_sample_type == "one") {
      selectInput(
        "m4_variable",
        "Select Numerical Variable:",
        choices = numeric_vars
      )
    } else {
      tagList(
        selectInput(
          "m4_variable_1",
          "First Numerical Variable:",
          choices = numeric_vars
        ),
        selectInput(
          "m4_variable_2",
          "Second Numerical Variable:",
          choices = setdiff(numeric_vars, input$m4_variable_1)
        )
      )
    }
  })
  
  # Run Hypothesis Test
  observeEvent(input$m4_run_test, {
    req(uploaded_data())
    df <- uploaded_data()
    
    tryCatch({
      
      # ONE-SAMPLE TEST
      if (input$m4_sample_type == "one") {
        req(input$m4_variable)
        x <- df[[input$m4_variable]]
        x <- x[!is.na(x)]
        
        if (length(x) < 2) stop("At least 2 valid observations required.")
        
        mu0 <- input$m4_hypothesis_mean
        
        if (input$m4_test_type == "t") {
          res <- t.test(x, mu = mu0, alternative = input$m4_alternative, conf.level = 1 - input$m4_alpha)
          p_val <- res$p.value
          
          output$m4_result <- renderPrint({
            cat("ONE-SAMPLE T-TEST\n============================\n\n")
            cat("Variable: ", input$m4_variable, "\n")
            cat("Sample Size: ", length(x), "\n")
            cat("Sample Mean: ", round(mean(x), 4), "\n")
            cat("Hypothesized Mean (μ₀): ", mu0, "\n")
            cat("Test Statistic (t): ", round(as.numeric(res$statistic), 4), "\n")
            cat("Degrees of Freedom: ", res$parameter, "\n")
            cat("p-value: ", format.pval(p_val, digits = 4), "\n")
          })
        } else {
          n <- length(x)
          sigma <- sd(x)
          z_stat <- (mean(x) - mu0) / (sigma / sqrt(n))
          
          if (input$m4_alternative == "two.sided") {
            p_val <- 2 * (1 - pnorm(abs(z_stat)))
          } else if (input$m4_alternative == "less") {
            p_val <- pnorm(z_stat)
          } else {
            p_val <- 1 - pnorm(z_stat)
          }
          
          output$m4_result <- renderPrint({
            cat("ONE-SAMPLE Z-TEST\n============================\n\n")
            cat("Variable: ", input$m4_variable, "\n")
            cat("Sample Size: ", n, "\n")
            cat("Sample Mean: ", round(mean(x), 4), "\n")
            cat("Hypothesized Mean (μ₀): ", mu0, "\n")
            cat("Test Statistic (z): ", round(z_stat, 4), "\n")
            cat("p-value: ", format.pval(p_val, digits = 4), "\n")
          })
        }
        
        decision <- ifelse(p_val < input$m4_alpha, "Reject H₀", "Fail to Reject H₀")
        
        output$m4_decision <- renderUI({
          if (decision == "Reject H₀") {
            div(style = "padding:12px; border-radius:6px; background-color:#f8d7da; color:#842029;",
                h6("Decision: Reject H₀", style = "margin:0; font-weight:bold;"),
                p("Sufficient statistical evidence to reject the null hypothesis.", style = "margin:0;"))
          } else {
            div(style = "padding:12px; border-radius:6px; background-color:#d1e7dd; color:#0f5132;",
                h6("Decision: Fail to Reject H₀", style = "margin:0; font-weight:bold;"),
                p("Insufficient statistical evidence to reject the null hypothesis.", style = "margin:0;"))
          }
        })
        
        output$m4_interpretation <- renderUI({
          dir_text <- switch(input$m4_alternative,
                             "two.sided" = "different from ",
                             "less" = "less than ",
                             "greater" = "greater than ")
          HTML(paste0(
            "<p><b>H₀:</b> μ = ", mu0, "</p>",
            "<p><b>H₁:</b> The population mean is ", dir_text, mu0, "</p>",
            "<p>Calculated p-value: <b>", round(p_val, 4), "</b></p>"
          ))
        })
        
        # TWO-SAMPLE TEST
      } else {
        req(input$m4_variable_1, input$m4_variable_2)
        x <- df[[input$m4_variable_1]]
        y <- df[[input$m4_variable_2]]
        x <- x[!is.na(x)]
        y <- y[!is.na(y)]
        
        if (length(x) < 2 || length(y) < 2) stop("Both samples must contain at least 2 valid observations.")
        
        if (input$m4_test_type == "t") {
          res <- t.test(x, y, alternative = input$m4_alternative, conf.level = 1 - input$m4_alpha)
          p_val <- res$p.value
          
          output$m4_result <- renderPrint({
            cat("TWO-SAMPLE T-TEST\n============================\n\n")
            cat("Variable 1: ", input$m4_variable_1, " (Mean: ", round(mean(x), 4), ")\n")
            cat("Variable 2: ", input$m4_variable_2, " (Mean: ", round(mean(y), 4), ")\n")
            cat("Test Statistic (t): ", round(as.numeric(res$statistic), 4), "\n")
            cat("Degrees of Freedom: ", round(as.numeric(res$parameter), 4), "\n")
            cat("p-value: ", format.pval(p_val, digits = 4), "\n")
          })
        } else {
          mx <- mean(x); my <- mean(y)
          sx <- sd(x); sy <- sd(y)
          nx <- length(x); ny <- length(y)
          z_stat <- (mx - my) / sqrt((sx^2/nx) + (sy^2/ny))
          
          if (input$m4_alternative == "two.sided") {
            p_val <- 2 * (1 - pnorm(abs(z_stat)))
          } else if (input$m4_alternative == "less") {
            p_val <- pnorm(z_stat)
          } else {
            p_val <- 1 - pnorm(z_stat)
          }
          
          output$m4_result <- renderPrint({
            cat("TWO-SAMPLE Z-TEST\n============================\n\n")
            cat("Variable 1: ", input$m4_variable_1, " (Mean: ", round(mx, 4), ")\n")
            cat("Variable 2: ", input$m4_variable_2, " (Mean: ", round(my, 4), ")\n")
            cat("Test Statistic (z): ", round(z_stat, 4), "\n")
            cat("p-value: ", format.pval(p_val, digits = 4), "\n")
          })
        }
        
        decision <- ifelse(p_val < input$m4_alpha, "Reject H₀", "Fail to Reject H₀")
        
        output$m4_decision <- renderUI({
          if (decision == "Reject H₀") {
            div(style = "padding:12px; border-radius:6px; background-color:#f8d7da; color:#842029;",
                h6("Decision: Reject H₀", style = "margin:0; font-weight:bold;"),
                p("Sufficient statistical evidence to support H₁.", style = "margin:0;"))
          } else {
            div(style = "padding:12px; border-radius:6px; background-color:#d1e7dd; color:#0f5132;",
                h6("Decision: Fail to Reject H₀", style = "margin:0; font-weight:bold;"),
                p("Insufficient statistical evidence to support H₁.", style = "margin:0;"))
          }
        })
        
        output$m4_interpretation <- renderUI({
          dir_text <- switch(input$m4_alternative,
                             "two.sided" = "significantly different from ",
                             "less" = "significantly less than ",
                             "greater" = "significantly greater than ")
          HTML(paste0(
            "<p><b>H₀:</b> Mean(", input$m4_variable_1, ") = Mean(", input$m4_variable_2, ")</p>",
            "<p><b>H₁:</b> Mean(", input$m4_variable_1, ") is ", dir_text, "Mean(", input$m4_variable_2, ")</p>",
            "<p>Calculated p-value: <b>", round(p_val, 4), "</b></p>"
          ))
        })
      }
    }, error = function(e) {
      output$m4_result <- renderPrint({ cat("ERROR:\n", e$message) })
      output$m4_decision <- renderUI({ p("Please check settings and inputs.", style = "color:red;") })
      output$m4_interpretation <- renderUI({ NULL })
    })
  })
}