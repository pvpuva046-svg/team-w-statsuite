# ==============================================================================
# MODULE 5: REGRESSION & CORRELATION
# ==============================================================================

# Module 5 UI
m5_ui <- layout_sidebar(
  sidebar = sidebar(
    title = "Model Settings",
    width = 300,
    
    h5("Correlation Settings"),
    uiOutput("m5_cor_var_x"),
    uiOutput("m5_cor_var_y"),
    selectInput(
      "m5_cor_method", "Correlation Method:",
      choices = c("Pearson" = "pearson", "Spearman" = "spearman"),
      selected = "pearson"
    ),
    
    hr(),
    
    h5("Linear Regression Settings"),
    uiOutput("m5_reg_dep_var"),
    uiOutput("m5_reg_indep_var"),
    helpText("Y = Dependent Variable | X = Independent Variable")
  ),
  
  layout_columns(
    col_widths = c(6, 6, 12),
    
    card(
      card_header("Correlation Analysis"),
      verbatimTextOutput("m5_cor_value"),
      plotOutput("m5_cor_scatter", height = "350px")
    ),
    
    card(
      card_header("Linear Regression Model"),
      h6("Model Equation"),
      verbatimTextOutput("m5_reg_equation"),
      h6("Model Coefficients"),
      tableOutput("m5_reg_coef"),
      verbatimTextOutput("m5_reg_r2")
    ),
    
    card(
      card_header("Residual Diagnostic Plots"),
      plotOutput("m5_reg_resid", height = "450px")
    )
  )
)

# Module 5 Server Logic
m5_server <- function(input, output, session, uploaded_data) {
  
  # UI Dropdowns for Correlation
  output$m5_cor_var_x <- renderUI({
    req(uploaded_data())
    num_vars <- names(uploaded_data())[sapply(uploaded_data(), is.numeric)]
    selectInput("m5_cor_x", "X Variable (Numerical):", choices = num_vars)
  })
  
  output$m5_cor_var_y <- renderUI({
    req(uploaded_data(), input$m5_cor_x)
    num_vars <- names(uploaded_data())[sapply(uploaded_data(), is.numeric)]
    selectInput("m5_cor_y", "Y Variable (Numerical):", choices = setdiff(num_vars, input$m5_cor_x))
  })
  
  # UI Dropdowns for Regression
  output$m5_reg_dep_var <- renderUI({
    req(uploaded_data())
    num_vars <- names(uploaded_data())[sapply(uploaded_data(), is.numeric)]
    selectInput("m5_dep_var", "Dependent Variable (Y):", choices = num_vars)
  })
  
  output$m5_reg_indep_var <- renderUI({
    req(uploaded_data(), input$m5_dep_var)
    num_vars <- names(uploaded_data())[sapply(uploaded_data(), is.numeric)]
    selectInput("m5_indep_var", "Independent Variable (X):", choices = setdiff(num_vars, input$m5_dep_var))
  })
  
  # Correlation Calculation
  output$m5_cor_value <- renderPrint({
    req(uploaded_data(), input$m5_cor_x, input$m5_cor_y, input$m5_cor_method)
    df <- uploaded_data()
    x <- df[[input$m5_cor_x]]
    y <- df[[input$m5_cor_y]]
    
    res <- cor.test(x, y, method = input$m5_cor_method, use = "complete.obs")
    
    cat(paste0("Method: ", input$m5_cor_method, "\n"))
    cat(paste0("Correlation Coefficient (r) = ", round(res$estimate, 4), "\n"))
    cat(paste0("p-value = ", signif(res$p.value, 4), "\n"))
    if (res$p.value < 0.05) {
      cat("✅ Significant at α = 0.05")
    } else {
      cat("⚠️ Not significant at α = 0.05")
    }
  })
  
  # Scatter Plot Output
  output$m5_cor_scatter <- renderPlot({
    req(uploaded_data(), input$m5_cor_x, input$m5_cor_y)
    df <- uploaded_data()
    
    ggplot(df, aes(x = .data[[input$m5_cor_x]], y = .data[[input$m5_cor_y]])) +
      geom_point(alpha = 0.6, color = "#2C3E50", size = 2.5) +
      geom_smooth(method = "lm", se = TRUE, color = "#E74C3C", linewidth = 1.2) +
      labs(title = paste("Scatter Plot:", input$m5_cor_y, "vs", input$m5_cor_x),
           x = input$m5_cor_x, y = input$m5_cor_y) +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  })
  
  # Linear Regression Calculation
  model_lm <- reactive({
    req(uploaded_data(), input$m5_dep_var, input$m5_indep_var)
    df <- uploaded_data()
    y <- df[[input$m5_dep_var]]
    x <- df[[input$m5_indep_var]]
    lm(y ~ x, data = df)
  })
  
  # Model Equation Output
  output$m5_reg_equation <- renderPrint({
    req(model_lm())
    m <- model_lm()
    b0 <- round(coef(m)[1], 4)
    b1 <- round(coef(m)[2], 4)
    cat(paste0("Y = ", b0, " + ", b1, " × ", input$m5_indep_var, "\n"))
    cat(paste0("Where Y = ", input$m5_dep_var))
  })
  
  # Model Coefficients Output
  output$m5_reg_coef <- renderTable({
    req(model_lm())
    m <- model_lm()
    coef_df <- as.data.frame(summary(m)$coefficients)
    colnames(coef_df) <- c("Estimate", "Std. Error", "t-value", "p-value")
    coef_df$Term <- rownames(coef_df)
    coef_df <- coef_df[, c("Term", "Estimate", "Std. Error", "t-value", "p-value")]
    coef_df
  }, rownames = FALSE, striped = TRUE)
  
  # Model R-Squared Output
  output$m5_reg_r2 <- renderPrint({
    req(model_lm())
    m <- model_lm()
    r2 <- round(summary(m)$r.squared, 4)
    adj_r2 <- round(summary(m)$adj.r.squared, 4)
    cat(paste0("R² = ", r2, "\n"))
    cat(paste0("Adjusted R² = ", adj_r2))
  })
  
  # Residual Diagnostic Plots Output
  output$m5_reg_resid <- renderPlot({
    req(model_lm())
    m <- model_lm()
    par(mfrow = c(2, 2), mar = c(4, 4, 3, 2))
    plot(m, col = "#2C3E50", pch = 16, cex = 1.2)
  })
}
