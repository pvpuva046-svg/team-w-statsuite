# ==============================================================================
# MODULE 3: DYNAMIC DATA VISUALIZATION
# ==============================================================================

# Module 3 UI
m3_ui <- layout_sidebar(
  sidebar = sidebar(
    title = "Visualization Controls",
    width = 300,
    
    h5("Quantitative Visualization"),
    selectInput(
      inputId = "m3_quant_var",
      label = "Select numerical variable:",
      choices = NULL
    ),
    
    sliderInput(
      inputId = "m3_bin_count",
      label = "Histogram Bins:",
      min = 5,
      max = 50,
      value = 20,
      step = 1
    ),
    
    hr(),
    
    h5("Qualitative Visualization"),
    selectInput(
      inputId = "m3_qual_var",
      label = "Select categorical variable:",
      choices = NULL
    )
  ),
  
  layout_columns(
    card(
      card_header("Quantitative Data - Histogram"),
      plotOutput("m3_quant_plot", height = "450px")
    ),
    card(
      card_header("Qualitative Data - Bar Chart"),
      plotOutput("m3_qual_plot", height = "450px")
    )
  )
)

# Module 3 Server Logic
m3_server <- function(input, output, session, uploaded_data) {
  
  # Update dynamic variable selection menus
  observe({
    df <- uploaded_data()
    req(df)
    
    num_vars <- names(df)[sapply(df, is.numeric)]
    cat_vars <- names(df)[sapply(df, function(x) is.character(x) || is.factor(x))]
    
    updateSelectInput(
      session, "m3_quant_var",
      choices = num_vars,
      selected = if(length(num_vars) > 0) num_vars[1] else character(0)
    )
    
    updateSelectInput(
      session, "m3_qual_var",
      choices = cat_vars,
      selected = if(length(cat_vars) > 0) cat_vars[1] else character(0)
    )
  })
  
  # Render Histogram
  output$m3_quant_plot <- renderPlot({
    df <- uploaded_data()
    req(df, input$m3_quant_var)
    
    x_data <- df[[input$m3_quant_var]]
    x_data <- x_data[!is.na(x_data)]
    validate(need(length(x_data) > 0, "No numerical data available to plot."))
    
    ggplot(data = data.frame(Values = x_data), aes(x = Values)) +
      geom_histogram(
        bins = input$m3_bin_count,
        fill = "#2C3E50",
        color = "white",
        alpha = 0.85
      ) +
      theme_minimal(base_size = 14) +
      labs(
        title = paste("Histogram of", input$m3_quant_var),
        x = input$m3_quant_var,
        y = "Frequency"
      ) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5),
        axis.title = element_text(face = "bold")
      )
  })
  
  # Render Bar Chart
  output$m3_qual_plot <- renderPlot({
    df <- uploaded_data()
    req(df, input$m3_qual_var)
    
    cat_data <- df[[input$m3_qual_var]]
    cat_data <- cat_data[!is.na(cat_data)]
    validate(need(length(cat_data) > 0, "No categorical data available to plot."))
    
    freq_data <- as.data.frame(table(Category = cat_data))
    
    ggplot(data = freq_data, aes(x = Category, y = Freq, fill = Category)) +
      geom_bar(stat = "identity", color = "black", alpha = 0.85) +
      theme_minimal(base_size = 14) +
      labs(
        title = paste("Bar Chart of", input$m3_qual_var),
        x = input$m3_qual_var,
        y = "Count"
      ) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0.5),
        axis.title = element_text(face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none"
      )
  })
}