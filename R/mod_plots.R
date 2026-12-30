# R/mod_plots.R
# Member 3: 2D Confidence Ellipse Scatter Plots & PNG Export Module

library(shiny)
library(ggplot2)

mod_plots_ui <- function(id) {
  ns <- NS(id)
  
  sidebarLayout(
    sidebarPanel(
      h4("95% Confidence Ellipse Plot"),
      uiOutput(ns("x_var_ui")),
      uiOutput(ns("y_var_ui")),
      uiOutput(ns("group_var_ui")),
      tags$hr(),
      downloadButton(
        outputId = ns("download_png"),
        label    = "Export Plot (.png)",
        class    = "btn-success w-100"
      )
    ),
    
    mainPanel(
      plotOutput(ns("ellipse_plot"), height = "520px")
    )
  )
}

mod_plots_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    output$x_var_ui <- renderUI({
      df <- req(data())
      num_cols <- names(df)[sapply(df, is.numeric)]
      selectInput(ns("x_var"), "X-Axis Numeric Variable:", choices = num_cols, selected = num_cols[1])
    })
    
    output$y_var_ui <- renderUI({
      df <- req(data())
      num_cols <- names(df)[sapply(df, is.numeric)]
      sel_y <- if (length(num_cols) >= 2) num_cols[2] else num_cols[1]
      selectInput(ns("y_var"), "Y-Axis Numeric Variable:", choices = num_cols, selected = sel_y)
    })
    
    output$group_var_ui <- renderUI({
      df <- req(data())
      cat_cols <- names(df)[sapply(df, function(x) is.factor(x) || is.character(x))]
      selectInput(ns("group_var"), "Grouping Variable (Color):", choices = cat_cols)
    })
    
    # Build reactive ggplot object
    plot_obj <- reactive({
      df <- req(data())
      req(input$x_var, input$y_var, input$group_var)
      
      validate(
        need(input$x_var != input$y_var, "Please select two different numeric variables for X and Y axes."),
        need(input$x_var %in% names(df) && input$y_var %in% names(df), "Selected variables not found in dataset."),
        need(input$group_var %in% names(df), "Selected grouping variable not found in dataset.")
      )
      
      plot_df <- na.omit(df[, c(input$x_var, input$y_var, input$group_var), drop = FALSE])
      plot_df[[input$group_var]] <- as.factor(plot_df[[input$group_var]])
      
      ggplot(plot_df, aes(
        x     = .data[[input$x_var]],
        y     = .data[[input$y_var]],
        color = .data[[input$group_var]],
        fill  = .data[[input$group_var]]
      )) +
        geom_point(size = 2.5, alpha = 0.75) +
        stat_ellipse(geom = "polygon", level = 0.95, alpha = 0.15, linewidth = 0.9) +
        theme_minimal(base_size = 13) +
        labs(
          title = paste("95% Confidence Ellipses:", input$x_var, "vs.", input$y_var),
          x     = input$x_var,
          y     = input$y_var,
          color = input$group_var,
          fill  = input$group_var
        ) +
        theme(legend.position = "bottom")
    })
    
    output$ellipse_plot <- renderPlot({
      plot_obj()
    })
    
    # PNG Export Handler
    output$download_png <- downloadHandler(
      filename = function() {
        paste0("confidence_ellipse_", input$x_var, "_vs_", input$y_var, "_", Sys.Date(), ".png")
      },
      content = function(file) {
        ggsave(file, plot = plot_obj(), device = "png", width = 8, height = 6, dpi = 300, bg = "white")
      }
    )
  })
}