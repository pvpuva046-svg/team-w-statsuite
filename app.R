# app.R
# Unified R Shiny Statistical Suite v2.0 (Merged v1.0 + v2.0)

library(shiny)
library(bslib)
library(ggplot2)
library(DT)
library(readxl)
library(tools)

# 1. Source v1.0 Modules (UTF-8 encoding prevents garbled symbols like <c2> <b2>)
source("R/module2_stats.R", encoding = "UTF-8")
source("R/module3_plots.R", encoding = "UTF-8")
source("R/module4_tests.R", encoding = "UTF-8")
source("R/module5_regression.R", encoding = "UTF-8")

# 2. Source v2.0 Modules & Helpers
source("R/validation_helpers.R", encoding = "UTF-8")  # Member 4
source("R/mod_conclusions.R", encoding = "UTF-8")     # Member 4
source("R/mod_data.R", encoding = "UTF-8")            # Member 5
source("R/mod_hotelling.R", encoding = "UTF-8")       # Member 1
source("R/mod_manova.R", encoding = "UTF-8")          # Member 2
source("R/mod_plots.R", encoding = "UTF-8")           # Member 3

# 3. Custom Modern Theme (local = FALSE avoids slow server-side font downloads on cloud startup)
trendy_theme <- bs_theme(
  version      = 5,
  preset       = "shiny",
  primary      = "#6366F1", # Modern Indigo
  secondary    = "#64748B", # Slate
  success      = "#10B981", # Emerald
  info         = "#0EA5E9", # Sky
  warning      = "#F59E0B", # Amber
  danger       = "#EF4444", # Rose
  base_font    = font_collection(font_google("Plus Jakarta Sans", local = FALSE), "system-ui", "sans-serif"),
  heading_font = font_collection(font_google("Plus Jakarta Sans", wght = c(600, 700), local = FALSE), "system-ui", "sans-serif"),
  code_font    = font_collection(font_google("JetBrains Mono", local = FALSE), "monospace")
) |>
  bs_add_rules("
    .card {
      border-radius: 14px !important;
      box-shadow: 0 4px 16px rgba(0, 0, 0, 0.06) !important;
      border: 1px solid rgba(128, 128, 128, 0.15) !important;
    }
    .btn {
      border-radius: 10px !important;
      font-weight: 600 !important;
      transition: transform 0.12s ease, box-shadow 0.12s ease;
    }
    .btn:hover {
      transform: translateY(-1px);
      box-shadow: 0 4px 12px rgba(99, 102, 241, 0.25);
    }
    pre.shiny-text-output {
      border-radius: 10px;
      padding: 14px;
      font-size: 0.9rem;
    }
  ")

# 4. UI
ui <- page_navbar(
  title = tags$span(
    tags$strong("StatSuite"),
    tags$span("v2.0", class = "badge bg-primary ms-1", style = "font-size: 0.7em;")
  ),
  theme = trendy_theme,
  fillable = FALSE,
  
  # Tab 1: Data Setup (Shared across v1.0 & v2.0)
  nav_panel(
    title = "Data Setup",
    icon  = icon("database"),
    
    layout_columns(
      col_widths = c(4, 4, 4),
      value_box(
        title = "Observations (N)",
        value = textOutput("kpi_rows"),
        showcase = icon("table-list"),
        theme = "primary"
      ),
      value_box(
        title = "Total Variables",
        value = textOutput("kpi_cols"),
        showcase = icon("columns"),
        theme = "info"
      ),
      value_box(
        title = "Numeric Variables",
        value = textOutput("kpi_num"),
        showcase = icon("chart-line"),
        theme = "success"
      )
    ),
    
    card(
      full_screen = TRUE,
      card_header("Dataset Upload & Built-in Demo Selector"),
      card_body(mod_data_ui("data_mod"))
    )
  ),
  
  # Tab 2: Existing v1.0 Suite (Grouped cleanly in a dropdown menu)
  nav_menu(
    title = "v1.0 Suite",
    icon  = icon("flask"),
    
    nav_panel(
      title = "Descriptive Statistics",
      icon  = icon("table"),
      m2_ui
    ),
    nav_panel(
      title = "Dynamic Visualizations",
      icon  = icon("chart-bar"),
      m3_ui
    ),
    nav_panel(
      title = "One & Two-Sample Tests",
      icon  = icon("vial"),
      m4_ui
    ),
    nav_panel(
      title = "Regression & Correlation",
      icon  = icon("chart-line"),
      m5_ui
    )
  ),
  
  # Tab 3: New v2.0 Multivariate Inference Suite
  nav_menu(
    title = "Multivariate Inference (v2.0)",
    icon  = icon("layer-group"),
    
    # Hotelling's T^2 Tab
    nav_panel(
      title = "Hotelling's T²",
      icon  = icon("bullseye"),
      
      card(
        full_screen = TRUE,
        card_header("Hotelling's T² Analysis"),
        card_body(mod_hotelling_ui("hotelling_mod"))
      ),
      
      layout_columns(
        col_widths = c(8, 4),
        card(
          full_screen = TRUE,
          card_header("Automated Plain-English Conclusions"),
          card_body(
            numericInput("hotelling_alpha", "Significance Level (α):", value = 0.05, min = 0.001, max = 0.20, step = 0.01),
            tags$strong("One-Sample Conclusion:"),
            verbatimTextOutput("hotelling_one_conc"),
            tags$strong("Two-Sample Conclusion:"),
            verbatimTextOutput("hotelling_two_conc")
          )
        ),
        card(
          card_header("Reproducible Exports"),
          card_body(
            p("Download formatted results directly for your 2-page Group Analysis Brief."),
            downloadButton("dl_hotelling_one", "Export One-Sample T² (.csv)", class = "btn-success w-100 mb-2"),
            downloadButton("dl_hotelling_two", "Export Two-Sample T² (.csv)", class = "btn-success w-100")
          )
        )
      )
    ),
    
    # One-Way MANOVA Tab
    nav_panel(
      title = "One-Way MANOVA",
      icon  = icon("sitemap"),
      
      card(
        full_screen = TRUE,
        card_header("One-Way MANOVA & Univariate Follow-Ups"),
        card_body(mod_manova_ui("manova_mod"))
      ),
      
      layout_columns(
        col_widths = c(8, 4),
        card(
          full_screen = TRUE,
          card_header("Automated Plain-English Conclusions"),
          card_body(
            numericInput("manova_alpha", "Significance Level (α):", value = 0.05, min = 0.001, max = 0.20, step = 0.01),
            verbatimTextOutput("manova_conc_out")
          )
        ),
        card(
          card_header("Reproducible Exports"),
          card_body(
            p("Export all four MANOVA statistics (Pillai, Wilks, Hotelling-Lawley, Roy) as CSV."),
            downloadButton("dl_manova_csv", "Export MANOVA Summary (.csv)", class = "btn-success w-100")
          )
        )
      )
    ),
    
    # 95% Confidence Ellipses Tab
    nav_panel(
      title = "95% Confidence Ellipses",
      icon  = icon("chart-area"),
      card(
        full_screen = TRUE,
        card_header("Interactive 2D Confidence Ellipse Explorer"),
        card_body(mod_plots_ui("plots_mod"))
      )
    )
  ),
  
  # Tab 4: User Guide (from v1.0)
  nav_panel(
    title = "User Guide",
    icon  = icon("book-open"),
    m2_guide_ui
  ),
  
  # Dark/Light Mode Toggle
  nav_spacer(),
  nav_item(input_dark_mode(id = "dark_mode", mode = "light"))
)

# 5. Server
server <- function(input, output, session) {
  
  # Central Active Dataset (from Member 5's mod_data.R)
  active_data <- mod_data_server("data_mod")
  
  # Live KPI Value Boxes
  output$kpi_rows <- renderText({ nrow(req(active_data())) })
  output$kpi_cols <- renderText({ ncol(req(active_data())) })
  output$kpi_num  <- renderText({ sum(sapply(req(active_data()), is.numeric)) })
  
  # Toast notification when dataset changes
  observeEvent(active_data(), {
    df <- active_data()
    showNotification(
      paste0("Dataset ready: ", nrow(df), " rows × ", ncol(df), " columns."),
      type = "message",
      duration = 3
    )
  }, ignoreInit = TRUE)
  
  # ---- Connect v1.0 Server Modules ----
  m2_server(input, output, session, active_data)
  m3_server(input, output, session, active_data)
  m4_server(input, output, session, active_data)
  m5_server(input, output, session, active_data)
  
  # ---- Connect v2.0 Server Modules ----
  hotelling_res <- mod_hotelling_server("hotelling_mod", data = active_data)
  manova_res    <- mod_manova_server("manova_mod", data = active_data)
  mod_plots_server("plots_mod", data = active_data)
  
  # Automated Conclusions (Member 4)
  output$hotelling_one_conc <- renderText({
    validate_alpha(input$hotelling_alpha)
    res <- req(hotelling_res$one())
    hotelling_one_conclusion(res, alpha = input$hotelling_alpha)
  })
  
  output$hotelling_two_conc <- renderText({
    validate_alpha(input$hotelling_alpha)
    res <- req(hotelling_res$two())
    hotelling_two_conclusion(res, alpha = input$hotelling_alpha)
  })
  
  output$manova_conc_out <- renderText({
    validate_alpha(input$manova_alpha)
    res <- req(manova_res())
    concs <- manova_conclusions(res$model, alpha = input$manova_alpha)
    paste(unlist(concs), collapse = "\n\n")
  })
  
  # CSV Exports (Member 5)
  output$dl_hotelling_one <- downloadHandler(
    filename = function() paste0("one_sample_hotelling_", Sys.Date(), ".csv"),
    content = function(file) {
      res <- req(hotelling_res$one())
      df <- data.frame(
        Test        = "One-Sample Hotelling T2",
        T2          = res$T2,
        F_statistic = res$F_statistic,
        df1         = res$df1,
        df2         = res$df2,
        p_value     = res$p_value
      )
      write.csv(df, file, row.names = FALSE)
      showNotification("One-Sample Hotelling's T² CSV exported!", type = "message")
    }
  )
  
  output$dl_hotelling_two <- downloadHandler(
    filename = function() paste0("two_sample_hotelling_", Sys.Date(), ".csv"),
    content = function(file) {
      res <- req(hotelling_res$two())
      df <- data.frame(
        Test        = "Two-Sample Hotelling T2",
        T2          = res$T2,
        F_statistic = res$F_statistic,
        df1         = res$df1,
        df2         = res$df2,
        p_value     = res$p_value
      )
      write.csv(df, file, row.names = FALSE)
      showNotification("Two-Sample Hotelling's T² CSV exported!", type = "message")
    }
  )
  
  output$dl_manova_csv <- downloadHandler(
    filename = function() paste0("manova_results_", Sys.Date(), ".csv"),
    content = function(file) {
      write.csv(req(manova_res())$summary_tbl, file, row.names = FALSE)
      showNotification("MANOVA Summary CSV exported!", type = "message")
    }
  )
}

shinyApp(ui, server)