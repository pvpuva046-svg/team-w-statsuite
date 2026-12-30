# R/mod_data.R
# Member 5: Data Upload, Built-in Demo Datasets & Preview Module

library(shiny)

mod_data_ui <- function(id) {
  ns <- NS(id)
  
  sidebarLayout(
    sidebarPanel(
      h4("Data Source"),
      radioButtons(
        inputId = ns("data_source"),
        label   = "Choose Dataset Source:",
        choices = c(
          "Built-in Demo Dataset" = "demo",
          "Upload CSV File"       = "upload"
        ),
        selected = "demo"
      ),
      
      # Show demo selector only when "demo" is active
      conditionalPanel(
        condition = "input.data_source == 'demo'",
        ns = ns,
        selectInput(
          inputId = ns("demo_name"),
          label   = "Select Built-in Dataset:",
          choices = c(
            "Iris (3 Species, 4 Numeric)"       = "iris",
            "Motor Trend Cars (am & cyl groups)" = "mtcars"
          )
        )
      ),
      
      # Show file upload only when "upload" is active
      conditionalPanel(
        condition = "input.data_source == 'upload'",
        ns = ns,
        fileInput(
          inputId = ns("csv_file"),
          label   = "Upload CSV File:",
          accept  = c("text/csv", ".csv")
        ),
        checkboxInput(ns("header"), "File has header row", TRUE)
      )
    ),
    
    mainPanel(
      h4("Active Dataset Preview (First 10 Rows)"),
      textOutput(ns("data_dims")),
      tags$hr(),
      tableOutput(ns("preview_tbl"))
    )
  )
}

mod_data_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    active_data <- reactive({
      if (input$data_source == "demo") {
        if (input$demo_name == "iris") {
          return(iris)
        } else {
          # Convert transmission (am) and cylinders (cyl) to factors for Hotelling's T^2 & MANOVA
          df <- mtcars
          df$am  <- factor(df$am, levels = c(0, 1), labels = c("Automatic", "Manual"))
          df$cyl <- factor(df$cyl)
          return(df)
        }
      } else {
        req(input$csv_file)
        ext <- tools::file_ext(input$csv_file$name)
        validate(
          need(tolower(ext) == "csv", "Invalid file type. Please upload a .csv file.")
        )
        
        df <- read.csv(
          input$csv_file$datapath,
          header = input$header,
          stringsAsFactors = TRUE
        )
        
        validate(
          need(nrow(df) > 0 && ncol(df) >= 2, "Uploaded CSV must contain at least 2 columns and 1 row.")
        )
        return(df)
      }
    })
    
    output$data_dims <- renderText({
      df <- req(active_data())
      paste0("Loaded dataset: ", nrow(df), " rows × ", ncol(df), " columns.")
    })
    
    output$preview_tbl <- renderTable({
      head(req(active_data()), 10)
    }, striped = TRUE, bordered = TRUE)
    
    # Return the reactive data frame for all other modules
    return(active_data)
  })
}