##
## TLS - DXF DATA PROCESSING APP (UNIT-PROOF INTEGRITY DESIGN)
##
library(shiny)
library(shinythemes)
library(shinyjs)
library(DT)

## Define where to get functions from
source('R/utils.R')  

# Define UI
ui <- fluidPage(theme = shinytheme("spacelab"),
                useShinyjs(), # Initialize shinyjs
                
                # TITLE
                titlePanel("TLS - DXF Data Processing Tool"),
                
                # PREPARE SPACE FOR THE APP INPUTS
                sidebarLayout(
                  sidebarPanel(
                    h3("1. Upload DXF Files"),
                    fileInput('f1', "1a. Upload DXF coordinates from Position 1", accept = c(".dxf")),
                    fileInput('f2', "1b. Upload DXF coordinates from Position 2", accept = c(".dxf")), 
                    fileInput('f3', "1c. Upload DXF coordinates from Position 3", accept = c(".dxf")), 
                    fileInput('f4', "1d. Upload DXF coordinates from Position 4", accept = c(".dxf")),
                    
                    h3("2. Configure Naming & Coordinates"),
                    textInput(inputId = "target_name",
                              label = "2a. Target Naming Prefix:",
                              value = "Target_"),
                    
                    selectInput(inputId = "file_units",
                                label = "2b. What units are the DXF files in?",
                                choices = c("Millimeters", "Meters", "Feet", "Inches"),
                                selected = "Millimeters"),
                    
                    uiOutput("pre_process_error"),
                    br(),
                    fluidRow(
                      column(6, 
                             disabled(actionButton('runAnalysis','Process DXF Data', class = "btn-primary"))
                      ),
                      column(6, 
                             align = "right", 
                             actionButton('reset_btn', 'Reset App', class = "btn-danger")
                      )
                    )
                  ),
                  
                  # PREPARE SPACE FOR THE APP OUTPUT
                  mainPanel(
                    htmlOutput("main_error_ui"),      
                    h3(textOutput("target_statement")), 
                    
                    # Styled permanent warning display text
                    tags$div(
                      textOutput("artifact_out"),
                      style = "color: #d9534f; font-weight: bold; font-size: 16px; margin-bottom: 15px;"
                    ),
                    
                    h3("Processed Data"),
                    DT::dataTableOutput("data_table"), 
                    br(),
                    uiOutput("download_ui")            
                  )
                )
)

##
## SERVER LOGIC
## 
server <- function(input, output, session) {
  
  # Declare the reactive text container at the main server level
  artifact_statement <- reactiveVal("")
  
  # Reset App button session reload
  observeEvent(input$reset_btn, {
    shinyjs::runjs("history.go(0);") 
  })
  
  # Scan for duplicate uploaded file names instantly
  filename_error <- reactive({
    files <- list(input$f1, input$f2, input$f3, input$f4)
    check_unique_filenames(files)
  })
  
  # Enable/Disable Process button conditionally
  observe({
    all_present <- !is.null(input$f1) & !is.null(input$f2) & 
      !is.null(input$f3) & !is.null(input$f4)
    is_unique <- is.null(filename_error())
    
    if (all_present && is_unique) {
      shinyjs::enable("runAnalysis")
    } else {
      shinyjs::disable("runAnalysis")
    }
  })
  
  ## Read and Extract 3D points natively via reactives
  get_dat1 = reactive({ req(input$f1); read_dxf_points(input$f1$datapath) })
  get_dat2 = reactive({ req(input$f2); read_dxf_points(input$f2$datapath) })
  get_dat3 = reactive({ req(input$f3); read_dxf_points(input$f3$datapath) })
  get_dat4 = reactive({ req(input$f4); read_dxf_points(input$f4$datapath) })
  
  # Validate data formatting on click before entering geometry loops
  error_message <- eventReactive(input$runAnalysis, {
    req(input$f1, input$f2, input$f3, input$f4)
    data_list <- list(get_dat1(), get_dat2(), get_dat3(), get_dat4())
    check_data_integrity(data_list)
  })
  
  ## Process spatial intersections on click
  all_results <- eventReactive(input$runAnalysis, {
    msg <- check_data_integrity(list(get_dat1(), get_dat2(), get_dat3(), get_dat4()))
    req(is.null(msg))
    
    results_out = list()
    results_out$dat1 = get_dat1()
    results_out$dat2 = get_dat2()
    results_out$dat3 = get_dat3()
    results_out$dat4 = get_dat4()
    
    # Corrected internal data names and configuration parameters 
    results_out$processed_data <- process_tls_data(
      get_dat1(), get_dat2(), get_dat3(), get_dat4(), 
      name_scheme = input$target_name, 
      units = input$file_units
    )
    
    ## Determine if any artifacts were removed
    artifact_report <- attr(results_out$processed_data, "artifact_msg")
    if (!is.null(artifact_report)) {
      artifact_statement(artifact_report) 
    } else {
      artifact_statement("") 
    }
    
    ## Get the number of targets 
    results_out$target_statement <- paste0("The processed data contains coordinates for ", nrow(results_out$processed_data), " targets.")
    
    return(results_out)
  })
  
  
  
  # Duplicate File Name Warning UI rendering
  output$pre_process_error <- renderUI({
    msg <- filename_error()
    if (is.null(msg)) return(NULL)
    
    div(style = "color: #a94442; background-color: #f2dede; padding: 10px; border: 1px solid #ebccd1; border-radius: 4px; margin-bottom: 10px;",
        icon("exclamation-circle"), msg)
  })
  
  # File parsing / structural validation UI rendering
  output$main_error_ui <- renderUI({
    msg <- error_message()
    if (is.null(msg)) return(NULL)
    
    div(class = "alert alert-danger", role = "alert",
        icon("exclamation-triangle"), 
        span(style="margin-left: 10px; font-weight: bold;", msg))
  })
  
  ## Render simple target count statement
  output$target_statement <- renderText({
    req(all_results()$target_statement)
    all_results()$target_statement
  })
  
  ## Statement if artifacts were removed 
  output$artifact_out <- renderText({
    artifact_statement()
  })
  
  ## Processed Data Table Output
  output$data_table <- DT::renderDataTable({
    all_results()$processed_data
  }, options = list(
    searching = FALSE, ordering = FALSE, paging = FALSE,
    scrollY = "400px", scrollCollapse = TRUE
  ))
  
  ## Download Data handler
  output$download_data <- downloadHandler(
    filename = function() {
      paste0("processed_array_data_", Sys.Date(), ".csv")
    },
    content = function(file) {
      req(all_results()$processed_data)
      write.csv(all_results()$processed_data, file, row.names = FALSE)
    }
  )
  
  ## Dynamic download button UI placement
  output$download_ui <- renderUI({
    if (!is.null(all_results()$processed_data)) {
      downloadButton("download_data", "Download Processed Data", class = "btn-success")
    }
  })
}

# Run the application 
shinyApp(ui = ui, server = server)