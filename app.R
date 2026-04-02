# Load R packages
library(shiny)
library(shinythemes)
library(httr)
library(jsonlite)
library(base64enc)
library(digest)
library(shinycssloaders)
library(dplyr)
library(htmlwidgets)

# Source utility functions
source("utils.R")

# Define UI
ui <- fluidPage(theme = shinytheme("cerulean"),

  navbarPage(
    "IC50 Calculation",

    tabPanel("Import Dataset",

             sidebarPanel(
               tags$h3("Input:"),
               textInput("DatasetKey", "Analysis Key:", ""),
               actionButton("submitbutton", "Get Dataset", class = "btn btn-primary"),
               actionButton("sendresultAnalysis", "Send Analysis", class = "btn btn-primary")
             ),

             mainPanel(
               tags$label(h4("Tenant Subdomain")),
               verbatimTextOutput("subdomain"),
               verbatimTextOutput("analysis") %>% withSpinner(color="#0dc5c1"),
               tableOutput('tabledata')
             )
    ),

    tabPanel("Regression Algorithm",
             mainPanel(
               tags$h2("4-Parameter Log-Logistic Model (LL.4)"),
               tags$p("IC50 calculations use dose-response curve fitting with the drc package.")
             )
    )
  )
)

# Define server function
server <- function(input, output) {

  ################################################################################
  # AUTHENTICATION: This app uses Analysis Key (JWT) by default
  #
  # To switch to Benchling App credentials for long-running workflows:
  # 1. See commented OAuth2 code in get_dataframe.R for the pattern
  # 2. Load credentials at app startup (before ui definition)
  # 3. Comment out the JWT sections below (marked with START/END)
  # 4. Uncomment and adapt OAuth2 code from get_dataframe.R
  # 5. Change UI label from "Analysis Key" to "Analysis ID"
  #
  # Current approach: User-attributable, 10-minute expiration
  # OAuth2 approach: App-attributable, permanent credentials
  ################################################################################

  ### START: JWT AUTHENTICATION (Comment out these sections if using OAuth2) ###

  # Extract subdomain from analysis key JWT
  subdomain <- reactive({
    split_key <- strsplit(input$DatasetKey, ".", fixed = TRUE)
    payload <- jsonlite::fromJSON(rawToChar(base64decode(split_key[[1]][2])))
    subdomain_raw <- payload$aud
    # Remove .benchling.com if present
    gsub("\\.benchling\\.com$", "", subdomain_raw)
  })

  # Get dataset from Benchling
  datasetInput <- reactive({

    # Parse analysis key to extract JWT token
    key_parts <- strsplit(input$DatasetKey, ":", fixed = TRUE)[[1]]
    analysis_id <- key_parts[1]
    access_token <- key_parts[2]  # JWT token IS the bearer token!

    ### END: JWT AUTHENTICATION ###

    ### START: OAUTH2 AUTHENTICATION (Uncomment and adapt from get_dataframe.R if needed) ###
    # See get_dataframe.R lines 108-167 for the complete OAuth2 implementation pattern
    ### END: OAUTH2 AUTHENTICATION ###

    # Get analysis
    endpoint <- "/api/v2-beta/analyses/"
    URL <- paste("https://", isolate(subdomain()), ".benchling.com", endpoint, analysis_id, sep = "")

    analysis_req <- GET(URL, add_headers(
      Accept = 'application/json',
      Authorization = paste("Bearer", access_token)
    ))
    dat <- jsonlite::fromJSON(rawToChar(analysis_req$content))

    datasetId <- c(dat$dataFrameIds)[1]
    folder_id <- c(dat$folderId)

    # Store for later use
    assign("access_token", access_token, envir = .GlobalEnv)
    assign("folder_id", folder_id, envir = .GlobalEnv)
    assign("analysis_id", analysis_id, envir = .GlobalEnv)

    # Get dataset
    endpoint <- "/api/v2-beta/data-frames/"
    URL <- paste("https://", isolate(subdomain()), ".benchling.com", endpoint, datasetId, sep = "")

    Dataset_req <- GET(URL, add_headers(
      Accept = 'application/json',
      Authorization = paste("Bearer", access_token)
    ))
    dat <- jsonlite::fromJSON(rawToChar(Dataset_req$content))

    DatasetUrl <- c(dat$manifest$url)
    df <- read.csv(DatasetUrl)

    df
  })

  # Process analysis and upload results
  analysis <- reactive({

    df <- datasetInput()

    # Find concentration column
    conc_col <- grep("^Concentration$|Cell\\.Mortality\\.Concentration",
                     names(df), ignore.case = TRUE, value = TRUE)[1]

    # Find mortality columns
    mort_24h_col <- grep("Mortality\\.24h|Mortality.24h",
                         names(df), ignore.case = TRUE, value = TRUE)[1]
    mort_48h_col <- grep("Mortality\\.48h|Mortality.48h",
                         names(df), ignore.case = TRUE, value = TRUE)[1]

    # Calculate IC50 for 24h using utility function
    result_24 <- calculate_ic50(df, conc_col, mort_24h_col)
    IC50_24 <- result_24$ic50
    slope_24 <- result_24$slope

    # Calculate IC50 for 48h using utility function
    result_48 <- calculate_ic50(df, conc_col, mort_48h_col)
    IC50_48 <- result_48$ic50
    slope_48 <- result_48$slope

    # Create plotly graphs using utility function
    imageName_24 <- "mortality_24h.html"
    File_24 <- tempfile(fileext = ".html")

    plot_24 <- create_ic50_plot(df, conc_col, mort_24h_col, IC50_24, slope_24,
                                title = "IC50 24h Dose-Response")
    saveWidget(widget = plot_24, file = File_24, selfcontained = TRUE)

    imageName_48 <- "mortality_48h.html"
    File_48 <- tempfile(fileext = ".html")

    plot_48 <- create_ic50_plot(df, conc_col, mort_48h_col, IC50_48, slope_48,
                                title = "IC50 48h Dose-Response")
    saveWidget(widget = plot_48, file = File_48, selfcontained = TRUE)

    # Upload files to Benchling
    upload_file <- function(filepath, filename, folder_id, access_token, subdomain) {
      endpoint <- "/api/v2-beta/files"
      URL <- paste("https://", subdomain, ".benchling.com", endpoint, sep = "")

      my_data <- readBin(filepath, "raw", 10e6)

      filePostBody <- list(name = filename, folderId = folder_id, filename = filename)
      filePostResponse <- httr::POST(
        url = URL,
        body = toJSON(filePostBody, pretty = TRUE, auto_unbox = TRUE),
        httr::accept('application/json'),
        httr::add_headers('Authorization' = paste("Bearer", access_token)),
        httr::content_type('application/json')
      )

      dat <- jsonlite::fromJSON(rawToChar(filePostResponse$content))
      fileID <- dat$id
      s3_Put_Url <- filePostResponse$headers$`content-location`

      s3FileUpload <- httr::PUT(
        url = s3_Put_Url,
        body = my_data,
        httr::add_headers('x-amz-server-side-encryption' = 'AES256')
      )

      if (s3FileUpload$status_code == 200) {
        endpoint <- "/api/v2-beta/files/"
        URL <- paste("https://", subdomain, ".benchling.com", endpoint, fileID, sep = "")

        s3FileUploadStatus <- list(uploadStatus = 'SUCCEEDED')

        PatchFile <- httr::PATCH(
          url = URL,
          body = toJSON(s3FileUploadStatus, pretty = TRUE, auto_unbox = TRUE),
          httr::accept('application/json'),
          httr::add_headers('Authorization' = paste("Bearer", access_token)),
          httr::content_type('application/json')
        )
      }

      fileID
    }

    fileID_24 <- upload_file(File_24, imageName_24, folder_id, access_token, isolate(subdomain()))
    fileID_48 <- upload_file(File_48, imageName_48, folder_id, access_token, isolate(subdomain()))

    # Create and upload CSV results
    Cell <- rep("Cell Line", 2)
    Hours <- c(24, 48)
    Function <- c('LL.4', 'LL.4')
    IC50 <- c(IC50_24, IC50_48)

    Csv_df <- data.frame(Cell, Hours, Function, IC50)

    Csv_file <- tempfile(fileext = ".csv")
    write.csv(Csv_df, Csv_file, row.names = FALSE)

    # Upload CSV as dataframe
    endpoint <- "/api/v2-beta/data-frames"
    URL <- paste("https://", isolate(subdomain()), ".benchling.com", endpoint, sep = "")

    my_data <- readBin(Csv_file, "raw", 10e6)

    DatasetBody <- list(manifest = list(list(fileName = "mortality.csv")), name = 'MortalityIC50')

    DatasetPostResponse <- httr::POST(
      url = URL,
      body = toJSON(DatasetBody, pretty = TRUE, auto_unbox = TRUE),
      httr::accept('application/json'),
      httr::add_headers('Authorization' = paste("Bearer", access_token)),
      httr::content_type('application/json')
    )

    dat <- jsonlite::fromJSON(rawToChar(DatasetPostResponse$content))
    DatasetID_Result <- dat$id
    s3_Put_Url <- dat$manifest$url

    s3FileUpload <- httr::PUT(
      url = s3_Put_Url,
      body = my_data,
      httr::add_headers('x-amz-server-side-encryption' = 'AES256')
    )

    if (s3FileUpload$status_code == 200) {
      endpoint <- "/api/v2-beta/data-frames/"
      URL <- paste("https://", isolate(subdomain()), ".benchling.com", endpoint, DatasetID_Result, sep = "")

      DatasetStatusBody <- list(uploadStatus = "IN_PROGRESS")

      PatchFile <- httr::PATCH(
        url = URL,
        body = toJSON(DatasetStatusBody, pretty = TRUE, auto_unbox = TRUE),
        httr::accept('application/json'),
        httr::add_headers('Authorization' = paste("Bearer", access_token)),
        httr::content_type('application/json')
      )
    }

    # Patch analysis with outputs
    endpoint <- "/api/v2-beta/analyses/"
    URL <- paste("https://", isolate(subdomain()), ".benchling.com", endpoint, analysis_id, sep = "")

    Analysisfiles <- list(fileIds = list(fileID_24, fileID_48), dataFrameIds = list(DatasetID_Result))

    PatchAnalysis <- httr::PATCH(
      url = URL,
      body = toJSON(Analysisfiles, pretty = TRUE, auto_unbox = TRUE),
      httr::accept('application/json'),
      httr::add_headers('Authorization' = paste("Bearer", access_token)),
      httr::content_type('application/json')
    )

    dat <- jsonlite::fromJSON(rawToChar(PatchAnalysis$content))
    paste("Analysis complete! Status:", dat$status)
  })

  # Outputs
  output$subdomain <- renderText({
    if (input$submitbutton > 0) {
      isolate(subdomain())
    } else {
      "Enter Analysis Key"
    }
  })

  output$tabledata <- renderTable({
    if (input$submitbutton > 0) {
      datasetInput()
    }
  })

  output$analysis <- renderText({
    if (input$sendresultAnalysis > 0) {
      isolate(analysis())
    } else {
      "Click 'Send Analysis' to process"
    }
  })
}

shinyApp(ui = ui, server = server)
