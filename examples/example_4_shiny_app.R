##########################################################################################
# EXAMPLE 4: Shiny Web Interface (Minimal Demo)
#
# LEARNING OBJECTIVES:
# 1. Understand Shiny reactive programming
# 2. See how to build interactive web UIs
# 3. Integrate API calls with user interfaces
#
# NOTE: This is a minimal educational example.
# For the full-featured application, see ../app.R
##########################################################################################

library(shiny)

# Source utility functions
source("../utils.R")

cat("\n")
cat("==========================================\n")
cat("EXAMPLE 4: Shiny Web Interface\n")
cat("==========================================\n\n")

cat("This is a minimal Shiny app demonstrating key concepts.\n")
cat("For the complete implementation with Benchling integration,\n")
cat("see the main app.R file in the parent directory.\n\n")

cat("Starting Shiny app...\n")
cat("(The app will open in your web browser)\n\n")

################################################################################
# UI Definition
################################################################################

ui <- fluidPage(
  titlePanel("IC50 Calculator - Educational Example"),

  sidebarLayout(
    sidebarPanel(
      h3("Instructions"),
      p("This is a minimal Shiny app for learning purposes."),
      p("Key Shiny Concepts:"),
      tags$ul(
        tags$li("UI: Define what users see"),
        tags$li("Server: Define what happens"),
        tags$li("Reactive: UI responds to user input"),
        tags$li("Input/Output: Two-way data flow")
      ),
      hr(),
      p("For the full Benchling-integrated app, run:"),
      code("shiny::runApp('../app.R')")
    ),

    mainPanel(
      h3("Shiny App Structure"),
      p("A Shiny app has three main components:"),
      tags$ol(
        tags$li(strong("UI (User Interface):"), "What the user sees - buttons, inputs, outputs"),
        tags$li(strong("Server Function:"), "The logic that responds to user actions"),
        tags$li(strong("Reactive Values:"), "Data that updates automatically when inputs change")
      ),
      hr(),
      h4("Example: Reactive Text"),
      textInput("name", "Enter your name:", ""),
      textOutput("greeting"),
      hr(),
      h4("Main App Features"),
      p("The full app (../app.R) includes:"),
      tags$ul(
        tags$li("Analysis key input"),
        tags$li("Dataset fetching from Benchling"),
        tags$li("IC50 calculation for 24h and 48h"),
        tags$li("Interactive plot generation"),
        tags$li("Results upload to Benchling")
      ),
      hr(),
      h4("Learning Resources"),
      p("To learn more about Shiny:"),
      tags$ul(
        tags$li(tags$a(href="https://shiny.rstudio.com/tutorial/", "Official Shiny Tutorial")),
        tags$li(tags$a(href="https://mastering-shiny.org/", "Mastering Shiny (free book)"))
      )
    )
  )
)

################################################################################
# Server Function
################################################################################

server <- function(input, output) {

  # Reactive output: automatically updates when input$name changes
  output$greeting <- renderText({
    if (input$name == "") {
      "Please enter your name above."
    } else {
      paste("Hello,", input$name, "! Welcome to Shiny.")
    }
  })

  # In the full app (../app.R), the server function:
  # 1. Fetches data from Benchling (reactive to analysis key input)
  # 2. Calculates IC50 (reactive to data loading)
  # 3. Generates plots (reactive to calculation results)
  # 4. Uploads results (reactive to button clicks)
}

################################################################################
# Run the App
################################################################################

shinyApp(ui = ui, server = server)
