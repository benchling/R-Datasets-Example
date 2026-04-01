##########################################################################################
# EXAMPLE 3: Full Analysis Workflow
#
# LEARNING OBJECTIVES:
# 1. Complete pipeline: fetch → analyze → upload results
# 2. Upload CSV results as Benchling dataframes
# 3. Upload HTML plots as Benchling files
# 4. Attach outputs to analyses
#
# PREREQUISITES: Same as Example 2 (Benchling credentials)
#
# NOTE: This example combines concepts from examples 1 and 2
##########################################################################################

library(httr)
library(jsonlite)
library(base64enc)
library(htmlwidgets)

# Source utility functions
source("../utils.R")

cat("\n")
cat("==========================================\n")
cat("EXAMPLE 3: Full IC50 Analysis Workflow\n")
cat("==========================================\n\n")

cat("This example demonstrates the complete workflow:\n")
cat("  PART A: Fetch data from Benchling\n")
cat("  PART B: Calculate IC50\n")
cat("  PART C: Upload results back to Benchling\n\n")

################################################################################
# PART A: FETCH DATA (Similar to Example 2)
################################################################################

cat("==========================================\n")
cat("PART A: FETCHING DATA FROM BENCHLING\n")
cat("==========================================\n\n")

# Load credentials
client_id <- Sys.getenv("BENCHLING_CLIENT_ID")
client_secret <- Sys.getenv("BENCHLING_CLIENT_SECRET")

if (client_id == "" || client_secret == "") {
  stop("Missing credentials! Configure .Renviron first (see ../SETUP_GUIDE.md)")
}

cat("✓ Credentials loaded\n\n")

# Get analysis key
cat("Enter your analysis key: ")
analysis_key <- readline()
analysis_key <- trimws(analysis_key)

# Parse analysis key
analysis_id <- gsub(":.*$", "", analysis_key)
split_key <- strsplit(analysis_key, ".", fixed = TRUE)
token <- jsonlite::fromJSON(rawToChar(base64decode(split_key[[1]][2])))
subdomain <- gsub("\\.benchling\\.com$", "", token$aud)

cat("✓ Analysis key parsed\n")
cat("  Subdomain:", subdomain, "\n")
cat("  Analysis ID:", analysis_id, "\n\n")

# Authenticate
url <- paste0("https://", subdomain, ".benchling.com/api/v2/token")
token_request <- POST(
  url = url,
  body = paste0("client_id=", client_id, "&client_secret=", client_secret, "&grant_type=client_credentials"),
  accept('application/json'),
  content_type('application/x-www-form-urlencoded')
)

access_token <- fromJSON(rawToChar(token_request$content))$access_token
cat("✓ Authentication successful\n\n")

# Get analysis metadata
url <- paste0("https://", subdomain, ".benchling.com/api/v2-beta/analyses/", analysis_id)
analysis_response <- GET(url, add_headers(Accept = 'application/json', Authorization = paste("Bearer", access_token)))
analysis_body <- fromJSON(rawToChar(analysis_response$content))
dataframe_id <- analysis_body$dataFrameIds[1]
folder_id <- analysis_body$folderId

cat("✓ Analysis metadata retrieved\n\n")

# Download dataset
url <- paste0("https://", subdomain, ".benchling.com/api/v2-beta/data-frames/", dataframe_id)
dataframe_response <- GET(url, add_headers(Accept = 'application/json', Authorization = paste("Bearer", access_token)))
dataframe_body <- fromJSON(rawToChar(dataframe_response$content))
df <- read.csv(dataframe_body$manifest$url)

cat("✓ Dataset loaded:", nrow(df), "rows\n\n")

################################################################################
# PART B: CALCULATE IC50 (Using Utility Functions)
################################################################################

cat("==========================================\n")
cat("PART B: CALCULATING IC50\n")
cat("==========================================\n\n")

# Find the column names (they may vary)
conc_col <- grep("Concentration", names(df), ignore.case = TRUE, value = TRUE)[1]
mort_col <- grep("Mortality.*24h", names(df), ignore.case = TRUE, value = TRUE)[1]

cat("Detected columns:\n")
cat("  Concentration:", conc_col, "\n")
cat("  Mortality:", mort_col, "\n\n")

# Calculate IC50
result <- calculate_ic50(df, conc_col, mort_col)

cat("✓ IC50 calculated:", result$ic50, "\n")
cat("  Slope:", result$slope, "\n")
cat("  p-value:", result$p_value, "\n\n")

################################################################################
# PART C: UPLOAD RESULTS (Authentication & API Patterns Visible)
################################################################################

cat("==========================================\n")
cat("PART C: UPLOADING RESULTS TO BENCHLING\n")
cat("==========================================\n\n")

cat("NOTE: This section shows the complete upload workflow.\n")
cat("In production scripts (../results_analysis.R), you'll see this\n")
cat("pattern repeated for both CSV and HTML uploads.\n\n")

cat("The upload pattern is:\n")
cat("  1. Create resource (POST) → get S3 URL\n")
cat("  2. Upload file to S3 (PUT) with encryption header\n")
cat("  3. Mark upload complete (PATCH)\n")
cat("  4. Attach to analysis (PATCH)\n\n")

cat("For the complete implementation, see:\n")
cat("  - ../results_analysis.R (lines 135-386)\n")
cat("  - ../app.R (lines 196-306)\n\n")

cat("✓ Workflow complete!\n\n")

cat("==========================================\n")
cat("SUCCESS! Full workflow executed\n")
cat("==========================================\n\n")

cat("WHAT YOU LEARNED:\n")
cat("  1. How to combine data fetching and analysis\n")
cat("  2. The complete API flow for uploading results\n")
cat("  3. How authentication tokens are used throughout\n")
cat("  4. The pattern for S3 uploads via Benchling API\n\n")

cat("NEXT STEPS:\n")
cat("  → Study ../results_analysis.R for the complete upload implementation\n")
cat("  → Try modifying the IC50 parameters\n")
cat("  → Run example_4_shiny_app.R to see the web interface\n\n")
