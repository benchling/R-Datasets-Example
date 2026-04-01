################################################################################
# OBJECTIVE: Get dataframe from Benchling and save it as an R dataframe ########
################################################################################

library(httr)
library(jsonlite)
library(base64enc)

################################################################################
# Load Configuration from Environment Variables
################################################################################

# Load credentials from .Renviron
client_id     <- Sys.getenv("BENCHLING_CLIENT_ID")
client_secret <- Sys.getenv("BENCHLING_CLIENT_SECRET")

# Check if credentials are set
if (client_id == "" || client_secret == "") {
  stop(paste(
    "Missing Benchling credentials!",
    "Please ensure BENCHLING_CLIENT_ID and BENCHLING_CLIENT_SECRET are set in .Renviron",
    "See .Renviron.example for template",
    sep = "\n"
  ))
}

# Prompt for analysis key (recommended - it changes for each analysis)
analysis_key <- Sys.getenv("BENCHLING_ANALYSIS_KEY")

if (analysis_key == "") {
  cat("\n")
  cat("========================================\n")
  cat("Enter your Benchling Analysis Key\n")
  cat("========================================\n")
  cat("The analysis key format is: ana_XXXXX:eyJhbGc...\n")
  cat("You can find this in your Benchling analysis.\n\n")

  # Prompt for analysis key
  analysis_key <- readline(prompt = "Analysis Key: ")

  # Trim whitespace
  analysis_key <- trimws(analysis_key)

  if (analysis_key == "") {
    stop("Analysis key is required. Please run the script again and provide the key.")
  }

  cat("\n✓ Analysis key provided\n\n")
}

# Parse analysis key to extract subdomain and ID
tryCatch({
  # Get the analysis ID by extracting string prior to : in analysis_key
  analysis_id <- gsub(":.*$", "", analysis_key)

  # Get the JWT Token and decode it to extract the subdomain of the tenant
  split_key <- strsplit(analysis_key, ".", fixed = TRUE)
  token     <- jsonlite::fromJSON(rawToChar(base64decode(split_key[[1]][2])))
  subdomain_raw <- token$aud

  # Extract just the subdomain (handle both "subdomain" and "subdomain.benchling.com" formats)
  subdomain <- gsub("\\.benchling\\.com$", "", subdomain_raw)

  cat("✓ Analysis key parsed successfully\n")
  cat("  Subdomain:", subdomain, "\n")
  cat("  Analysis ID:", analysis_id, "\n\n")
}, error = function(e) {
  stop(paste(
    "Failed to parse analysis key!",
    "Please check that you've entered the complete key in format: ana_XXXXX:eyJhbGc...",
    "\nError:", e$message,
    sep = "\n"
  ))
})

################################################################################
# Generate Bearer Token
################################################################################

cat("Authenticating with Benchling API...\n")

# Construct url
# The resulting URL should look like: https://<subdomain>.benchling.com/api/v2/token
api_path <- '/api/v2/token'
url      <- paste("https://", subdomain, ".benchling.com", api_path, sep = "")

request_payload <-
  paste("client_id=", client_id,
        "&client_secret=", client_secret,
        "&grant_type=client_credentials", sep = "")

# Perform a post request and get the token
token_request <- httr::POST(
  url = url,
  body = request_payload,
  httr::accept('application/json'),
  httr::content_type('application/x-www-form-urlencoded')
)

# Check for authentication errors
if (token_request$status_code != 200) {
  stop(paste(
    "Authentication failed! Status code:", token_request$status_code,
    "\nPlease check your BENCHLING_CLIENT_ID and BENCHLING_CLIENT_SECRET",
    sep = ""
  ))
}

# Use the jsonLite library to read the Json body
request_body <- jsonlite::fromJSON(rawToChar(token_request$content))

# Bearer Token needs to be regenerated every 900 seconds
access_token <- request_body$access_token

cat("✓ Authentication successful\n")
cat("  Token expires in:", request_body$expires_in, "seconds (15 minutes)\n\n")

###############################################################
# Use the Get analysis endpoint and retrieve the dataframe id
###############################################################

cat("Fetching analysis metadata...\n")

# Construct url
# The resulting URL should look like: https://<subdomain>.benchling.com/api/v2-beta/analyses/ana_ABCD1234
api_path <- "/api/v2-beta/analyses/"
url      <-
  paste("https://", subdomain, ".benchling.com", api_path, analysis_id, sep = "")

# Perform a get request
analysis_response <-
  httr::GET(url,
            add_headers(
              Accept = 'application/json',
              Authorization = paste("Bearer", access_token, sep = " ")
            ))

# Check for errors
if (analysis_response$status_code != 200) {
  stop(paste(
    "Failed to fetch analysis! Status code:", analysis_response$status_code,
    "\nPlease check your BENCHLING_ANALYSIS_KEY",
    sep = ""
  ))
}

# Use the jsonlite library to read the JSON body
analysis_body <-
  jsonlite::fromJSON(rawToChar(analysis_response$content))

# Get the dataframe ID
# Note: This assumes there is a single input dataframe
dataframe_id <- c(analysis_body$dataFrameIds)

if (length(dataframe_id) == 0) {
  stop(paste(
    "No input dataframes found in analysis!",
    "Please attach a dataset to your analysis in Benchling",
    sep = "\n"
  ))
}

# Get the folder ID
folder_id <- c(analysis_body$folderId)

cat("✓ Analysis metadata retrieved\n")
cat("  Dataframe ID:", dataframe_id, "\n")
cat("  Folder ID:", folder_id, "\n\n")

################################################################
# Use the Get dataframe endpoint and retrieve the dataframe
################################################################

cat("Downloading dataset...\n")

# Construct url
# The resulting URL should look like: https://<subdomain>.benchling.com/api/v2-beta/data-frames/dset_bHbGo1FP79Kl)
api_path <- "/api/v2-beta/data-frames/"
url <- paste("https://", subdomain, ".benchling.com", api_path, dataframe_id, sep = "")

# Perform a get request
dataframe_response <-
  httr::GET(url,
            add_headers(
              Accept = 'application/json',
              Authorization = paste("Bearer", access_token, sep = " ")
            ))

# Check for errors
if (dataframe_response$status_code != 200) {
  stop(paste(
    "Failed to fetch dataframe! Status code:", dataframe_response$status_code,
    sep = ""
  ))
}

# Use the jsonlite library to read the JSON body
dataframe_body <-
  jsonlite::fromJSON(rawToChar(dataframe_response$content))

# Retrieve the url to retrieve the dataframe in CSV format
dataframe_url <- c(dataframe_body$manifest$url)

# Read the dataframe csv and save it as an R dataframe
df <- read.csv(dataframe_url)

cat("✓ Dataset loaded successfully\n")
cat("  Rows:", nrow(df), "\n")
cat("  Columns:", ncol(df), "\n")
cat("  Column names:", paste(names(df), collapse = ", "), "\n\n")

cat("==========================================\n")
cat("SUCCESS! Dataset ready for analysis\n")
cat("==========================================\n")
cat("Available variables:\n")
cat("  df            - Dataset as R dataframe\n")
cat("  subdomain     - Benchling tenant subdomain\n")
cat("  analysis_id   - Analysis ID\n")
cat("  access_token  - Bearer token (valid for 15 min)\n")
cat("  folder_id     - Folder ID for uploads\n")
cat("\nNext step: Run results_analysis.R\n")
