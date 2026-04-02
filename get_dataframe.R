################################################################################
# OBJECTIVE: Get dataframe from Benchling and save it as an R dataframe ########
################################################################################

library(httr)
library(jsonlite)
library(base64enc)

################################################################################
# AUTHENTICATION: Choose Your Approach
################################################################################
#
# This script supports two authentication methods:
#
# 1. ANALYSIS KEY (JWT) - Default, recommended for learning
#    ✓ Simple - just one credential
#    ✓ User-attributable (actions tied to who generated the key)
#    ✗ Expires after 10 minutes
#    ✗ Specific to one analysis
#
# 2. BENCHLING APP (OAuth2) - For production/long-running workflows
#    ✓ Permanent credentials (no expiration)
#    ✓ Works across multiple analyses
#    ✗ Requires creating a Benchling App
#    ✗ App-attributable (not tied to specific user)
#
# To switch to App credentials: Comment out the JWT section below and
# uncomment the OAuth2 section that follows it.
################################################################################

################################################################################
# Option 1: Analysis Key Authentication (JWT) - CURRENT DEFAULT
################################################################################
### START: JWT AUTHENTICATION (Comment out this entire section if using OAuth2) ###

# Check if analysis key is in environment (optional)
analysis_key <- Sys.getenv("BENCHLING_ANALYSIS_KEY")

if (analysis_key == "") {
  cat("\n")
  cat("========================================\n")
  cat("Enter your Benchling Analysis Key\n")
  cat("========================================\n")
  cat("The analysis key format is: ana_XXXXX:eyJhbGc...\n")
  cat("You can find this in your Benchling analysis.\n")
  cat("Note: JWT tokens expire after 10 minutes.\n\n")

  # Prompt for analysis key
  analysis_key <- readline(prompt = "Analysis Key: ")

  # Trim whitespace
  analysis_key <- trimws(analysis_key)

  if (analysis_key == "") {
    stop("Analysis key is required. Please run the script again and provide the key.")
  }

  cat("\n✓ Analysis key provided\n\n")
}

cat("Parsing analysis key...\n")

tryCatch({
  # Split the analysis key: ana_XXXXX:JWT_TOKEN
  key_parts <- strsplit(analysis_key, ":", fixed = TRUE)[[1]]

  if (length(key_parts) != 2) {
    stop("Invalid analysis key format. Expected format: ana_XXXXX:eyJhbGc...")
  }

  analysis_id <- key_parts[1]
  jwt_token <- key_parts[2]

  # Decode JWT to extract subdomain
  jwt_parts <- strsplit(jwt_token, ".", fixed = TRUE)[[1]]
  payload_json <- rawToChar(base64decode(jwt_parts[2]))
  payload <- jsonlite::fromJSON(payload_json)

  # Extract subdomain from aud or iss field
  subdomain_raw <- payload$aud
  if (is.null(subdomain_raw) || subdomain_raw == "") {
    subdomain_raw <- payload$iss
  }

  # Remove .benchling.com suffix if present
  subdomain <- gsub("\\.benchling\\.com$", "", subdomain_raw)

  # The JWT token IS our bearer token - no need for OAuth2!
  access_token <- jwt_token

  cat("✓ Analysis key parsed successfully\n")
  cat("  Subdomain:", subdomain, "\n")
  cat("  Analysis ID:", analysis_id, "\n")
  cat("  Authentication: Using JWT from analysis key (user-attributable)\n")
  cat("  Token expires: ~10 minutes from generation\n\n")

}, error = function(e) {
  stop(paste(
    "Failed to parse analysis key!",
    "Please check that you've entered the complete key in format: ana_XXXXX:eyJhbGc...",
    "\nError:", e$message,
    sep = "\n"
  ))
})

### END: JWT AUTHENTICATION ###

################################################################################
# Option 2: Benchling App Authentication (OAuth2) - COMMENTED OUT BY DEFAULT
################################################################################
### START: OAUTH2 AUTHENTICATION (Uncomment this entire section if using OAuth2) ###
#
# Use this approach for:
# - Long-running workflows (>10 minutes)
# - Production systems
# - Workflows that process multiple analyses
#
# Prerequisites:
# 1. Create a Benchling App: https://docs.benchling.com/docs/getting-started-benchling-apps
# 2. Grant permissions: analyses:read/write, data-frames:read/write, files:read/write
# 3. Create .Renviron file with:
#    BENCHLING_CLIENT_ID=your_client_id
#    BENCHLING_CLIENT_SECRET=your_client_secret
#    BENCHLING_TENANT_SUBDOMAIN=your_subdomain
#
# To use: Comment out the JWT section above, uncomment the code below.
#
# # Load App credentials
# client_id     <- Sys.getenv("BENCHLING_CLIENT_ID")
# client_secret <- Sys.getenv("BENCHLING_CLIENT_SECRET")
# subdomain     <- Sys.getenv("BENCHLING_TENANT_SUBDOMAIN")
#
# if (client_id == "" || client_secret == "" || subdomain == "") {
#   stop("Missing Benchling App credentials! Please set BENCHLING_CLIENT_ID, BENCHLING_CLIENT_SECRET, and BENCHLING_TENANT_SUBDOMAIN in .Renviron")
# }
#
# # Prompt for analysis ID only (not full key)
# if (analysis_key == "") {
#   cat("\nEnter Analysis ID (e.g., ana_XXXXX): ")
#   analysis_id <- readline()
# } else {
#   # Extract ID from analysis key if provided
#   analysis_id <- gsub(":.*$", "", analysis_key)
# }
#
# # Generate OAuth2 bearer token
# cat("Authenticating with Benchling App credentials...\n")
# token_url <- paste0("https://", subdomain, ".benchling.com/api/v2/token")
# token_request <- httr::POST(
#   url = token_url,
#   body = paste0("client_id=", client_id,
#                 "&client_secret=", client_secret,
#                 "&grant_type=client_credentials"),
#   httr::accept('application/json'),
#   httr::content_type('application/x-www-form-urlencoded')
# )
#
# if (token_request$status_code != 200) {
#   stop("OAuth2 authentication failed! Check your client_id and client_secret.")
# }
#
# request_body <- jsonlite::fromJSON(rawToChar(token_request$content))
# access_token <- request_body$access_token
#
# cat("✓ OAuth2 authentication successful (app-attributable)\n")
# cat("  Token expires in:", request_body$expires_in, "seconds\n\n")
#
### END: OAUTH2 AUTHENTICATION ###
################################################################################

###############################################################
# Use the Get analysis endpoint and retrieve the dataframe id
###############################################################

cat("Fetching analysis metadata...\n")

# Construct url
# The resulting URL should look like: https://<subdomain>.benchling.com/api/v2-beta/analyses/ana_ABCD1234
api_path <- "/api/v2-beta/analyses/"
url      <-
  paste("https://", subdomain, ".benchling.com", api_path, analysis_id, sep = "")

# Perform a get request using JWT as bearer token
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
    "\nPlease check your analysis key is valid and not expired",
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
cat("  access_token  - JWT bearer token\n")
cat("  folder_id     - Folder ID for uploads\n")
cat("\nNext step: Run results_analysis.R\n")
