################################################################################
# OBJECTIVE: Get dataframe from Benchling and save it as an R dataframe ########
################################################################################

library(httr)
library(jsonlite)
library(base64enc)

################################################################################
# Get Analysis Key (Only Credential Needed!)
################################################################################

# Check if analysis key is in environment (optional)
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

################################################################################
# Parse Analysis Key and Extract Authentication Token
################################################################################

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
  cat("  Authentication: Using JWT from analysis key\n\n")

}, error = function(e) {
  stop(paste(
    "Failed to parse analysis key!",
    "Please check that you've entered the complete key in format: ana_XXXXX:eyJhbGc...",
    "\nError:", e$message,
    sep = "\n"
  ))
})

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
