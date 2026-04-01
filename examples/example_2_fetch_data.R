##########################################################################################
# EXAMPLE 2: Fetch Data from Benchling API
#
# LEARNING OBJECTIVES:
# 1. Authenticate with Benchling using OAuth2 client credentials
# 2. Parse analysis keys and extract JWT tokens
# 3. Make authenticated API calls to retrieve datasets
# 4. Understand bearer token management
#
# PREREQUISITES:
# - .Renviron configured with BENCHLING_CLIENT_ID and BENCHLING_CLIENT_SECRET
# - Benchling analysis with attached dataset
# - Analysis key from Benchling
##########################################################################################

library(httr)
library(jsonlite)
library(base64enc)

cat("\n")
cat("=========================================\n")
cat("EXAMPLE 2: Fetch Data from Benchling\n")
cat("=========================================\n\n")

################################################################################
# STEP 1: Load Credentials from Environment
################################################################################

cat("STEP 1: Loading credentials from .Renviron...\n")

# Benchling apps use OAuth2 client credentials for authentication
# These should be stored in .Renviron, NOT in code!
client_id <- Sys.getenv("BENCHLING_CLIENT_ID")
client_secret <- Sys.getenv("BENCHLING_CLIENT_SECRET")

if (client_id == "" || client_secret == "") {
  stop(paste(
    "❌ Missing credentials!",
    "",
    "Please configure .Renviron with:",
    "  BENCHLING_CLIENT_ID=your_client_id",
    "  BENCHLING_CLIENT_SECRET=your_client_secret",
    "",
    "See ../SETUP_GUIDE.md for detailed instructions",
    sep = "\n"
  ))
}

cat("✓ Credentials loaded from environment\n")
cat("  Client ID:", substr(client_id, 1, 8), "... (truncated)\n\n")

################################################################################
# STEP 2: Get Analysis Key from User
################################################################################

cat("STEP 2: Enter your analysis key\n")
cat("  The analysis key is a JWT token that contains:\n")
cat("  - Your tenant subdomain\n")
cat("  - The analysis ID\n")
cat("  - Authentication information\n\n")
cat("  Format: ana_XXXXX:eyJhbGc...\n")
cat("  (Find this in your Benchling analysis)\n\n")

# Prompt for the analysis key
# In production, this might come from a command-line argument or config file
analysis_key <- readline(prompt = "Analysis Key: ")
analysis_key <- trimws(analysis_key)

if (analysis_key == "") {
  stop("❌ Analysis key is required. Please run again and provide the key.")
}

cat("\n✓ Analysis key provided\n\n")

################################################################################
# STEP 3: Parse Analysis Key (JWT Token)
################################################################################

cat("STEP 3: Parsing analysis key (JWT token)...\n")
cat("  JWT tokens have three parts separated by dots:\n")
cat("  - Header (algorithm info)\n")
cat("  - Payload (data we need)\n")
cat("  - Signature (verification)\n\n")

# Extract analysis ID from the part before the colon
# Format is: ana_XXXXX:jwt_token
analysis_id <- gsub(":.*$", "", analysis_key)

# Parse the JWT to extract tenant information
# JWT tokens are base64-encoded JSON
split_key <- strsplit(analysis_key, ".", fixed = TRUE)

# Decode the payload (second part of the JWT)
token_payload <- jsonlite::fromJSON(rawToChar(base64decode(split_key[[1]][2])))

# Extract subdomain and clean up any .benchling.com suffix
subdomain_raw <- token_payload$aud
subdomain <- gsub("\\.benchling\\.com$", "", subdomain_raw)

cat("✓ JWT parsed successfully\n")
cat("  Tenant subdomain:", subdomain, "\n")
cat("  Analysis ID:", analysis_id, "\n\n")

# Understanding JWT:
# The "aud" (audience) field tells us which Benchling tenant this analysis belongs to
# This is why we don't need to manually specify the tenant - it's in the key!

################################################################################
# STEP 4: Authenticate with Benchling (Get Bearer Token)
################################################################################

cat("STEP 4: Authenticating with Benchling API...\n")
cat("  Using OAuth2 client credentials flow\n")
cat("  Endpoint: /api/v2/token\n\n")

# Construct the authentication URL
url <- paste0("https://", subdomain, ".benchling.com/api/v2/token")

# OAuth2 client credentials request
# This is a standard OAuth2 flow for server-to-server authentication
request_payload <- paste0(
  "client_id=", client_id,
  "&client_secret=", client_secret,
  "&grant_type=client_credentials"
)

# Make the POST request to get a bearer token
token_request <- POST(
  url = url,
  body = request_payload,
  accept('application/json'),
  content_type('application/x-www-form-urlencoded')
)

# Check for authentication errors
if (token_request$status_code != 200) {
  stop(paste(
    "❌ Authentication failed! Status code:", token_request$status_code,
    "\nPlease check:",
    "  1. Your BENCHLING_CLIENT_ID and BENCHLING_CLIENT_SECRET are correct",
    "  2. Your Benchling app has the required permissions",
    "  3. Your credentials haven't expired",
    sep = "\n"
  ))
}

# Extract the bearer token from the response
request_body <- fromJSON(rawToChar(token_request$content))
access_token <- request_body$access_token
expires_in <- request_body$expires_in

cat("✓ Authentication successful!\n")
cat("  Token type: Bearer\n")
cat("  Expires in:", expires_in, "seconds (", expires_in / 60, "minutes)\n\n")

# Important: Bearer tokens expire!
# You'll need to re-authenticate if your script takes longer than 15 minutes

################################################################################
# STEP 5: Fetch Analysis Metadata
################################################################################

cat("STEP 5: Fetching analysis metadata...\n")
cat("  Endpoint: /api/v2-beta/analyses/", analysis_id, "\n\n", sep = "")

# Construct the API URL
url <- paste0("https://", subdomain, ".benchling.com/api/v2-beta/analyses/", analysis_id)

# Make authenticated GET request
# The bearer token goes in the Authorization header
analysis_response <- GET(
  url,
  add_headers(
    Accept = 'application/json',
    Authorization = paste("Bearer", access_token)
  )
)

# Check for errors
if (analysis_response$status_code != 200) {
  stop(paste(
    "❌ Failed to fetch analysis! Status code:", analysis_response$status_code,
    "\nPlease check:",
    "  1. The analysis ID is correct",
    "  2. You have permission to access this analysis",
    "  3. The analysis exists in Benchling",
    sep = "\n"
  ))
}

# Parse the JSON response
analysis_body <- fromJSON(rawToChar(analysis_response$content))

# Extract the dataframe ID (we assume the first input dataframe)
dataframe_id <- analysis_body$dataFrameIds[1]
folder_id <- analysis_body$folderId

cat("✓ Analysis metadata retrieved\n")
cat("  Analysis name:", analysis_body$name, "\n")
cat("  Dataframe ID:", dataframe_id, "\n")
cat("  Folder ID:", folder_id, "\n\n")

################################################################################
# STEP 6: Download Dataset
################################################################################

cat("STEP 6: Downloading dataset...\n")
cat("  Endpoint: /api/v2-beta/data-frames/", dataframe_id, "\n\n", sep = "")

# Get dataframe metadata
url <- paste0("https://", subdomain, ".benchling.com/api/v2-beta/data-frames/", dataframe_id)

dataframe_response <- GET(
  url,
  add_headers(
    Accept = 'application/json',
    Authorization = paste("Bearer", access_token)
  )
)

# Check for errors
if (dataframe_response$status_code != 200) {
  stop(paste(
    "❌ Failed to fetch dataframe! Status code:", dataframe_response$status_code,
    sep = ""
  ))
}

# Parse response to get the CSV download URL
dataframe_body <- fromJSON(rawToChar(dataframe_response$content))
dataframe_url <- dataframe_body$manifest$url

cat("  Dataframe name:", dataframe_body$name, "\n")
cat("  S3 URL obtained (presigned URL)\n\n")

# Download the CSV from S3
# Benchling provides presigned S3 URLs for secure file downloads
df <- read.csv(dataframe_url)

cat("✓ Dataset downloaded successfully\n")
cat("  Rows:", nrow(df), "\n")
cat("  Columns:", ncol(df), "\n")
cat("  Column names:", paste(names(df), collapse = ", "), "\n\n")

# Display first few rows
cat("First few rows:\n")
print(head(df, 3))
cat("\n")

################################################################################
# Success Message
################################################################################

cat("=====================================\n")
cat("SUCCESS!\n")
cat("=====================================\n")
cat("Dataset is now available as 'df' in your R environment\n\n")

cat("KEY CONCEPTS YOU LEARNED:\n")
cat("  1. JWT Analysis Keys:\n")
cat("     - Contain tenant and analysis information\n")
cat("     - Can be parsed to extract metadata\n\n")
cat("  2. OAuth2 Authentication:\n")
cat("     - Client credentials grant temporary access\n")
cat("     - Bearer tokens expire after 15 minutes\n\n")
cat("  3. Benchling API Structure:\n")
cat("     - RESTful endpoints (GET, POST, PATCH)\n")
cat("     - JSON request/response format\n")
cat("     - Bearer token authentication\n\n")
cat("  4. Data Access Pattern:\n")
cat("     - Analysis → Dataframe ID → S3 URL → CSV\n")
cat("     - Presigned URLs for secure downloads\n\n")

cat("WHAT YOU CAN DO NEXT:\n")
cat("  → The 'df' variable contains your dataset\n")
cat("  → Try: head(df) to see the data\n")
cat("  → Try: str(df) to see the structure\n")
cat("  → Run example_3_full_workflow.R to see the complete pipeline\n\n")
