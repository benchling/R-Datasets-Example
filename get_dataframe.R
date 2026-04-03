################################################################################
# OBJECTIVE: Get dataframe from Benchling and save it as an R dataframe ########
################################################################################

library(httr)
library(jsonlite)
library(base64enc)

################################################################################
# AUTHENTICATION CONFIGURATION - Set your method here
################################################################################
USE_OAUTH2 <- FALSE  # Set to FALSE for JWT (default), TRUE for OAuth2

# OAuth2 credentials (only used if USE_OAUTH2 = TRUE)
if (USE_OAUTH2) {
  client_id     <- Sys.getenv("BENCHLING_CLIENT_ID")
  client_secret <- Sys.getenv("BENCHLING_CLIENT_SECRET")
  subdomain_fixed <- Sys.getenv("BENCHLING_TENANT_SUBDOMAIN")

  if (client_id == "" || client_secret == "" || subdomain_fixed == "") {
    stop("OAuth2 enabled but credentials missing! Set BENCHLING_CLIENT_ID, BENCHLING_CLIENT_SECRET, and BENCHLING_TENANT_SUBDOMAIN in .Renviron")
  }
}
################################################################################

################################################################################
# Get Analysis Key
################################################################################

# Check if analysis key is in environment (optional)
analysis_key <- Sys.getenv("BENCHLING_ANALYSIS_KEY")

if (analysis_key == "") {
  cat("\n")
  cat("========================================\n")
  cat("Enter your Benchling Analysis Key\n")
  cat("========================================\n")
  cat("The analysis key format is: ana_XXXXX:eyJhbGc...\n")
  cat("You can find this in your Benchling analysis.\n")
  if (USE_OAUTH2) {
    cat("Note: Using OAuth2 - only analysis ID portion will be used.\n\n")
  } else {
    cat("Note: JWT tokens expire after 10 minutes.\n\n")
  }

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
# Parse Analysis Key and Authenticate
################################################################################

cat("Parsing analysis key...\n")

tryCatch({
  # Split the analysis key: ana_XXXXX:JWT_TOKEN
  key_parts <- strsplit(analysis_key, ":", fixed = TRUE)[[1]]

  if (length(key_parts) != 2) {
    stop("Invalid analysis key format. Expected format: ana_XXXXX:eyJhbGc...")
  }

  analysis_id <- key_parts[1]

  if (USE_OAUTH2) {
    # OAuth2: Extract domain from credentials, generate new token
    # Determine if this is a full domain or just a subdomain
    if (grepl("\\.", subdomain_fixed)) {
      # Contains a dot - it's a full domain, use as-is
      base_domain <- subdomain_fixed
      subdomain <- sub("\\..*", "", subdomain_fixed)  # Extract first part for display
    } else {
      # No dot - it's just a subdomain, append .benchling.com
      subdomain <- subdomain_fixed
      base_domain <- paste0(subdomain_fixed, ".benchling.com")
    }

    cat("✓ Analysis key parsed successfully\n")
    cat("  Analysis ID:", analysis_id, "\n")
    cat("  Domain:", base_domain, "(from credentials)\n\n")

    # Generate OAuth2 bearer token
    cat("Authenticating with Benchling App credentials...\n")
    token_url <- paste0("https://", base_domain, "/api/v2/token")
    token_request <- httr::POST(
      url = token_url,
      body = paste0("client_id=", client_id,
                    "&client_secret=", client_secret,
                    "&grant_type=client_credentials"),
      httr::accept('application/json'),
      httr::content_type('application/x-www-form-urlencoded')
    )

    if (token_request$status_code != 200) {
      stop("OAuth2 authentication failed! Check your client_id and client_secret.")
    }

    request_body <- jsonlite::fromJSON(rawToChar(token_request$content))
    access_token <- request_body$access_token

    cat("✓ OAuth2 authentication successful (app-attributable)\n")
    cat("  Token expires in:", request_body$expires_in, "seconds\n\n")

  } else {
    # JWT: Extract subdomain from JWT, use JWT as bearer token
    jwt_token <- key_parts[2]

    # Decode JWT to extract subdomain
    jwt_parts <- strsplit(jwt_token, ".", fixed = TRUE)[[1]]
    payload_json <- rawToChar(base64decode(jwt_parts[2]))
    payload <- jsonlite::fromJSON(payload_json)

    # Extract domain from aud or iss field
    domain_raw <- payload$aud
    if (is.null(domain_raw) || domain_raw == "") {
      domain_raw <- payload$iss
    }

    # Determine if this is a full domain or just a subdomain
    # Full domain examples: "tenant.benchling.com", "tenant.bnchdev.org"
    # Subdomain example: "tenant"
    if (grepl("\\.", domain_raw)) {
      # Contains a dot - it's a full domain, use as-is
      base_domain <- domain_raw
      subdomain <- sub("\\..*", "", domain_raw)  # Extract first part for display
    } else {
      # No dot - it's just a subdomain, append .benchling.com
      subdomain <- domain_raw
      base_domain <- paste0(domain_raw, ".benchling.com")
    }

    # The JWT token IS our bearer token
    access_token <- jwt_token

    cat("✓ Analysis key parsed successfully\n")
    cat("  Domain:", base_domain, "\n")
    cat("  Analysis ID:", analysis_id, "\n")
    cat("  Authentication: Using JWT from analysis key (user-attributable)\n")
    cat("  Token expires: ~10 minutes from generation\n\n")
  }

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
# The resulting URL should look like: https://<base_domain>/api/v2-beta/analyses/ana_ABCD1234
api_path <- "/api/v2-beta/analyses/"
url      <-
  paste("https://", base_domain, api_path, analysis_id, sep = "")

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
# The resulting URL should look like: https://<base_domain>/api/v2-beta/data-frames/dset_bHbGo1FP79Kl)
api_path <- "/api/v2-beta/data-frames/"
url <- paste("https://", base_domain, api_path, dataframe_id, sep = "")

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
cat("  base_domain   - Benchling domain (e.g., tenant.benchling.com or tenant.bnchdev.org)\n")
cat("  subdomain     - Tenant subdomain (first part of domain)\n")
cat("  analysis_id   - Analysis ID\n")
if (USE_OAUTH2) {
  cat("  access_token  - OAuth2 bearer token (15 min expiration)\n")
} else {
  cat("  access_token  - JWT bearer token (10 min expiration)\n")
}
cat("  folder_id     - Folder ID for uploads\n")
cat("\nNext step: Run results_analysis.R\n")
