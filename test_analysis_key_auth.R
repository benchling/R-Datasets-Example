##########################################################################################
# Test: Can we authenticate using ONLY the analysis key?
#
# This script was used to discover that the JWT token embedded in analysis keys
# can be used directly as a bearer token, eliminating the need for separate
# Benchling App credentials (client_id/client_secret).
#
# Result: ✅ SUCCESS! JWT-only authentication works.
# This discovery led to simplifying the entire repository.
#
# Usage: source("test_analysis_key_auth.R")
# (Will prompt for analysis key)
##########################################################################################

library(httr)
library(jsonlite)
library(base64enc)

cat("\n")
cat("=====================================\n")
cat("Analysis Key Authentication Test\n")
cat("=====================================\n\n")

# Prompt for analysis key
cat("Enter your analysis key (format: ana_XXXXX:eyJhbGc...):\n")
analysis_key <- readline(prompt = "Analysis Key: ")

if (nchar(analysis_key) == 0) {
  stop("Analysis key is required")
}

# Parse the JWT to extract subdomain and analysis_id
cat("\nStep 1: Parsing JWT from analysis key...\n")
key_parts <- strsplit(analysis_key, ":")[[1]]
analysis_id <- key_parts[1]
jwt_token <- key_parts[2]

# Decode JWT payload (second part of JWT: header.payload.signature)
jwt_parts <- strsplit(jwt_token, "\\.")[[1]]
payload_json <- rawToChar(base64decode(jwt_parts[2]))
payload <- fromJSON(payload_json)

cat("  ✓ Analysis ID:", analysis_id, "\n")
cat("  ✓ JWT contains:", paste(names(payload), collapse=", "), "\n\n")

# Print full JWT payload for debugging
cat("Full JWT payload:\n")
print(payload)
cat("\n")

# Try to extract subdomain from various possible fields
subdomain <- NULL
if (!is.null(payload$tenant)) {
  subdomain <- payload$tenant
} else if (!is.null(payload$aud)) {
  # aud might be like "subdomain.benchling.com" or "https://subdomain.benchling.com"
  aud_match <- regmatches(payload$aud, regexec("^(?:https?://)?([^.]+)\\.benchling\\.com", payload$aud, perl=TRUE))
  if (length(aud_match[[1]]) > 1) {
    subdomain <- aud_match[[1]][2]
  }
} else if (!is.null(payload$iss)) {
  # iss might contain subdomain
  iss_match <- regmatches(payload$iss, regexec("^(?:https?://)?([^.]+)\\.benchling\\.com", payload$iss, perl=TRUE))
  if (length(iss_match[[1]]) > 1) {
    subdomain <- iss_match[[1]][2]
  }
}

if (is.null(subdomain) || nchar(subdomain) == 0) {
  cat("❌ ERROR: Cannot extract tenant subdomain from JWT\n")
  cat("Please provide your tenant subdomain manually:\n")
  subdomain <- readline(prompt = "Tenant subdomain (e.g., 'acme-corp'): ")
  if (nchar(subdomain) == 0) {
    stop("Tenant subdomain is required")
  }
}

cat("  ✓ Using subdomain:", subdomain, "\n\n")

# Test 1: Try using the analysis key directly as bearer token
cat("Step 2: Testing analysis key as bearer token...\n")
base_url <- paste0("https://", subdomain, ".benchling.com")
analysis_url <- paste0(base_url, "/api/v2-beta/analyses/", analysis_id)

response1 <- GET(
  analysis_url,
  add_headers(
    Authorization = paste("Bearer", analysis_key)
  )
)

cat("  Response status:", status_code(response1), "\n")
test1_success <- FALSE
if (status_code(response1) == 200) {
  cat("  ✅ SUCCESS! Analysis key works as bearer token\n")
  cat("  No need for separate client_id/client_secret!\n\n")

  # Show what we can fetch
  analysis_data <- content(response1)
  cat("  Retrieved analysis:\n")
  cat("    Name:", analysis_data$name, "\n")
  if (!is.null(analysis_data$dataFrames) && length(analysis_data$dataFrames) > 0) {
    cat("    Input dataframes:", length(analysis_data$dataFrames), "\n")
  }
  cat("\n")
  test1_success <- TRUE
} else {
  cat("  ❌ FAILED - Status:", status_code(response1), "\n")
  error_content <- content(response1, as = "text", encoding = "UTF-8")
  cat("  Error:", error_content, "\n\n")
}

# Test 2: Try using just the JWT part as bearer token (only if test 1 failed)
test2_success <- FALSE
if (!test1_success) {
  cat("Step 3: Testing JWT part only as bearer token...\n")
  response2 <- GET(
    analysis_url,
    add_headers(
      Authorization = paste("Bearer", jwt_token)
    )
  )

  cat("  Response status:", status_code(response2), "\n")
  if (status_code(response2) == 200) {
    cat("  ✅ SUCCESS! JWT alone works as bearer token\n")
    cat("  No need for separate client_id/client_secret!\n\n")
    test2_success <- TRUE
  } else {
    cat("  ❌ FAILED - Status:", status_code(response2), "\n\n")
  }
} else {
  cat("Step 3: Skipping JWT-only test (full key already works)\n\n")
}

# Conclusion
cat("=====================================\n")
if (test1_success || test2_success) {
  cat("RESULT: Analysis key CAN be used for authentication! ✅\n")
  cat("=====================================\n\n")
  cat("This means:\n")
  cat("  ✅ No need for separate client_id/client_secret in .Renviron\n")
  cat("  ✅ Analysis key alone is sufficient\n")
  cat("  ✅ Workflow could be simplified to only prompt for analysis key\n\n")
  if (test1_success) {
    cat("Use the full analysis key (ana_XXX:JWT) as the bearer token.\n\n")
  } else {
    cat("Use just the JWT part (after the colon) as the bearer token.\n\n")
  }
} else {
  cat("RESULT: Analysis key cannot be used for authentication ❌\n")
  cat("=====================================\n\n")
  cat("You still need to:\n")
  cat("  1. Create a Benchling App to get client_id/client_secret\n")
  cat("  2. Use those credentials to generate an OAuth2 bearer token\n")
  cat("  3. Use the analysis key only to extract subdomain/analysis_id\n\n")
  cat("The current workflow (using .Renviron with client credentials) is correct.\n\n")
}

cat("Press Enter to exit...")
readline()
