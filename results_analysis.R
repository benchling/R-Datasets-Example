##########################################################################################
# OBJECTIVE: Send an HTML file of an IC50 Calculation plot and a dataframe
#            of IC50 statistical results to a Benchling analysis
#
# Prerequisites:
# - Run get_dataframe.R first in the same R session
# - Required variables: df, subdomain, analysis_id, access_token, folder_id
##########################################################################################

library(httr)
library(jsonlite)
library(htmlwidgets)
library(rstudioapi)

# Source utility functions
source("utils.R")

################################################################################
# Verify Prerequisites
################################################################################

required_vars <- c("df", "subdomain", "analysis_id", "access_token", "folder_id")
missing_vars <- required_vars[!sapply(required_vars, exists)]

if (length(missing_vars) > 0) {
  stop(paste(
    "Missing required variables:", paste(missing_vars, collapse = ", "),
    "\nPlease run get_dataframe.R first in the same R session",
    sep = "\n"
  ))
}

cat("✓ All required variables present\n")
cat("  Dataset:", nrow(df), "rows x", ncol(df), "columns\n\n")

# Verify required columns exist
required_cols <- c("Cell.Mortality.Concentration", "Cell.Mortality.Mortality.24h")
missing_cols <- required_cols[!required_cols %in% names(df)]

if (length(missing_cols) > 0) {
  stop(paste(
    "Dataset missing required columns:", paste(missing_cols, collapse = ", "),
    "\nAvailable columns:", paste(names(df), collapse = ", "),
    sep = "\n"
  ))
}

################################################################################
# Calculate IC50 using utility function
################################################################################

cat("Calculating IC50...\n")

result <- calculate_ic50(
  df,
  concentration_col = "Cell.Mortality.Concentration",
  mortality_col = "Cell.Mortality.Mortality.24h"
)

cat("✓ IC50 calculation complete\n")
cat("  IC50 Value:", result$ic50, "\n")
cat("  Slope:", result$slope, "\n\n")

################################################################################
# Create Results Dataframe
################################################################################

cat("Preparing results dataframe...\n")

# Extract cell line name (use first value, or default if not present)
cell <- if ("Cell.Line.Name" %in% names(df)) {
  c(df$Cell.Line.Name[1])
} else {
  "Unknown"
}

hours        <- c(24)
fit_function <- c('LL.4')
IC50         <- c(result$ic50)
std          <- c(result$std_error)
t_Value      <- c(result$t_value)
p_Value      <- result$p_value

# create CSV dataframe
csv_df <-
  data.frame(cell, hours, fit_function, IC50, std, t_Value, p_Value)

cat("✓ Results dataframe created\n\n")

##########################################################################################
# Calculate result dataframe and send to Benchling S3 Bucket
##########################################################################################

cat("Uploading results dataframe to Benchling...\n")

# Save CSV on local path
csv_name <- "mortality.csv"
path     <- dirname(rstudioapi::getSourceEditorContext()$path)
csv_file <- paste(path, '/', csv_name, sep = "")
write.csv(csv_df, csv_file, row.names = FALSE)

############ Use the POST dataframe endpoint to create a new dataframe ############

# Construct url
api_path <- "/api/v2-beta/data-frames"
url      <- paste("https://", subdomain, ".benchling.com", api_path, sep = "")

# Create a binary file
my_data <- readBin(csv_file, "raw", 10e6)

# Create nested lists providing csv file name and specifying dataframe name
dataframe_payload <-
  list(manifest = list(list(fileName = csv_name)), name = 'Mortality_IC50')

# Convert payload to Json format and use POST endpoint to create dataframe
dataframe_request <-
  httr::POST(
    url = url,
    body = toJSON(dataframe_payload, pretty = TRUE, auto_unbox = TRUE),
    httr::accept('application/json'),
    httr::content_type('application/json'),
    httr::add_headers('Authorization' = paste("Bearer", access_token))
  )

# Check for errors
if (dataframe_request$status_code != 200) {
  stop(paste(
    "Failed to create dataframe! Status code:", dataframe_request$status_code,
    sep = ""
  ))
}

# Use the jsonLite library to read the Json body
dataframe_body <-
  jsonlite::fromJSON(rawToChar(dataframe_request$content))

# Retrieve dataframe Id
result_dataframe_id <- dataframe_body$id

# Retrieve S3 PUT url from previous call
s3_put_url <- dataframe_body$manifest$url

####### Use the PUT file endpoint to upload file in a Benchling S3 Bucket ######

# Put file in S3 bucket and add [;x-amz-server-side-encryption': 'AES256'] to
# the request headers, because we use server-side encryption
s3_file_request <-
  httr::PUT(
    url = s3_put_url,
    body = my_data,
    httr::add_headers('x-amz-server-side-encryption' = 'AES256')
  )

# Check if upload succeeded
if (s3_file_request$status_code != 200) {
  stop(paste(
    "Failed to upload dataframe to S3! Status code:", s3_file_request$status_code,
    sep = ""
  ))
}

# Change dataframe status to IN_PROGRESS after uploading to S3
api_path <- "/api/v2-beta/data-frames/"
url      <-
  paste("https://", subdomain, ".benchling.com", api_path, result_dataframe_id, sep = "")

# Set Payload list as IN_PROGRESS
dataframe_payload <- list(uploadStatus = "IN_PROGRESS")

# Convert payload to Json format and use Patch endpoint to mark dataframe upload as in Progress
dataframe_request <-
  httr::PATCH(
    url = url,
    body = toJSON(dataframe_payload, pretty = TRUE, auto_unbox = TRUE),
    httr::accept('application/json'),
    httr::content_type('application/json'),
    httr::add_headers('Authorization' = paste("Bearer", access_token))
  )

cat("✓ Results dataframe uploaded (ID:", result_dataframe_id, ")\n\n")

################################################################################
# Create interactive plot using utility function
################################################################################

cat("Creating interactive plot...\n")

# Set Image Name and Path
image_name <- "mortality_24h.html"
path       <- dirname(rstudioapi::getSourceEditorContext()$path)
image_file <- paste(path, '/', image_name, sep = "")

# Create plot using utility function
plot <- create_ic50_plot(
  df,
  concentration_col = "Cell.Mortality.Concentration",
  mortality_col = "Cell.Mortality.Mortality.24h",
  ic50_value = result$ic50,
  slope = result$slope
)

# Save html file
saveWidget(
  widget = plot,
  file = image_file,
  selfcontained = TRUE
)

cat("✓ Plot created and saved locally\n\n")

################################################################################
# Upload Plot to Benchling
################################################################################

cat("Uploading plot to Benchling...\n")

### Create a binary file
my_data <- readBin(image_file, "raw", 10e6)

############### Use the POST File endpoint to create a new File ###############

# Construct url
api_path <- "/api/v2-beta/files"
url      <- paste("https://", subdomain, ".benchling.com", api_path, sep = "")

# Provide name of file as a payload in a list
file_payload <- list(name = image_name, filename = image_name, folderId = folder_id)

# Convert payload to Json format and use POST endpoint to create File
file_request <-
  httr::POST(
    url = url,
    body = toJSON(file_payload, pretty = TRUE, auto_unbox = TRUE),
    httr::accept('application/json'),
    httr::content_type('application/json'),
    httr::add_headers('Authorization' = paste("Bearer", access_token))
  )

# Check for errors
if (file_request$status_code != 200) {
  stop(paste(
    "Failed to create file! Status code:", file_request$status_code,
    sep = ""
  ))
}

# Use the jsonLite library to read the Json body
file_body <- jsonlite::fromJSON(rawToChar(file_request$content))

# Retrieve the file id
file_id <- file_body$id

# Retrieve S3 PUT url from previous call
s3_put_url <- file_request$headers$`content-location`

####### Use the PUT file endpoint to upload file in a Benchling S3 Bucket ######

# Put file in S3 bucket and add [;x-amz-server-side-encryption': 'AES256'] to the request headers
s3_file_request <-
  httr::PUT(
    url = s3_put_url,
    body = my_data,
    httr::add_headers('x-amz-server-side-encryption' = 'AES256')
  )

# Check if upload succeeded
if (s3_file_request$status_code != 200) {
  stop(paste(
    "Failed to upload plot to S3! Status code:", s3_file_request$status_code,
    sep = ""
  ))
}

# Change file status to SUCCEEDED after uploading to S3
api_path <- "/api/v2-beta/files/"
url <- paste("https://", subdomain, ".benchling.com", api_path, file_id, sep = "")

# Set Payload list as SUCCEEDED
file_payload <- list(uploadStatus = 'SUCCEEDED')

# Convert payload to Json format and use Patch endpoint to mark file upload as completed
file_request <-
  httr::PATCH(
    url = url,
    body = toJSON(file_payload, pretty = TRUE, auto_unbox = TRUE),
    httr::accept('application/json'),
    httr::content_type('application/json'),
    httr::add_headers('Authorization' = paste("Bearer", access_token))
  )

cat("✓ Plot uploaded (ID:", file_id, ")\n\n")

################################################################################
# Use the PATCH analyses endpoint to attach outputs to analysis
################################################################################

cat("Attaching outputs to analysis...\n")

# Construct url
api_path <- "/api/v2-beta/analyses/"
url      <- paste("https://", subdomain, ".benchling.com", api_path, analysis_id, sep = "")

# Create nested list containing output files and output dataframes
analysis_body <-
  list(fileIds = list(file_id),
       dataFrameIds = list(result_dataframe_id))

# Convert payload to Json format and use Patch endpoint to update Analysis
analysis_request <-
  httr::PATCH(
    url = url,
    body = toJSON(analysis_body, pretty = TRUE, auto_unbox = TRUE),
    httr::accept('application/json'),
    httr::content_type('application/json'),
    httr::add_headers('Authorization' = paste("Bearer", access_token))
  )

# Check for errors
if (analysis_request$status_code != 200) {
  stop(paste(
    "Failed to update analysis! Status code:", analysis_request$status_code,
    sep = ""
  ))
}

# Use the jsonLite library to read the Json body
analysis_body <- jsonlite::fromJSON(rawToChar(analysis_request$content))

cat("✓ Outputs attached to analysis\n")
cat("  Analysis status:", analysis_body$status, "\n\n")

################################################################################
# Success Summary
################################################################################

cat("==========================================\n")
cat("SUCCESS! Analysis complete\n")
cat("==========================================\n")
cat("Results:\n")
cat("  IC50 Value:", IC50_result$value, "\n")
cat("  Slope:", IC50_result$slope, "\n")
cat("  p-Value:", p_Value, "\n\n")
cat("Uploaded to Benchling:\n")
cat("  ✓ Results CSV (", result_dataframe_id, ")\n", sep = "")
cat("  ✓ Interactive plot (", file_id, ")\n", sep = "")
cat("\nView your analysis at:\n")
cat("  https://", subdomain, ".benchling.com/analyses/", analysis_id, "\n", sep = "")
