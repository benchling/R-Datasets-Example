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

# Create tmp directory for temporary files
tmp_dir <- "tmp"
if (!dir.exists(tmp_dir)) {
  dir.create(tmp_dir)
}

# Verify required columns exist
required_cols <- c("Cell.Mortality.Concentration", "Cell.Mortality.Mortality.24h", "Cell.Mortality.Mortality.48h")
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

cat("Calculating IC50 for 24h data...\n")

result_24h <- calculate_ic50(
  df,
  concentration_col = "Cell.Mortality.Concentration",
  mortality_col = "Cell.Mortality.Mortality.24h"
)

cat("✓ 24h IC50 calculation complete\n")
cat("  IC50 Value:", result_24h$ic50, "\n")
cat("  Slope:", result_24h$slope, "\n\n")

cat("Calculating IC50 for 48h data...\n")

result_48h <- calculate_ic50(
  df,
  concentration_col = "Cell.Mortality.Concentration",
  mortality_col = "Cell.Mortality.Mortality.48h"
)

cat("✓ 48h IC50 calculation complete\n")
cat("  IC50 Value:", result_48h$ic50, "\n")
cat("  Slope:", result_48h$slope, "\n\n")

################################################################################
# Create Results Dataframe
################################################################################

cat("Preparing results dataframe...\n")

# Extract cell line name (use first value, or default if not present)
cell_line <- if ("Cell.Line.Name" %in% names(df)) {
  df$Cell.Line.Name[1]
} else {
  "Unknown"
}

# Create dataframe with both 24h and 48h results
csv_df <- data.frame(
  cell = c(cell_line, cell_line),
  hours = c(24, 48),
  fit_function = c('LL.4', 'LL.4'),
  IC50 = c(result_24h$ic50, result_48h$ic50),
  std = c(result_24h$std_error, result_48h$std_error),
  t_Value = c(result_24h$t_value, result_48h$t_value),
  p_Value = c(result_24h$p_value, result_48h$p_value)
)

cat("✓ Results dataframe created (24h and 48h)\n\n")

##########################################################################################
# Calculate result dataframe and send to Benchling S3 Bucket
##########################################################################################

cat("Uploading results dataframe to Benchling...\n")

# Save CSV to tmp directory
csv_name <- "mortality.csv"
csv_file <- file.path(tmp_dir, csv_name)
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
# Create interactive plots using utility function
################################################################################

cat("Creating interactive plots...\n")

# Set Image Names and Paths (save to tmp directory)
image_name_24h <- "mortality_24h.html"
image_name_48h <- "mortality_48h.html"
image_file_24h <- file.path(tmp_dir, image_name_24h)
image_file_48h <- file.path(tmp_dir, image_name_48h)

# Create 24h plot
plot_24h <- create_ic50_plot(
  df,
  concentration_col = "Cell.Mortality.Concentration",
  mortality_col = "Cell.Mortality.Mortality.24h",
  ic50_value = result_24h$ic50,
  slope = result_24h$slope,
  title = "IC50 Dose-Response Curve - 24h"
)

# Save 24h plot
saveWidget(
  widget = plot_24h,
  file = image_file_24h,
  selfcontained = TRUE
)

cat("✓ 24h plot created and saved locally\n")

# Create 48h plot
plot_48h <- create_ic50_plot(
  df,
  concentration_col = "Cell.Mortality.Concentration",
  mortality_col = "Cell.Mortality.Mortality.48h",
  ic50_value = result_48h$ic50,
  slope = result_48h$slope,
  title = "IC50 Dose-Response Curve - 48h"
)

# Save 48h plot
saveWidget(
  widget = plot_48h,
  file = image_file_48h,
  selfcontained = TRUE
)

cat("✓ 48h plot created and saved locally\n\n")

################################################################################
# Upload Plots to Benchling
################################################################################

cat("Uploading plots to Benchling...\n")

# Upload 24h plot
cat("  Uploading 24h plot...\n")

### Create a binary file
my_data_24h <- readBin(image_file_24h, "raw", 10e6)

############### Use the POST File endpoint to create a new File ###############

# Construct url
api_path <- "/api/v2-beta/files"
url      <- paste("https://", subdomain, ".benchling.com", api_path, sep = "")

# Provide name of file as a payload in a list
file_payload_24h <- list(name = image_name_24h, filename = image_name_24h, folderId = folder_id)

# Convert payload to Json format and use POST endpoint to create File
file_request_24h <-
  httr::POST(
    url = url,
    body = toJSON(file_payload_24h, pretty = TRUE, auto_unbox = TRUE),
    httr::accept('application/json'),
    httr::content_type('application/json'),
    httr::add_headers('Authorization' = paste("Bearer", access_token))
  )

# Check for errors
if (file_request_24h$status_code != 200) {
  stop(paste(
    "Failed to create 24h file! Status code:", file_request_24h$status_code,
    sep = ""
  ))
}

# Use the jsonLite library to read the Json body
file_body_24h <- jsonlite::fromJSON(rawToChar(file_request_24h$content))

# Retrieve the file id
file_id_24h <- file_body_24h$id

# Retrieve S3 PUT url from previous call
s3_put_url_24h <- file_request_24h$headers$`content-location`

####### Use the PUT file endpoint to upload file in a Benchling S3 Bucket ######

# Put file in S3 bucket and add [;x-amz-server-side-encryption': 'AES256'] to the request headers
s3_file_request_24h <-
  httr::PUT(
    url = s3_put_url_24h,
    body = my_data_24h,
    httr::add_headers('x-amz-server-side-encryption' = 'AES256')
  )

# Check if upload succeeded
if (s3_file_request_24h$status_code != 200) {
  stop(paste(
    "Failed to upload 24h plot to S3! Status code:", s3_file_request_24h$status_code,
    sep = ""
  ))
}

# Change file status to SUCCEEDED after uploading to S3
api_path <- "/api/v2-beta/files/"
url_24h <- paste("https://", subdomain, ".benchling.com", api_path, file_id_24h, sep = "")

# Set Payload list as SUCCEEDED
file_payload_24h <- list(uploadStatus = 'SUCCEEDED')

# Convert payload to Json format and use Patch endpoint to mark file upload as completed
file_request_24h <-
  httr::PATCH(
    url = url_24h,
    body = toJSON(file_payload_24h, pretty = TRUE, auto_unbox = TRUE),
    httr::accept('application/json'),
    httr::content_type('application/json'),
    httr::add_headers('Authorization' = paste("Bearer", access_token))
  )

cat("  ✓ 24h plot uploaded (ID:", file_id_24h, ")\n")

# Upload 48h plot
cat("  Uploading 48h plot...\n")

### Create a binary file
my_data_48h <- readBin(image_file_48h, "raw", 10e6)

# Provide name of file as a payload in a list
file_payload_48h <- list(name = image_name_48h, filename = image_name_48h, folderId = folder_id)

# Convert payload to Json format and use POST endpoint to create File
file_request_48h <-
  httr::POST(
    url = url,
    body = toJSON(file_payload_48h, pretty = TRUE, auto_unbox = TRUE),
    httr::accept('application/json'),
    httr::content_type('application/json'),
    httr::add_headers('Authorization' = paste("Bearer", access_token))
  )

# Check for errors
if (file_request_48h$status_code != 200) {
  stop(paste(
    "Failed to create 48h file! Status code:", file_request_48h$status_code,
    sep = ""
  ))
}

# Use the jsonLite library to read the Json body
file_body_48h <- jsonlite::fromJSON(rawToChar(file_request_48h$content))

# Retrieve the file id
file_id_48h <- file_body_48h$id

# Retrieve S3 PUT url from previous call
s3_put_url_48h <- file_request_48h$headers$`content-location`

####### Use the PUT file endpoint to upload file in a Benchling S3 Bucket ######

# Put file in S3 bucket
s3_file_request_48h <-
  httr::PUT(
    url = s3_put_url_48h,
    body = my_data_48h,
    httr::add_headers('x-amz-server-side-encryption' = 'AES256')
  )

# Check if upload succeeded
if (s3_file_request_48h$status_code != 200) {
  stop(paste(
    "Failed to upload 48h plot to S3! Status code:", s3_file_request_48h$status_code,
    sep = ""
  ))
}

# Change file status to SUCCEEDED after uploading to S3
url_48h <- paste("https://", subdomain, ".benchling.com", api_path, file_id_48h, sep = "")

# Set Payload list as SUCCEEDED
file_payload_48h <- list(uploadStatus = 'SUCCEEDED')

# Convert payload to Json format and use Patch endpoint to mark file upload as completed
file_request_48h <-
  httr::PATCH(
    url = url_48h,
    body = toJSON(file_payload_48h, pretty = TRUE, auto_unbox = TRUE),
    httr::accept('application/json'),
    httr::content_type('application/json'),
    httr::add_headers('Authorization' = paste("Bearer", access_token))
  )

cat("  ✓ 48h plot uploaded (ID:", file_id_48h, ")\n\n")

################################################################################
# Use the PATCH analyses endpoint to attach outputs to analysis
################################################################################

cat("Attaching outputs to analysis...\n")

# Construct url
api_path <- "/api/v2-beta/analyses/"
url      <- paste("https://", subdomain, ".benchling.com", api_path, analysis_id, sep = "")

# Create nested list containing output files and output dataframes
analysis_body <-
  list(fileIds = list(file_id_24h, file_id_48h),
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
# Clean up temporary files
################################################################################

cat("Cleaning up temporary files...\n")

# Delete temporary files
if (file.exists(csv_file)) file.remove(csv_file)
if (file.exists(image_file_24h)) file.remove(image_file_24h)
if (file.exists(image_file_48h)) file.remove(image_file_48h)

# Remove tmp directory if empty
if (length(list.files(tmp_dir)) == 0) {
  unlink(tmp_dir, recursive = TRUE)
}

cat("✓ Temporary files cleaned up\n\n")

################################################################################
# Success Summary
################################################################################

cat("==========================================\n")
cat("SUCCESS! Analysis complete\n")
cat("==========================================\n")
cat("Results:\n")
cat("  24h IC50:", result_24h$ic50, "  Slope:", result_24h$slope, "  p-value:", result_24h$p_value, "\n")
cat("  48h IC50:", result_48h$ic50, "  Slope:", result_48h$slope, "  p-value:", result_48h$p_value, "\n\n")
cat("Uploaded to Benchling:\n")
cat("  ✓ Results CSV (", result_dataframe_id, ")\n", sep = "")
cat("  ✓ 24h plot (", file_id_24h, ")\n", sep = "")
cat("  ✓ 48h plot (", file_id_48h, ")\n", sep = "")
cat("\nView your analysis at:\n")
cat("  https://", subdomain, ".benchling.com/analyses/", analysis_id, "\n", sep = "")
