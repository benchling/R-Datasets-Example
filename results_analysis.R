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
library(drc)
library(plotly)
library(htmlwidgets)
library(rstudioapi)
library(pracma)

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
# Calculate IC50
# In this example, we use the drc library and a 4 parameter log-logistics model
# to calculate a slope and IC50 value
################################################################################

cat("Calculating IC50...\n")

tryCatch({
  model <-
    drm(
      Cell.Mortality.Mortality.24h ~ Cell.Mortality.Concentration,
      data = df,
      fct = LL.4(
        fixed = c(NA, 0, 100, NA),
        names = c("Slope", "LS Inferior", "LS Superior", "IC50")
      )
    )
  summary_result <- summary(model)

  cat("✓ IC50 calculation complete\n")
  cat("  IC50 Value:", round(summary_result$coefficients[2], 2), "\n")
  cat("  Slope:", round(summary_result$coefficients[1], 2), "\n\n")
}, error = function(e) {
  stop(paste(
    "IC50 calculation failed:",
    e$message,
    "\nPlease check your data format and values",
    sep = "\n"
  ))
})

# Create an IC50 list composed of value and slope
IC50_result <- list(
  value = round(summary_result$coefficients[2], 2),
  slope = round(summary_result$coefficients[1], 2)
)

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
IC50         <- c(round(summary_result$coefficients[2], 2))
std          <- c(round(summary_result$coefficients[4], 2))
t_Value      <- c(round(summary_result$coefficients[6], 2))
p_Value      <- summary_result$coefficients[8]

# Transform p-Value to scientific notation
formatC(p_Value, format = "e", digits = 4)
p_Value <- signif(p_Value, digits = 3)

# create CSV dataframe
csv_df <-
  data.frame(cell, hours, fit_function, IC50, std, t_Value, p_Value)

cat("✓ Results dataframe created\n\n")

# 4 parameter Logisitic function for plot curve
logistic4 <- function(x, A, B, C, D) {
  return((A - D) / (1.0 + ((x / C) ** B)) + D)
}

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
# Use plotly to create a html plot to embed in Benchling Analysis
################################################################################

cat("Creating interactive plot...\n")

# Set Image Name and Path (path is set here are the local directory of the R script)
image_name <- "mortality_24h.html"

# Save html file on local path
path       <- dirname(rstudioapi::getSourceEditorContext()$path)
image_file <- paste(path, '/', image_name, sep = "")

# Use plotly to plot the IC50
plot <-
  plot_ly(
    data = df,
    x = df$Cell.Mortality.Concentration,
    y = df$Cell.Mortality.Mortality.24h,
    type = "scatter",
    mode = "markers",
    name = "Observed Data",
    marker = list(size = 10, color = 'rgba(50, 120, 200, 0.8)')
  )

plot <- layout(
  plot,
  xaxis = list(type = "log", title = "Concentration"),
  yaxis = list(title = "Mortality 24h (%)"),
  title = paste("IC50 Dose-Response Curve (IC50 =", IC50_result$value, ")")
)

xs <-
  linspace(min(df$Cell.Mortality.Concentration),
           max(df$Cell.Mortality.Concentration),
           n = 1000)

plot <-
  add_lines(
    plot,
    line = list(shape = "scatter", color = 'rgba(200, 50, 50, 0.8)'),
    x = xs,
    y = logistic4(xs, 100, IC50_result$slope, IC50_result$value, 0),
    name = "Fitted Curve"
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
