##########################################################################################
# Local IC50 Calculation (No Benchling Required)
#
# LEARNING OBJECTIVES:
# 1. Understand IC50 calculation using dose-response curves
# 2. Use utility functions for reproducible analysis
# 3. Create interactive plots with plotly
# 4. Work with concentration-response data
#
# NO PREREQUISITES: This example works with local data only - no Benchling account needed!
##########################################################################################

library(htmlwidgets)

# Source utility functions from parent directory
# Handle both running from examples/ and from project root
if (file.exists("../utils.R")) {
  source("../utils.R")
} else if (file.exists("utils.R")) {
  source("utils.R")
} else {
  stop("Cannot find utils.R - please run from project root or examples/ directory")
}

cat("\n")
cat("=====================================\n")
cat("Local IC50 Calculation\n")
cat("=====================================\n\n")

################################################################################
# STEP 1: Load Sample Data
################################################################################

cat("STEP 1: Loading sample data from CSV...\n")

# Load the sample IC50 data
# Handle both running from examples/ and from project root
if (file.exists("sample_ic50_data.csv")) {
  df <- read.csv("sample_ic50_data.csv")
} else if (file.exists("examples/sample_ic50_data.csv")) {
  df <- read.csv("examples/sample_ic50_data.csv")
} else {
  stop("Cannot find 'sample_ic50_data.csv' - please run from project root or examples/ directory")
}

# The CSV has simple column names, so we'll rename them to a standard format
# This is a common data preparation step
names(df) <- c("Concentration", "Mortality_24h", "Mortality_48h")

cat("✓ Data loaded successfully\n")
cat("  Observations:", nrow(df), "\n")
cat("  Concentration range:", min(df$Concentration), "-", max(df$Concentration), "µg/ml\n")
cat("  Columns:", paste(names(df), collapse = ", "), "\n\n")

# Display first few rows to understand the data structure
cat("First few rows of data:\n")
print(head(df))
cat("\n")

################################################################################
# STEP 2: Calculate IC50 Using Utility Function
################################################################################

cat("STEP 2: Calculating IC50...\n")
cat("  Model: 4-parameter log-logistic (LL.4)\n")
cat("  Fixed parameters: Lower=0, Upper=100\n")
cat("  Estimating: IC50 and Slope\n\n")

# The calculate_ic50() function does all the heavy lifting:
# - Fits a dose-response curve to the data
# - Estimates IC50 (concentration at 50% mortality)
# - Calculates slope (steepness of the curve)
# - Provides statistical measures (p-value, std error, etc.)

result <- calculate_ic50(
  df,
  concentration_col = "Concentration",
  mortality_col = "Mortality_24h"
)

cat("✓ IC50 calculation complete!\n\n")

cat("RESULTS:\n")
cat("  IC50 Value:", result$ic50, "µg/ml\n")
cat("  Slope:", result$slope, "\n")
cat("  Standard Error:", result$std_error, "\n")
cat("  t-value:", result$t_value, "\n")
cat("  p-value:", result$p_value, "\n\n")

# Understanding the results:
# - IC50: The concentration that kills 50% of cells
# - Slope: How steep the dose-response curve is (more negative = steeper)
# - p-value: Statistical significance (< 0.05 means significant)

if (result$p_value < 0.05) {
  cat("✓ Result is statistically significant (p < 0.05)\n\n")
} else {
  cat("⚠ Result may not be statistically significant (p >= 0.05)\n\n")
}

################################################################################
# STEP 3: Create Interactive Visualization
################################################################################

cat("STEP 3: Creating interactive plot...\n")

# The create_ic50_plot() function generates a publication-quality plot:
# - Scatter points show your actual data
# - Smooth curve shows the fitted model
# - Log scale on x-axis (standard for pharmacology)
# - Interactive hover tooltips for data exploration

plot <- create_ic50_plot(
  df,
  concentration_col = "Concentration",
  mortality_col = "Mortality_24h",
  ic50_value = result$ic50,
  slope = result$slope,
  title = "IC50 Dose-Response Curve (Local Test)"
)

# Save the plot as an HTML file in the examples directory
# Determine if we're in examples/ or project root
if (basename(getwd()) == "examples") {
  output_file <- "local_test_output.html"
} else {
  output_file <- file.path("examples", "local_test_output.html")
}
saveWidget(plot, output_file, selfcontained = TRUE)

cat("✓ Plot saved to:", output_file, "\n\n")

################################################################################
# STEP 4: Create Results Summary
################################################################################

cat("STEP 4: Creating results summary...\n")

# Create a dataframe with the key results
# This format is useful for reporting or further analysis
summary_df <- data.frame(
  Parameter = c("IC50", "Slope", "Std Error", "t-value", "p-value"),
  Value = c(result$ic50, result$slope, result$std_error, result$t_value, result$p_value),
  Unit = c("µg/ml", "(unitless)", "µg/ml", "(unitless)", "(unitless)")
)

print(summary_df)

# Save summary to CSV in the examples directory
if (basename(getwd()) == "examples") {
  summary_file <- "local_test_summary.csv"
} else {
  summary_file <- file.path("examples", "local_test_summary.csv")
}
write.csv(summary_df, summary_file, row.names = FALSE)
cat("\n✓ Summary saved to:", summary_file, "\n")

################################################################################
# Success Message
################################################################################

cat("\n")
cat("=====================================\n")
cat("SUCCESS!\n")
cat("=====================================\n")
cat("You've successfully calculated IC50 from dose-response data.\n\n")
cat("What you learned:\n")
cat("  ✓ How to load and prepare concentration-response data\n")
cat("  ✓ How to calculate IC50 using the LL.4 model\n")
cat("  ✓ How to interpret IC50 statistics\n")
cat("  ✓ How to create interactive visualizations\n\n")
cat("Files created:\n")
cat("  - ", output_file, " (open in browser to view)\n", sep = "")
cat("  - ", summary_file, " (results table)\n\n", sep = "")
cat("NEXT STEPS:\n")
cat("  → Open ", output_file, " in your web browser to see the interactive plot\n", sep = "")
cat("  → For full Benchling integration, see the main scripts in the parent directory\n\n")
