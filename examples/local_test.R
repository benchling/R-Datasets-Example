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

cat("✓ Data loaded successfully\n")
cat("  Cell line:", unique(df$Cell.Name)[1], "\n")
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

cat("Calculating 24h IC50...\n")
result_24h <- calculate_ic50(
  df,
  concentration_col = "Concentration",
  mortality_col = "Mortality.24h"
)

cat("✓ 24h IC50 calculation complete!\n\n")

cat("Calculating 48h IC50...\n")
result_48h <- calculate_ic50(
  df,
  concentration_col = "Concentration",
  mortality_col = "Mortality.48h"
)

cat("✓ 48h IC50 calculation complete!\n\n")

cat("RESULTS:\n")
cat("24h Results:\n")
cat("  IC50 Value:", result_24h$ic50, "µg/ml\n")
cat("  Slope:", result_24h$slope, "\n")
cat("  Standard Error:", result_24h$std_error, "\n")
cat("  t-value:", result_24h$t_value, "\n")
cat("  p-value:", result_24h$p_value, "\n")
if (result_24h$p_value < 0.05) {
  cat("  ✓ Statistically significant (p < 0.05)\n\n")
} else {
  cat("  ⚠ May not be statistically significant (p >= 0.05)\n\n")
}

cat("48h Results:\n")
cat("  IC50 Value:", result_48h$ic50, "µg/ml\n")
cat("  Slope:", result_48h$slope, "\n")
cat("  Standard Error:", result_48h$std_error, "\n")
cat("  t-value:", result_48h$t_value, "\n")
cat("  p-value:", result_48h$p_value, "\n")
if (result_48h$p_value < 0.05) {
  cat("  ✓ Statistically significant (p < 0.05)\n\n")
} else {
  cat("  ⚠ May not be statistically significant (p >= 0.05)\n\n")
}

# Understanding the results:
# - IC50: The concentration that kills 50% of cells
# - Slope: How steep the dose-response curve is (more negative = steeper)
# - p-value: Statistical significance (< 0.05 means significant)
# - Note: 48h IC50 is typically lower (more potent) as cells have more time to respond

################################################################################
# STEP 3: Create Interactive Visualizations
################################################################################

cat("STEP 3: Creating interactive plots...\n")

# The create_ic50_plot() function generates a publication-quality plot:
# - Scatter points show your actual data
# - Smooth curve shows the fitted model
# - Log scale on x-axis (standard for pharmacology)
# - Interactive hover tooltips for data exploration

# Determine if we're in examples/ or project root
if (basename(getwd()) == "examples") {
  output_file_24h <- "local_test_output_24h.html"
  output_file_48h <- "local_test_output_48h.html"
} else {
  output_file_24h <- file.path("examples", "local_test_output_24h.html")
  output_file_48h <- file.path("examples", "local_test_output_48h.html")
}

# Create and save 24h plot
cat("  Creating 24h plot...\n")
plot_24h <- create_ic50_plot(
  df,
  concentration_col = "Concentration",
  mortality_col = "Mortality.24h",
  ic50_value = result_24h$ic50,
  slope = result_24h$slope,
  title = paste0("IC50 Dose-Response Curve - 24h (", unique(df$Cell.Name)[1], ")")
)
saveWidget(plot_24h, output_file_24h, selfcontained = TRUE)
cat("  ✓ 24h plot saved to:", output_file_24h, "\n")

# Create and save 48h plot
cat("  Creating 48h plot...\n")
plot_48h <- create_ic50_plot(
  df,
  concentration_col = "Concentration",
  mortality_col = "Mortality.48h",
  ic50_value = result_48h$ic50,
  slope = result_48h$slope,
  title = paste0("IC50 Dose-Response Curve - 48h (", unique(df$Cell.Name)[1], ")")
)
saveWidget(plot_48h, output_file_48h, selfcontained = TRUE)
cat("  ✓ 48h plot saved to:", output_file_48h, "\n\n")

################################################################################
# STEP 4: Create Results Summary
################################################################################

cat("STEP 4: Creating results summary...\n")

# Create a dataframe with the key results from both timepoints
# This format is useful for reporting or further analysis
cell_name <- unique(df$Cell.Name)[1]
summary_df <- data.frame(
  Cell.Name = rep(cell_name, 10),
  Timepoint = c("24h", "24h", "24h", "24h", "24h", "48h", "48h", "48h", "48h", "48h"),
  Parameter = rep(c("IC50", "Slope", "Std Error", "t-value", "p-value"), 2),
  Value = c(result_24h$ic50, result_24h$slope, result_24h$std_error, result_24h$t_value, result_24h$p_value,
            result_48h$ic50, result_48h$slope, result_48h$std_error, result_48h$t_value, result_48h$p_value),
  Unit = rep(c("µg/ml", "(unitless)", "µg/ml", "(unitless)", "(unitless)"), 2)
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
cat("You've successfully calculated IC50 from dose-response data for both timepoints.\n\n")
cat("What you learned:\n")
cat("  ✓ How to load and prepare concentration-response data\n")
cat("  ✓ How to calculate IC50 using the LL.4 model\n")
cat("  ✓ How to interpret IC50 statistics\n")
cat("  ✓ How to create interactive visualizations\n")
cat("  ✓ How to compare IC50 values across different timepoints\n\n")
cat("Files created:\n")
cat("  - ", output_file_24h, " (24h plot - open in browser)\n", sep = "")
cat("  - ", output_file_48h, " (48h plot - open in browser)\n", sep = "")
cat("  - ", summary_file, " (results table for both timepoints)\n\n", sep = "")
cat("NEXT STEPS:\n")
cat("  → Open the HTML files in your web browser to see the interactive plots\n")
cat("  → Compare the 24h vs 48h IC50 values - typically 48h shows lower IC50 (more potent)\n")
cat("  → For full Benchling integration, see the main scripts in the parent directory\n\n")
