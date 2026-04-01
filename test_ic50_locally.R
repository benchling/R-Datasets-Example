##########################################################################################
# Local Testing Script for IC50 Calculation
# This script tests the core IC50 calculation and plotting logic without Benchling API
##########################################################################################

library(htmlwidgets)

# Source utility functions
source("utils.R")

# Load the sample data
df <- read.csv("Mortality IC50.csv")

# Rename columns to match what results_analysis.R expects
# The sample CSV uses different column names
names(df) <- c("Cell.Mortality.Concentration",
               "Cell.Mortality.Mortality.24h",
               "Cell.Mortality.Mortality.48h")

# Add a mock cell line name since the sample CSV doesn't have one
df$Cell.Line.Name <- "Sample Cell Line"

print("Data loaded:")
print(head(df))

################################################################################
# Calculate IC50 using utility function
################################################################################

result <- calculate_ic50(
  df,
  concentration_col = "Cell.Mortality.Concentration",
  mortality_col = "Cell.Mortality.Mortality.24h"
)

print("\nIC50 Results:")
print(paste("IC50 Value:", result$ic50))
print(paste("Slope:", result$slope))
print(paste("Std Error:", result$std_error))
print(paste("t-value:", result$t_value))
print(paste("p-value:", result$p_value))

################################################################################
# Create results dataframe
################################################################################

cell         <- c(df$Cell.Line.Name[1])
hours        <- c(24)
fit_function <- c('LL.4')
IC50         <- c(result$ic50)
std          <- c(result$std_error)
t_Value      <- c(result$t_value)
p_Value      <- result$p_value

# Create CSV dataframe
csv_df <- data.frame(cell, hours, fit_function, IC50, std, t_Value, p_Value)

print("\nResults Dataframe:")
print(csv_df)

# Save CSV locally
write.csv(csv_df, "test_mortality_results.csv", row.names = FALSE)
print("\nResults saved to: test_mortality_results.csv")

################################################################################
# Create plot using utility function
################################################################################

plot <- create_ic50_plot(
  df,
  concentration_col = "Cell.Mortality.Concentration",
  mortality_col = "Cell.Mortality.Mortality.24h",
  ic50_value = result$ic50,
  slope = result$slope,
  title = "IC50 Dose-Response Curve (Local Test)"
)

# Save html file
saveWidget(
  widget = plot,
  file = "test_mortality_24h.html",
  selfcontained = TRUE
)

print("\nPlot saved to: test_mortality_24h.html")
print("\nTesting complete! Open test_mortality_24h.html in a browser to view the plot.")
