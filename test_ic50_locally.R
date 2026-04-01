##########################################################################################
# Local Testing Script for IC50 Calculation
# This script tests the core IC50 calculation and plotting logic without Benchling API
##########################################################################################

library(drc)
library(plotly)
library(htmlwidgets)
library(pracma)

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
# Calculate IC50 (same as results_analysis.R)
################################################################################

model <- drm(
  Cell.Mortality.Mortality.24h ~ Cell.Mortality.Concentration,
  data = df,
  fct = LL.4(
    fixed = c(NA, 0, 100, NA),
    names = c("Slope", "LS Inferior", "LS Superior", "IC50")
  )
)

summary_result <- summary(model)
print("\nIC50 Model Summary:")
print(summary_result)

# Create an IC50 list composed of value and slope
IC50_result <- list(
  value = round(summary_result$coefficients[2], 2),
  slope = round(summary_result$coefficients[1], 2)
)

print("\nIC50 Results:")
print(paste("IC50 Value:", IC50_result$value))
print(paste("Slope:", IC50_result$slope))

################################################################################
# Create results dataframe (same as results_analysis.R)
################################################################################

cell         <- c(df$Cell.Line.Name[1])
hours        <- c(24)
fit_function <- c('LL.4')
IC50         <- c(round(summary_result$coefficients[2], 2))
std          <- c(round(summary_result$coefficients[4], 2))
t_Value      <- c(round(summary_result$coefficients[6], 2))
p_Value      <- summary_result$coefficients[8]

# Transform p-Value to scientific notation
formatC(p_Value, format = "e", digits = 4)
p_Value <- signif(p_Value, digits = 3)

# Create CSV dataframe
csv_df <- data.frame(cell, hours, fit_function, IC50, std, t_Value, p_Value)

print("\nResults Dataframe:")
print(csv_df)

# Save CSV locally
write.csv(csv_df, "test_mortality_results.csv", row.names = FALSE)
print("\nResults saved to: test_mortality_results.csv")

################################################################################
# Create plot (same as results_analysis.R)
################################################################################

# 4 parameter Logistic function plot curve
logistic4 <- function(x, A, B, C, D) {
  return((A - D) / (1.0 + ((x / C) ** B)) + D)
}

# Use plotly to plot the IC50
plot <- plot_ly(
  data = df,
  x = df$Cell.Mortality.Concentration,
  y = df$Cell.Mortality.Mortality.24h,
  type = "scatter",
  mode = "markers",
  name = "Observed Data"
)

plot <- layout(
  plot,
  xaxis = list(type = "log", title = "Concentration"),
  yaxis = list(title = "Mortality 24h (%)"),
  title = "IC50 Dose-Response Curve"
)

xs <- linspace(
  min(df$Cell.Mortality.Concentration),
  max(df$Cell.Mortality.Concentration),
  n = 1000
)

plot <- add_lines(
  plot,
  line = list(shape = "scatter"),
  x = xs,
  y = logistic4(xs, 100, IC50_result$slope, IC50_result$value, 0),
  name = "Fitted Curve"
)

# Save html file
saveWidget(
  widget = plot,
  file = "test_mortality_24h.html",
  selfcontained = TRUE
)

print("\nPlot saved to: test_mortality_24h.html")
print("\nTesting complete! Open test_mortality_24h.html in a browser to view the plot.")
