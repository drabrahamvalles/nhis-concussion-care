# Refit the model in adults aged 18–64 and standardize to uninsured adults in that group.
source("R/run_adjusted_analysis.R")
run_adjusted_analysis(2023:2025, "sensitivity_age_18_64", age_18_64_only = TRUE)
