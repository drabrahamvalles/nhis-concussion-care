# Exploratory NHIS 2023-2025 sensitivity for race and Hispanic origin.
# Run from the project root with R/run_adjusted_analysis.R available.
source("R/run_adjusted_analysis.R")

run_race_sensitivity <- function() {
  prepared <- prepare_nhis_design(
    2023:2025, include_outcome = TRUE, additional_columns = "HISPALLP_A"
  )
  primary <- prepared$domain_design
  stopifnot("hispanic" %in% prepared$covariates)

  # Public-use NHIS race and Hispanic-origin recode. Preserve all seven
  # categories. Codes outside 01-07 do not enter the sensitivity model.
  race_labels <- c(
    "Hispanic",
    "Non-Hispanic White only",
    "Non-Hispanic Black/African American only",
    "Non-Hispanic Asian only",
    "Non-Hispanic American Indian or Alaska Native only",
    "Non-Hispanic American Indian or Alaska Native and another race",
    "Other single and multiple races"
  )
  primary$variables$race_ethnicity <- factor(
    primary$variables$HISPALLP_A, levels = 1:7, labels = race_labels
  )
  race_known <- !is.na(primary$variables$race_ethnicity)
  design <- subset(primary, race_known)
  domain <- design$variables
  stopifnot(nrow(domain) > 0L)

  # Save unweighted cell counts for review of support and sparse cells.
  support <- with(domain, as.data.frame(
    table(race_ethnicity, insurance, no_evaluation),
    responseName = "n"
  ))
  stopifnot(sum(support$n) == nrow(domain))
  dir.create("results", showWarnings = FALSE)
  write.csv(support, "results/race_sensitivity_support.csv", row.names = FALSE)

  baseline <- fit_adjusted_design(design, prepared$covariates, "race_common_sample_baseline")
  # The combined category replaces the binary Hispanic origin term.
  full_covariates <- c(setdiff(prepared$covariates, "hispanic"), "race_ethnicity")
  observed_levels <- droplevels(domain$race_ethnicity)
  if (nlevels(observed_levels) < 2L) {
    stop("Fewer than two race/ethnicity categories are present. See the support table.")
  }
  design$variables$race_ethnicity <- observed_levels
  sensitivity <- fit_adjusted_design(design, full_covariates, "race_category_adjusted")
  stopifnot(baseline$analytic_records == sensitivity$analytic_records,
            baseline$n_uninsured == sensitivity$n_uninsured,
            baseline$n_insured == sensitivity$n_insured)

  summary <- rbind(
    cbind(model = "Baseline (Hispanic origin)", baseline),
    cbind(model = "Race and Hispanic origin", sensitivity)
  )
  summary$excluded_for_missing_race <- sum(!race_known)
  write.csv(summary, "results/race_sensitivity_summary.csv", row.names = FALSE)
  print(summary[c("model", "status", "analytic_records", "n_uninsured", "n_insured",
                  "difference_pp", "ci_lower_pp", "ci_upper_pp", "failed_fits",
                  "excluded_for_missing_race")], row.names = FALSE)
  message("Finished. See results/race_sensitivity_summary.csv")
  invisible(summary)
}

run_race_sensitivity()
