# Run the remaining protocol sensitivities and tabulate the primary sample.
source("R/run_adjusted_analysis.R")

pooled <- prepare_nhis_design(
  2023:2025, include_outcome = TRUE,
  additional_columns = c(
    "TBISPORT_A", "RATCAT_A", "IMPINCFLG_A", "EMPWRKLSW1_A",
    "HINOTYR_A", "HILAST_A"
  )
)
design <- pooled$domain_design
sample <- design$variables

# Percentages describe the analytic sample and use the pooled adult weights.
describe <- function(groups, groups_data) {
  keep <- complete.cases(groups_data)
  counts <- aggregate(
    data.frame(n = rep.int(1L, sum(keep)), weight = sample$pooled_weight[keep]),
    lapply(groups_data, function(x) x[keep]), sum
  )
  totals <- as.list(counts[groups])
  counts$weighted_pct <- 100 * counts$weight / do.call(
    ave, c(list(counts$weight), totals, list(FUN = sum))
  )
  counts$weight <- NULL
  counts
}

characteristics <- lapply(pooled$covariates, function(variable) {
  values <- describe("insurance", list(
    insurance = sample$insurance, level = sample[[variable]]
  ))
  data.frame(variable = variable, values)
})
write.csv(do.call(rbind, characteristics), "results/weighted_characteristics.csv", row.names = FALSE)

year_results <- describe(c("survey_year", "insurance"), list(
  survey_year = sample$survey_year, insurance = sample$insurance,
  no_evaluation = sample$no_evaluation
))
write.csv(year_results, "results/unadjusted_evaluation_by_year.csv", row.names = FALSE)

# Quarter 9 includes the delayed October and November sample, not interview dates.
fields_2025 <- names(read.csv("data/adult25.csv", nrows = 0))
stopifnot("INTV_QRT2" %in% fields_2025)
quarter_2025 <- read.csv(
  "data/adult25.csv", colClasses = ifelse(fields_2025 == "INTV_QRT2", "integer", "NULL")
)$INTV_QRT2
adult_2025 <- pooled$adults$SRVY_YR == 2025
stopifnot(length(quarter_2025) == sum(adult_2025), all(quarter_2025 %in% c(1:3, 9)))
period <- ifelse(quarter_2025 == 9, "Modified quarter 4 (October–November sample)", "Quarters 1–3")
sample_period <- rep(NA_character_, nrow(sample))
sample_period[sample$SRVY_YR == 2025] <- period[pooled$adults$in_domain[adult_2025]]
period_counts <- as.data.frame(table(period = sample_period, insurance = sample$insurance))
write.csv(period_counts, "results/analytic_sample_2025_by_period.csv", row.names = FALSE)

yes_no <- function(x) factor(x, levels = c(2, 1), labels = c("No", "Yes"))

context <- update(
  design, activity_related = yes_no(TBISPORT_A), symptom_profile = yes_no(TBILCDCMG_A)
)
context <- subset(context, !is.na(activity_related) & !is.na(symptom_profile))
fit_adjusted_design(
  context, c(pooled$covariates, "activity_related", "symptom_profile"), "sensitivity_context_symptoms"
)

# Use observed family income, grouped by the poverty threshold, for this complete-case analysis.
socioeconomic <- update(
  design,
  income_to_poverty = cut(
    RATCAT_A, breaks = c(0, 3, 7, 14), labels = c("<100%", "100%–<200%", "≥200%")
  ),
  employed = yes_no(EMPWRKLSW1_A)
)
socioeconomic <- subset(
  socioeconomic, IMPINCFLG_A %in% 0 & !is.na(income_to_poverty) & !is.na(employed)
)
fit_adjusted_design(socioeconomic, pooled$covariates, "sensitivity_income_employment_base")
fit_adjusted_design(
  socioeconomic, c(pooled$covariates, "income_to_poverty", "employed"),
  "sensitivity_income_employment"
)

stable <- subset(
  design,
  (NOTCOV_A %in% 2 & HINOTYR_A %in% 2) |
    (NOTCOV_A %in% 1 & HILAST_A %in% c(0, 2:6))
)
fit_adjusted_design(stable, pooled$covariates, "sensitivity_stable_coverage")

urban <- prepare_nhis_design(
  2024:2025, include_outcome = TRUE, additional_columns = "URBRRL23"
)
urban_design <- update(urban$domain_design, urbanicity = factor(URBRRL23, levels = 1:4))
urban_design <- subset(urban_design, !is.na(urbanicity))
fit_adjusted_design(urban_design, urban$covariates, "sensitivity_urbanicity_base")
fit_adjusted_design(
  urban_design, c(urban$covariates, "urbanicity"), "sensitivity_urbanicity"
)

capture.output(sessionInfo(), file = "results/additional_sensitivities_session.txt")
