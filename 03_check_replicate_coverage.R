# Check insurance-group support by covariate level before fitting the model.
source("R/prepare_nhis_design.R")
prepared <- prepare_nhis_design(2023:2025)
adults <- prepared$adults
covariates <- prepared$covariates
domain_design <- prepared$domain_design
domain <- domain_design$variables
positive_weights <- weights(domain_design, type = "analysis") > 0

coverage_cells <- function(variable, insurance, positive_weights) {
  cells <- expand.grid(
    level = levels(variable), insurance = levels(insurance),
    stringsAsFactors = FALSE
  )
  membership <- vapply(seq_len(nrow(cells)), function(i) {
    variable == cells$level[i] & insurance == cells$insurance[i]
  }, logical(length(variable)))

  by_replicate <- crossprod(membership, positive_weights)
  cells$n_full_sample <- colSums(membership)
  cells$min_n_positive_weight <- apply(by_replicate, 1, min)
  cells$n_replicates_with_zero <- rowSums(by_replicate == 0)
  cells
}

coverage_check <- do.call(rbind, lapply(covariates, function(variable) {
  cells <- coverage_cells(domain[[variable]], domain$insurance, positive_weights)
  data.frame(covariate = variable, cells)
}))

# Count each exclusion at the first applicable step.
coverage_status <- ifelse(adults$known_insurance, as.character(adults$insurance), "Unknown")
groups <- list(survey_year = adults$survey_year, insurance = coverage_status)
sample_flow <- with(adults, aggregate(data.frame(
  adult_file_records = rep(1L, nrow(adults)),
  excluded_adult_status = !sample_adult,
  excluded_both_symptom_answers_no = sample_adult & !symptoms_reported &
    both_symptom_answers_no,
  excluded_symptom_status_indeterminate = sample_adult & !symptoms_reported &
    !both_symptom_answers_no,
  excluded_unknown_insurance = eligible & !known_insurance,
  excluded_invalid_evaluation_code = eligible & known_insurance &
    !adults$valid_evaluation & !adults$evaluation_blank,
  excluded_blank_evaluation = eligible & known_insurance & adults$evaluation_blank,
  excluded_missing_covariate = ready_for_covariate_check & !complete_covariates,
  analytic_records = adults$in_domain
), by = groups, FUN = sum))
exclusion_columns <- startsWith(names(sample_flow), "excluded_")
stopifnot(
  all(rowSums(sample_flow[exclusion_columns]) + sample_flow$analytic_records ==
        sample_flow$adult_file_records),
  sum(sample_flow$analytic_records) == nrow(domain)
)

# Report covariate missingness among eligible adults with a valid evaluation answer.
raw_covariates <- setNames(
  c("AGEP_A", "SEX_A", "HISP_A", "SRVY_YR", "EDUCP_A", "NATUSBORN_A", "REGION"),
  covariates
)
valid_response_domain <- adults$eligible & adults$valid_evaluation
missingness_groups <- lapply(groups, function(group) group[valid_response_domain])
covariate_missingness <- do.call(rbind, lapply(covariates, function(variable) {
  missing <- is.na(adults[[variable]][valid_response_domain])
  blank <- is.na(adults[[raw_covariates[[variable]]]][valid_response_domain])
  counts <- aggregate(data.frame(
    denominator = rep(1L, length(missing)),
    n_blank = blank,
    n_coded_missing = missing & !blank
  ), by = missingness_groups, FUN = sum)
  data.frame(covariate = variable, counts)
}))
age_year_support <- as.data.frame(
  xtabs(~ age_group + survey_year + insurance, data = domain),
  responseName = "n"
)
stopifnot(sum(age_year_support$n) == nrow(domain))

dir.create("results", showWarnings = FALSE)
write.csv(coverage_check, "results/replicate_coverage_check.csv", row.names = FALSE)
write.csv(age_year_support, "results/age_year_insurance_support.csv", row.names = FALSE)
write.csv(sample_flow, "results/analytic_sample_flow.csv", row.names = FALSE)
write.csv(covariate_missingness, "results/analytic_covariate_missingness.csv",
          row.names = FALSE)
cat("Analytic records:", nrow(domain), "\n")
cat("JKn replicates:", ncol(positive_weights), "\n")
print(table(domain$insurance))
cat("Covariate-by-insurance cells with zero support in any replicate:",
    sum(coverage_check$n_replicates_with_zero > 0), "\n")
cat("Adults excluded for missing covariates:",
    sum(sample_flow$excluded_missing_covariate), "\n")
