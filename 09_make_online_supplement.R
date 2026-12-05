# Assemble the supplemental tables from the saved analysis outputs.
read_result <- function(name) read.csv(file.path("results", paste0(name, ".csv")))
count <- function(x) format(x, big.mark = ",", trim = TRUE)
one_decimal <- function(x) sprintf("%.1f", x)
covariate_labels <- c(
  age_group = "Age, years", sex = "Sex", hispanic = "Hispanic ethnicity",
  survey_year = "Survey year", education = "Education",
  us_born = "Born in the United States or a US territory", region = "Census region"
)

markdown_table <- function(title, headings, rows, note = NULL) {
  row_lines <- apply(as.matrix(rows), 1, paste, collapse = " | ")
  c(
    paste("##", title), "",
    paste0("| ", paste(headings, collapse = " | "), " |"),
    paste0("|", paste(c("---", rep("---:", length(headings) - 1L)), collapse = "|"), "|"),
    paste0("| ", row_lines, " |"), "", note, ""
  )
}

flow <- read_result("analytic_sample_flow")
flow_fields <- c(
  adult_file_records = "Public-use Sample Adult records",
  excluded_adult_status = "Sample Adult status did not qualify",
  excluded_both_symptom_answers_no = "Answered no to both symptom questions",
  excluded_symptom_status_indeterminate = "No positive symptom response and classification indeterminate",
  excluded_unknown_insurance = "Unknown insurance coverage",
  excluded_invalid_evaluation_code = "Invalid evaluation response",
  excluded_blank_evaluation = "Blank evaluation response",
  excluded_missing_covariate = "Incomplete model covariates",
  analytic_records = "Included in the primary analysis"
)
by_year <- aggregate(flow[names(flow_fields)], list(year = flow$survey_year), sum)
flow_counts <- t(by_year[names(flow_fields)])
flow_rows <- cbind(unname(flow_fields), apply(cbind(flow_counts, rowSums(flow_counts)), 2, count))
stopifnot(sum(flow$analytic_records) == 2651L)

characteristics <- read_result("weighted_characteristics")
characteristic_rows <- do.call(rbind, lapply(names(covariate_labels), function(variable) {
  part <- characteristics[characteristics$variable == variable, ]
  uninsured <- part[part$insurance == "Uninsured", ]
  insured <- part[part$insurance == "Insured", ]
  stopifnot(identical(uninsured$level, insured$level))
  cbind(
    paste(covariate_labels[[variable]], uninsured$level, sep = " — "),
    sprintf("%s (%s)", count(uninsured$n), one_decimal(uninsured$weighted_pct)),
    sprintf("%s (%s)", count(insured$n), one_decimal(insured$weighted_pct))
  )
}))

missingness <- read_result("analytic_covariate_missingness")
missingness$missing <- missingness$n_blank + missingness$n_coded_missing
missingness <- aggregate(
  cbind(missing, denominator) ~ covariate + insurance, missingness, sum
)
missing_rows <- do.call(rbind, lapply(names(covariate_labels), function(variable) {
  part <- missingness[missingness$covariate == variable, ]
  part <- part[match(c("Uninsured", "Insured", "Unknown"), part$insurance), ]
  c(covariate_labels[[variable]], paste(count(part$missing), count(part$denominator), sep = "/"))
}))

year <- read_result("unadjusted_evaluation_by_year")
year_no <- year[year$no_evaluation == 1, ]
year_rows <- do.call(rbind, lapply(sort(unique(year_no$survey_year)), function(y) {
  part <- year_no[year_no$survey_year == y, ]
  part <- part[match(c("Uninsured", "Insured"), part$insurance), ]
  c(
    y, sprintf("%s (%s)", count(part$n), one_decimal(part$weighted_pct)),
    one_decimal(part$weighted_pct[1] - part$weighted_pct[2])
  )
}))

periods <- read_result("analytic_sample_2025_by_period")
period_counts <- xtabs(Freq ~ period + insurance, data = periods)
period_counts <- period_counts[rev(rownames(period_counts)), c("Uninsured", "Insured")]
period_rows <- cbind(rownames(period_counts), period_counts, rowSums(period_counts))

sensitivity <- c(
  sensitivity_context_symptoms = "Injury context and symptom profile",
  sensitivity_income_employment_base = "Income and employment subset, base model",
  sensitivity_income_employment = "Income and employment subset, added covariates",
  sensitivity_urbanicity_base = "Urbanicity subset, 2024–2025, base model",
  sensitivity_urbanicity = "Urbanicity subset, 2024–2025, added urbanicity",
  sensitivity_stable_coverage = "Stable coverage, 2023–2025"
)
sensitivity_rows <- do.call(rbind, lapply(names(sensitivity), function(name) {
  result <- read_result(name)
  stopifnot(nrow(result) == 1L, result$status %in% c("estimated", "not_estimable"))
  interval <- if (result$status == "estimated") {
    sprintf("%+.1f (%.1f to %.1f)", result$difference_pp, result$ci_lower_pp, result$ci_upper_pp)
  } else {
    "Not estimable"
  }
  width <- if (result$status == "estimated") one_decimal(result$ci_width_pp) else "NA"
  c(
    sensitivity[[name]], count(result$analytic_records), count(result$n_uninsured),
    gsub("([ (]|^)-(?=[0-9])", "\\1−", interval, perl = TRUE), width, count(result$failed_fits)
  )
}))

supplement <- c(
  "# Online Supplement",
  "",
  "Health Insurance and Concussion Evaluation in United States Adults",
  "",
  "## Supplemental Methods",
  "",
  paste(
    "Education was grouped as less than high school, high school or GED, and education beyond high school.",
    "The injury-context sensitivity used sport or physical or recreational activity compared with other contexts",
    "and a binary indicator for reported loss of consciousness, feeling dazed or confused, or a memory gap.",
    "Valid yes or no responses were required for both fields. The symptom indicator did not grade injury severity."
  ),
  "",
  paste(
    "The socioeconomic sensitivity used reported family income (imputation flag 0), expressed as <100%,",
    "100% to <200%, or ≥200% of the poverty threshold, and the NHIS binary recent employment recode.",
    "The employment recode includes certain temporary absences, seasonal or contract work, and unpaid work.",
    "The urbanicity sensitivity used the four public categories of the 2023 NCHS county scheme in 2024–2025.",
    "Both sensitivities compared the original and expanded models on the same complete cases."
  ),
  "",
  paste(
    "Stable coverage was defined using current insurance and the history item applicable to that insurance group.",
    "Currently insured adults had to report no coverage interruption in the previous 12 months.",
    "Currently uninsured adults had to report never having coverage or last having it at least 12 months earlier.",
    "Responses outside these definitions and missing or invalid history items were excluded without recoding skips",
    "from the question for the other insurance group."
  ),
  "",
  paste(
    "The primary and sensitivity analyses used the same model-fitting and jackknife procedures.",
    "Each fit was checked for separation, convergence, and estimable coefficients.",
    "A contrast was marked not estimable if any required fit failed."
  ),
  "",
  "Variable definitions and response codes were checked against the 2023–2025 NHIS Sample Adult codebooks.",
  "",
  markdown_table(
    "Table S1. Sample flow by survey year", c("Step", by_year$year, "Total"), flow_rows,
    "Unweighted counts. Exclusions are applied in order, and each excluded record is counted once."
  ),
  markdown_table(
    "Table S2. Weighted characteristics in the complete-case sample",
    c("Characteristic", "Uninsured, n (%)", "Insured, n (%)"), characteristic_rows,
    "Counts are unweighted. Percentages use pooled adult weights within insurance group. No outcome comparison by Hispanic ethnicity was conducted."
  ),
  markdown_table(
    "Table S3. Missing covariates among eligible adults with a valid evaluation response",
    c("Covariate", "Uninsured", "Insured", "Unknown insurance"), missing_rows,
    "Entries show missing/total, both unweighted. Missing values include blanks and invalid response codes."
  ),
  markdown_table(
    "Table S4. Unadjusted lack of evaluation by survey year",
    c("Year", "Uninsured, n (%)", "Insured, n (%)", "Difference, pp"), year_rows,
    "Counts of adults reporting no evaluation are unweighted. Percentages are survey weighted. Differences are uninsured minus insured and describe each year's analytic sample."
  ),
  markdown_table(
    "Table S5. Complete cases in 2025 by sample period",
    c("Period", "Uninsured", "Insured", "Total"), period_rows,
    "Unweighted counts. The modified fourth quarter pools the delayed October and November samples. It does not identify their original month separately."
  ),
  markdown_table(
    "Table S6. Additional prespecified sensitivity analyses",
    c("Model", "Total, n", "Uninsured, n", "Difference, pp (95% CI)", "CI width, pp", "Failed fits"),
    sensitivity_rows,
    "Differences in model-estimated probabilities are standardized to the uninsured adults in each analysis. Confidence limits and widths are rounded to one decimal. The prespecified precision limit of 20 pp uses the unrounded interval width. pp, percentage points. CI, confidence interval."
  )
)
writeLines(enc2utf8(supplement), "docs/online_supplement.md", useBytes = TRUE)
