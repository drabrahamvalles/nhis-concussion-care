# Descriptive results requested in peer review for the online supplement.
# Run from the project root after placing adult23.csv, adult24.csv and
# adult25.csv in data/. Writes four CSV files to results/:
#   coverage_history_by_insurance.csv    (table S7)
#   indeterminate_screen_reasons.csv     (table S1 note)
#   symptom_profile_by_insurance.csv     (table S2, last rows)
#   unadjusted_evaluation_with_ci.csv    (table S4)
# None of these outputs change the primary analysis.

source("R/prepare_nhis_design.R")

years <- 2023:2025
prepared <- prepare_nhis_design(
  years, include_outcome = TRUE,
  additional_columns = c("HILAST_A", "HINOTYR_A")
)
adults <- prepared$adults
domain <- prepared$domain_design
dir.create("results", showWarnings = FALSE)

insurance_label <- function(x) {
  out <- as.character(x)
  out[is.na(out)] <- "Unknown insurance"
  out
}

# 1. Coverage history (table S7) ---------------------------------------
# Eligible adults with known insurance and a valid evaluation response
# (200 uninsured and 2,500 insured), unweighted.
ready <- adults[adults$ready_for_covariate_check, ]

hilast_label <- function(code) {
  ifelse(is.na(code), "Outside question universe",
  ifelse(code == 0, "Never covered",
  ifelse(code == 1, "Last coverage <12 months ago",
  ifelse(code %in% 2:6, "Last coverage >=12 months ago",
  "Indeterminate (refused, not ascertained or don't know)"))))
}
hinotyr_label <- function(code) {
  ifelse(is.na(code), "Outside question universe",
  ifelse(code == 1, "Time without coverage in previous 12 months",
  ifelse(code == 2, "No time without coverage",
  "Indeterminate (refused, not ascertained or don't know)")))
}

uninsured <- ready[ready$insurance == "Uninsured", ]
insured <- ready[ready$insurance == "Insured", ]
coverage <- rbind(
  data.frame(group = "Uninsured", table(history = hilast_label(uninsured$HILAST_A))),
  data.frame(group = "Insured", table(history = hinotyr_label(insured$HINOTYR_A)))
)
names(coverage)[names(coverage) == "Freq"] <- "n"
coverage$denominator <- ifelse(coverage$group == "Uninsured", nrow(uninsured), nrow(insured))
coverage$pct <- round(100 * coverage$n / coverage$denominator, 1)
write.csv(coverage, "results/coverage_history_by_insurance.csv", row.names = FALSE)

# Check against the counts reported by the first author (uninsured 84/92/13/10/1).
print(coverage)

# 2. Indeterminate symptom screens (table S1 note) ----------------------
# Sample adults with no positive symptom answer who did not answer "no" to both.
answer_label <- function(code) {
  ifelse(is.na(code), "Blank",
  ifelse(code == 2, "No",
  ifelse(code == 7, "Refused",
  ifelse(code == 8, "Not ascertained",
  ifelse(code == 9, "Don't know", "Other code")))))
}
indeterminate <- adults[
  adults$sample_adult & !adults$symptoms_reported & !adults$both_symptom_answers_no,
]
stopifnot(nrow(indeterminate) == 2323)
indeterminate$pattern <- paste0(
  "Probable question: ", answer_label(indeterminate$TBILCDCMG_A),
  "; possible question: ", answer_label(indeterminate$TBIHLSBMC_A)
)
reasons <- as.data.frame(table(
  survey_year = indeterminate$SRVY_YR,
  insurance = insurance_label(indeterminate$insurance),
  pattern = indeterminate$pattern
))
reasons <- reasons[reasons$Freq > 0, ]
names(reasons)[names(reasons) == "Freq"] <- "n"
write.csv(reasons, "results/indeterminate_screen_reasons.csv", row.names = FALSE)

# 3. Probable versus possible TBI by insurance (table S2) ---------------
# Definitions follow Waltzman et al. 2025 (reference 3): probable if yes to
# the loss of consciousness/dazed/memory question, otherwise possible.
domain <- update(
  domain,
  probable_tbi = as.integer(TBILCDCMG_A %in% 1)
)
profile_n <- as.data.frame(table(
  insurance = domain$variables$insurance,
  probable_tbi = domain$variables$probable_tbi
))
profile_pct <- survey::svyby(~probable_tbi, ~insurance, domain, survey::svymean)
profile <- merge(
  profile_n,
  data.frame(insurance = profile_pct$insurance,
             weighted_pct_probable = 100 * profile_pct$probable_tbi),
  by = "insurance"
)
write.csv(profile, "results/symptom_profile_by_insurance.csv", row.names = FALSE)

# 4. Unadjusted differences with confidence intervals (table S4) --------
# Weighted percentages by group, and the crude difference (uninsured minus
# insured) from a survey-weighted linear probability model with jackknife
# variance and t degrees of freedom of each domain.
crude <- function(design, label) {
  pct <- survey::svyby(~no_evaluation, ~insurance, design, survey::svymean)
  counts <- tapply(design$variables$no_evaluation, design$variables$insurance, sum)
  totals <- table(design$variables$insurance)
  fit <- survey::svyglm(no_evaluation ~ insurance, design = design)
  df <- survey::degf(design)
  estimate <- -coef(fit)[["insuranceInsured"]]
  se <- sqrt(vcov(fit)["insuranceInsured", "insuranceInsured"])
  q <- qt(0.975, df)
  data.frame(
    sample = label,
    uninsured_no_eval = counts[["Uninsured"]], uninsured_n = totals[["Uninsured"]],
    uninsured_pct = 100 * pct$no_evaluation[pct$insurance == "Uninsured"],
    insured_no_eval = counts[["Insured"]], insured_n = totals[["Insured"]],
    insured_pct = 100 * pct$no_evaluation[pct$insurance == "Insured"],
    difference_pp = 100 * estimate,
    ci_lower_pp = 100 * (estimate - q * se),
    ci_upper_pp = 100 * (estimate + q * se),
    df = df
  )
}

unadjusted <- rbind(
  crude(domain, "Complete cases, 2023-2025"),
  do.call(rbind, lapply(years, function(y) {
    crude(subset(domain, SRVY_YR == y), paste0("Complete cases, ", y))
  }))
)
write.csv(unadjusted, "results/unadjusted_evaluation_with_ci.csv", row.names = FALSE)
print(unadjusted)

# The pooled complete-case difference should be about 11.4 percentage points,
# and the year-specific point estimates 8.3, 22.5 and 5.5.
writeLines(capture.output(sessionInfo()), "results/supplement_descriptives_session.txt")
