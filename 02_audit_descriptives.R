# NHIS 2023-2025 | Run after recording the pilot decision.
if (!requireNamespace("survey", quietly = TRUE)) {
  stop('Install the survey package once with install.packages("survey").')
}

years <- 2023:2025
plan_fields <- c("MEDICARE_A", "MEDICAID_A", "PRIVATE_A", "CHIP_A",
                 "OTHPUB_A", "OTHGOV_A", "MILITARY_A")
columns <- c("SRVY_YR", "HHSTAT_A", "WTFA_A", "PSTRAT", "PPSU",
             "TBILCDCMG_A", "TBIHLSBMC_A", "TBIEVAL_A", "NOTCOV_A",
             "HILAST_A", plan_fields, "IHS_A")

read_adults <- function(year) {
  name <- sprintf("adult%02d.csv", year %% 100)
  paths <- file.path(c("data", "DATA"), name)
  paths <- paths[file.exists(paths)]
  if (!length(paths)) stop("Missing ", name, " in data/ or DATA/. Open the RStudio project.")
  file <- paths[1]
  headers <- names(read.csv(file, nrows = 0))
  missing_columns <- setdiff(columns, headers)
  if (length(missing_columns)) {
    stop(name, " is missing: ", paste(missing_columns, collapse = ", "))
  }
  types <- ifelse(headers %in% columns, "numeric", "NULL")
  rows <- read.csv(file, colClasses = types, na.strings = c("", "NA"))[columns]
  stopifnot(nrow(rows) > 0, all(rows$SRVY_YR %in% year))
  rows
}

adults <- do.call(rbind, lapply(years, read_adults))
adults$eligible <- with(adults, HHSTAT_A %in% 1 &
                         (TBILCDCMG_A %in% 1 | TBIHLSBMC_A %in% 1))
adults$valid_eval <- adults$TBIEVAL_A %in% 1:2
adults$no_eval <- ifelse(adults$valid_eval, as.integer(adults$TBIEVAL_A == 2), NA)
adults$valid_insurance <- adults$NOTCOV_A %in% 1:2
adults$insurance <- factor(ifelse(adults$valid_insurance, adults$NOTCOV_A, 0),
                           levels = c(1, 2, 0),
                           labels = c("Uninsured", "Insured", "Unknown"))

response_label <- function(x, codes, labels, blank = "Blank in universe") {
  result <- labels[match(x, codes)]
  result[!is.na(x) & is.na(result)] <- "Unexpected code"
  result[is.na(x)] <- blank
  factor(result, levels = c(labels, blank, "Unexpected code"))
}

adults$evaluation <- response_label(
  adults$TBIEVAL_A, c(1, 2, 7, 8, 9),
  c("Evaluated", "Not evaluated", "Refused", "Not ascertained", "Don't know")
)

# The insurance recode and the routing into HILAST_A are distinct.
route_fields <- c(plan_fields, "IHS_A")
route_values <- c(rep(3, length(plan_fields)), 2)
matches <- Map(function(field, target) adults[[field]] == target,
               route_fields, route_values)
adults$hilast_universe <- adults$HHSTAT_A %in% 1 & Reduce(`&`, matches)
hilast <- as.character(response_label(
  adults$HILAST_A, 0:9,
  c("Never", "Less than 1 year", "1 to less than 2 years",
    "2 to less than 3 years", "3 to less than 5 years",
    "5 to less than 10 years", "10 years or more", "Refused",
    "Not ascertained", "Don't know")
))
blank <- is.na(adults$HILAST_A)
hilast[blank & adults$hilast_universe %in% FALSE] <- "Blank outside universe"
hilast[blank & is.na(adults$hilast_universe)] <- "Blank with unknown routing"
adults$hilast <- hilast

adults$profile <- with(adults, ifelse(
  TBILCDCMG_A %in% 1 & TBIHLSBMC_A %in% 1, "Both domains",
  ifelse(TBILCDCMG_A %in% 1 & TBIHLSBMC_A %in% 2, "LOC/confusion/memory only",
         ifelse(TBILCDCMG_A %in% 2 & TBIHLSBMC_A %in% 1,
                "Headache/sensory/balance/mood only",
                "One positive, other response indeterminate"))
))

included <- subset(adults, eligible & valid_eval & valid_insurance)
pilot_check <- as.data.frame(
  table(year = factor(included$SRVY_YR[included$NOTCOV_A == 1], levels = years)),
  responseName = "n_uninsured_valid"
)
observed <- c(sum(pilot_check$n_uninsured_valid[1:2]),
              pilot_check$n_uninsured_valid[3], sum(pilot_check$n_uninsured_valid))
print(pilot_check, row.names = FALSE)
if (!all(observed == c(139, 61, 200))) {
  stop("Counts differ from the recorded pilot (139 / 61 / 200). Check file versions.")
}

as_counts <- function(data, fields) {
  as.data.frame(table(data[fields], useNA = "ifany"), responseName = "n")
}
eligible_adults <- subset(adults, eligible)
eval_reasons <- as_counts(subset(eligible_adults, !valid_eval),
                          c("SRVY_YR", "insurance", "evaluation"))
eval_reasons <- subset(eval_reasons, !evaluation %in% c("Evaluated", "Not evaluated"))
coverage_history <- as_counts(subset(eligible_adults, NOTCOV_A %in% 1),
                              c("SRVY_YR", "hilast_universe", "hilast"))
# table() retains missing routing as a separate level when present.
profiles <- as_counts(eligible_adults, c("SRVY_YR", "insurance", "profile"))

output_dir <- file.path("results", "02_audit")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write_result <- function(x, name) {
  write.csv(x, file.path(output_dir, paste0(name, ".csv")), row.names = FALSE)
}
write_result(pilot_check, "pilot_check")
write_result(eval_reasons, "tbieval_indeterminate_reasons")
write_result(coverage_history, "hilast_breakdown")
write_result(profiles, "symptom_profiles")

# Generate JKn weights on the complete Sample Adult files before subsetting.
adults$pooled_weight <- adults$WTFA_A / length(years)
stopifnot(all(is.finite(adults$pooled_weight) & adults$pooled_weight > 0))
design <- survey::svydesign(ids = ~PPSU, strata = ~PSTRAT,
                            weights = ~pooled_weight, data = adults, nest = TRUE)
replicates <- survey::as.svrepdesign(design, type = "JKn", mse = TRUE)
domain <- subset(replicates, eligible & valid_eval & valid_insurance)

crude_rd <- function(w, data) {
  rate <- function(code) {
    group <- data$NOTCOV_A == code
    if (sum(w[group]) <= 0) stop("A replicate has no positive weight in one insurance group.")
    100 * weighted.mean(data$no_eval[group], w[group])
  }
  uninsured <- rate(1)
  insured <- rate(2)
  c(uninsured_pct = uninsured, insured_pct = insured, difference_pp = uninsured - insured)
}

est <- survey::withReplicates(domain, crude_rd)
df <- survey::degf(domain)
stopifnot(df > 0)
point <- stats::coef(est)
se <- sqrt(diag(stats::vcov(est)))
half_width <- stats::qt(0.975, df) * se
crude <- data.frame(
  measure = names(point), estimate = unname(point), se = unname(se),
  lower_95 = unname(point - half_width), upper_95 = unname(point + half_width),
  df = df, n_uninsured = sum(included$NOTCOV_A == 1),
  n_insured = sum(included$NOTCOV_A == 2)
)
stopifnot(isTRUE(all.equal(crude$estimate[1] - crude$estimate[2], crude$estimate[3])))
write_result(crude, "pooled_crude_no_evaluation")
message("Finished. CSVs are in ", output_dir)
