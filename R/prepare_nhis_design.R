prepare_nhis_design <- function(years, include_outcome = FALSE, additional_columns = character()) {
  if (!requireNamespace("survey", quietly = TRUE)) {
    stop("Install the survey package before running this check.")
  }

  files <- file.path("data", paste0("adult", years %% 100L, ".csv"))
  columns <- unique(c(
    "SRVY_YR", "HHSTAT_A", "TBILCDCMG_A", "TBIHLSBMC_A",
    "NOTCOV_A", "TBIEVAL_A", "AGEP_A", "SEX_A", "HISP_A",
    "EDUCP_A", "NATUSBORN_A", "REGION", "WTFA_A", "PSTRAT", "PPSU",
    additional_columns
  ))

  read_design_year <- function(file, year) {
    headers <- names(read.csv(file, nrows = 0))
    missing_columns <- setdiff(columns, headers)
    if (length(missing_columns) > 0L) {
      stop("Missing columns in ", file, ": ", paste(missing_columns, collapse = ", "))
    }

    column_types <- ifelse(headers %in% columns, "numeric", "NULL")
    data <- read.csv(file, colClasses = column_types, na.strings = c("", "NA"))
    if (nrow(data) == 0L || !all(data$SRVY_YR %in% year)) {
      stop("Expected a nonempty file with survey year ", year, ": ", file)
    }
    data
  }

  adults <- do.call(rbind, Map(read_design_year, files, years))

  # Keep records with either valid evaluation response, then remove the answer.
  adults$valid_evaluation <- adults$TBIEVAL_A %in% c(1, 2)
  adults$evaluation_blank <- is.na(adults$TBIEVAL_A)
  if (include_outcome) {
    adults$no_evaluation <- ifelse(adults$valid_evaluation,
                                   as.integer(adults$TBIEVAL_A == 2), NA_integer_)
  }
  adults$TBIEVAL_A <- NULL

  adults$insurance <- factor(
    adults$NOTCOV_A, levels = 1:2, labels = c("Uninsured", "Insured")
  )
  valid_age <- ifelse(adults$AGEP_A %in% 18:85, adults$AGEP_A, NA_real_)
  adults$age_group <- cut(
    valid_age, breaks = c(18, 35, 50, 65, Inf), right = FALSE,
    labels = c("18–34", "35–49", "50–64", "65+")
  )
  adults$sex <- factor(adults$SEX_A, levels = 1:2, labels = c("Male", "Female"))
  adults$hispanic <- factor(adults$HISP_A, levels = 1:2, labels = c("Yes", "No"))
  adults$survey_year <- factor(adults$SRVY_YR, levels = years)
  adults$us_born <- factor(
    adults$NATUSBORN_A, levels = 1:2, labels = c("Yes", "No")
  )
  adults$region <- factor(
    adults$REGION, levels = 1:4,
    labels = c("Northeast", "Midwest", "South", "West")
  )

  education <- rep(NA_integer_, nrow(adults))
  below_high_school <- adults$EDUCP_A %in% 1:2 |
    (adults$SRVY_YR %in% 2023:2024 & adults$EDUCP_A %in% 0)
  education[below_high_school] <- 1L
  education[adults$EDUCP_A %in% 3:4] <- 2L
  education[adults$EDUCP_A %in% 5:10] <- 3L
  adults$education <- factor(
    education, levels = 1:3,
    labels = c("Below high school", "High school or GED", "Beyond high school")
  )

  covariates <- c(
    "age_group", "sex", "hispanic", "survey_year", "education", "us_born", "region"
  )
  adults$sample_adult <- adults$HHSTAT_A %in% 1
  adults$symptoms_reported <- adults$TBILCDCMG_A %in% 1 | adults$TBIHLSBMC_A %in% 1
  adults$both_symptom_answers_no <- adults$TBILCDCMG_A %in% 2 & adults$TBIHLSBMC_A %in% 2
  adults$eligible <- adults$sample_adult & adults$symptoms_reported
  adults$known_insurance <- !is.na(adults$insurance)
  adults$complete_covariates <- complete.cases(adults[covariates])
  adults$ready_for_covariate_check <- adults$eligible & adults$known_insurance & adults$valid_evaluation
  adults$in_domain <- adults$ready_for_covariate_check & adults$complete_covariates
  if (!any(adults$in_domain)) {
    stop("The pooled analytic domain is empty.")
  }

  if (
    any(!is.finite(adults$WTFA_A) | adults$WTFA_A <= 0) ||
      any(!is.finite(adults$PSTRAT)) || any(!is.finite(adults$PPSU))
  ) {
    stop("The full adult files contain an invalid weight, stratum, or PSU.")
  }

  adults$pooled_weight <- adults$WTFA_A / length(years)
  full_design <- survey::svydesign(
    ids = ~PPSU, strata = ~PSTRAT, weights = ~pooled_weight,
    data = adults, nest = TRUE
  )
  replicate_design <- survey::as.svrepdesign(full_design, type = "JKn")
  domain_design <- subset(replicate_design, in_domain)
  list(adults = adults, covariates = covariates, domain_design = domain_design)
}
