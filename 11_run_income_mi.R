# Exploratory income sensitivity using the ten official NHIS Adultinc implicates.
# Run from the project root. The primary analysis helpers must be in R/.
source("R/run_adjusted_analysis.R")

read_columns <- function(path, columns, character_columns = character()) {
  header <- names(read.csv(path, nrows = 0))
  missing <- setdiff(columns, header)
  if (length(missing)) stop(path, " lacks: ", paste(missing, collapse = ", "))
  types <- rep("NULL", length(header))
  types[header %in% columns] <- "numeric"
  types[header %in% character_columns] <- "character"
  read.csv(path, colClasses = types, na.strings = c("", "NA"))[columns]
}

person_key <- function(year, hhx) paste(year, trimws(as.character(hhx)), sep = ":")

prepare_with_hhx <- function(years) {
  # Use the existing design builder and its additional-columns argument.
  # Override the CSV reader only for this copy of the builder, because
  # HHX is text and the builder normally imports additional fields as numeric.
  prepare <- prepare_nhis_design
  reader_env <- new.env(parent = environment(prepare))
  reader_env$read.csv <- function(file, ..., colClasses = NA) {
    if (is.character(colClasses) && length(colClasses) > 1L) {
      header <- names(utils::read.csv(file, nrows = 0))
      stopifnot(length(header) == length(colClasses), "HHX" %in% header)
      colClasses[match("HHX", header)] <- "character"
    }
    utils::read.csv(file, ..., colClasses = colClasses)
  }
  environment(prepare) <- reader_env
  prepare(years, include_outcome = TRUE, additional_columns = "HHX")
}

run_income_mi <- function() {
  years <- 2023:2025
  implicates <- 1:10
  prepared <- prepare_with_hhx(years)
  design <- prepared$domain_design
  domain <- design$variables
  stopifnot(all(c("SRVY_YR", "HHX") %in% names(domain)),
            is.character(domain$HHX), !anyNA(domain[c("SRVY_YR", "HHX")]),
            all(nzchar(trimws(domain$HHX))))
  keys <- person_key(domain$SRVY_YR, domain$HHX)
  stopifnot(!anyDuplicated(keys))

  income <- do.call(rbind, lapply(years, function(year) {
    path <- file.path("data", sprintf("adultinc%02d.csv", year %% 100))
    fields <- c("HHX", "IMPNUM_A", "RATCAT_A")
    header <- names(utils::read.csv(path, nrows = 0))
    if ("SRVY_YR" %in% header) fields <- c("SRVY_YR", fields)
    rows <- read_columns(path, fields, "HHX")
    # The files are distributed by year, including files without SRVY_YR.
    if (!"SRVY_YR" %in% fields) rows$SRVY_YR <- rep.int(year, nrow(rows))
    stopifnot(nrow(rows) > 0, !anyNA(rows[c("SRVY_YR", "HHX", "IMPNUM_A")]),
              all(rows$SRVY_YR == year),
              setequal(unique(rows$IMPNUM_A), implicates))
    rows$key <- person_key(rows$SRVY_YR, rows$HHX)
    rows
  }))

  income_categories <- vapply(implicates, function(m) {
    imp <- income[income$IMPNUM_A == m, , drop = FALSE]
    stopifnot(!anyDuplicated(imp$key))
    index <- match(keys, imp$key)
    if (anyNA(index)) stop("Analytic records without an Adultinc match in imputation ", m)
    codes <- imp$RATCAT_A[index]
    invalid <- !(codes %in% 1:14)
    if (any(invalid)) {
      stop("Invalid or missing RATCAT_A in imputation ", m, ": ",
           paste(unique(codes[invalid]), collapse = ", "))
    }
    codes
  }, numeric(nrow(domain)))

  message("Linked ", nrow(domain), " adults in all ", length(implicates), " imputations.")
  log_prefix <- "income_mi"
  baseline <- fit_adjusted_design(design, prepared$covariates, paste0(log_prefix, "_baseline"))
  if (baseline$status != "estimated") stop("The baseline model failed. Review its fit log.")

  fits <- do.call(rbind, lapply(implicates, function(m) {
    message("Income imputation ", m, " of ", length(implicates))
    imputed_design <- design
    # RATCAT_A 01-03 is <100%, 04-07 is 100%-<200%, and 08-14 is >=200%.
    imputed_design$variables$income_ratio_group <- cut(
      income_categories[, m], breaks = c(0, 3, 7, 14),
      labels = c("Below 100%", "100% to below 200%", "200% or above")
    )
    fit <- fit_adjusted_design(
      imputed_design, c(prepared$covariates, "income_ratio_group"),
      sprintf("%s_imp%02d", log_prefix, m)
    )
    cbind(imputation = m, fit)
  }))
  write.csv(fits, "results/income_mi_by_imputation.csv", row.names = FALSE)
  stopifnot(all(fits$analytic_records == baseline$analytic_records),
            all(fits$n_uninsured == baseline$n_uninsured),
            all(fits$n_insured == baseline$n_insured),
            all(fits$domain_df == baseline$domain_df))
  if (any(fits$status != "estimated")) {
    stop("At least one imputed model failed. Review income_mi_by_imputation.csv and the fit logs.")
  }

  # Rubin's rules on the adjusted difference in percentage points.
  m <- nrow(fits)
  q_bar <- mean(fits$difference_pp)
  within <- mean(fits$standard_error_pp^2)
  between <- var(fits$difference_pp)
  total <- within + (1 + 1 / m) * between
  stopifnot(is.finite(total), within > 0)
  lambda <- (1 + 1 / m) * between / total
  # Barnard-Rubin degrees of freedom using the complete-data survey df.
  complete_df <- baseline$domain_df
  old_df <- if (lambda == 0) Inf else (m - 1) / lambda^2
  observed_df <- ((complete_df + 1) / (complete_df + 3)) * complete_df * (1 - lambda)
  df <- 1 / (1 / old_df + 1 / observed_df)
  margin <- qt(0.975, df) * sqrt(total)

  result <- data.frame(
    analytic_records = baseline$analytic_records,
    n_uninsured = baseline$n_uninsured, n_insured = baseline$n_insured,
    imputations = m, baseline_difference_pp = baseline$difference_pp,
    difference_pp = q_bar, change_from_baseline_pp = q_bar - baseline$difference_pp,
    within_variance = within, between_variance = between,
    standard_error_pp = sqrt(total), df = df,
    lower_95_pp = q_bar - margin, upper_95_pp = q_bar + margin
  )
  write.csv(result, "results/income_mi_summary.csv", row.names = FALSE)
  print(result, row.names = FALSE)
  message("Finished. See results/income_mi_summary.csv")
  invisible(result)
}

run_income_mi()
