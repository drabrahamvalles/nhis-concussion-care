# NHIS 2023–2024 pilot | Internal protocol v2

columns <- c(
  "HHSTAT_A", "TBILCDCMG_A", "TBIHLSBMC_A", "NOTCOV_A", "TBIEVAL_A",
  "SRVY_YR", "AGEP_A", "SEX_A", "HISP_A", "EDUCP_A",
  "NATUSBORN_A", "REGION"
)

read_adults <- function(file, year) {
  if (!file.exists(file)) {
    stop("Could not find ", file, ". Check the data folder.")
  }
  
  headers <- names(read.csv(file, nrows = 0))
  missing_columns <- setdiff(columns, headers)
  if (length(missing_columns) > 0) {
    stop("Missing columns in ", file, ": ", paste(missing_columns, collapse = ", "))
  }
  
  column_types <- ifelse(headers %in% columns, "integer", "NULL")
  adults <- read.csv(
    file, colClasses = column_types, na.strings = c("", "NA")
  )[columns]
  
  stopifnot(nrow(adults) > 0, all(adults$SRVY_YR %in% year))
  adults
}

adults <- rbind(
  read_adults("data/adult23.csv", 2023),
  read_adults("data/adult24.csv", 2024)
)

# A yes on either symptom question is enough to meet the symptom criterion.
eligible_adults <- subset(
  adults,
  HHSTAT_A %in% 1 &
    (TBILCDCMG_A %in% 1 | TBIHLSBMC_A %in% 1)
)

# Use TBIEVAL_A only to check whether the response is valid.
included_in_count <- with(
  eligible_adults, NOTCOV_A %in% 1 & TBIEVAL_A %in% c(1, 2)
)

pilot_count <- data.frame(
  run_date = Sys.Date(),
  survey_years = "2023-2024",
  pilot_n = sum(included_in_count)
)

# Valid covariate codes for the 2023 and 2024 files.
valid_codes <- list(
  AGEP_A = 18:85, SEX_A = 1:2, HISP_A = 1:2,
  EDUCP_A = 0:10, NATUSBORN_A = 1:2, REGION = 1:4
)

missing_data <- do.call(rbind, lapply(2023:2024, function(year) {
  year_data <- eligible_adults[eligible_adults$SRVY_YR == year, ]
  
  do.call(rbind, lapply(names(valid_codes), function(variable) {
    values <- year_data[[variable]]
    
    data.frame(
      survey_year = year,
      variable = variable,
      denominator = nrow(year_data),
      n_coded_missing = sum(!is.na(values) & !(values %in% valid_codes[[variable]])),
      n_blank = sum(is.na(values))
    )
  }))
}))

dir.create("results", showWarnings = FALSE)
write.csv(pilot_count, "results/pilot_count.csv", row.names = FALSE)
write.csv(missing_data, "results/missing_data.csv", row.names = FALSE)
print(pilot_count, row.names = FALSE)