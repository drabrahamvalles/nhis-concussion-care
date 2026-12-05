# Reproduce the pilot count after adding the 2025 NHIS cycle.
years <- 2023:2025
files <- file.path("data", paste0("adult", years %% 100L, ".csv"))
columns <- c(
  "SRVY_YR", "HHSTAT_A", "TBILCDCMG_A", "TBIHLSBMC_A",
  "NOTCOV_A", "TBIEVAL_A"
)

count_pilot_year <- function(file, year) {
  if (!file.exists(file)) {
    stop("Could not find ", file, ". Check the data folder.")
  }

  headers <- names(read.csv(file, nrows = 0))
  missing_columns <- setdiff(columns, headers)
  if (length(missing_columns) > 0L) {
    stop("Missing columns in ", file, ": ", paste(missing_columns, collapse = ", "))
  }

  column_types <- ifelse(headers %in% columns, "integer", "NULL")
  adults <- read.csv(
    file, colClasses = column_types, na.strings = c("", "NA")
  )
  if (nrow(adults) == 0L || !all(adults$SRVY_YR %in% year)) {
    stop("Expected a nonempty file containing only survey year ", year, ": ", file)
  }

  # Use TBIEVAL_A only to check whether the response is valid.
  with(adults, sum(
    HHSTAT_A %in% 1 &
      (TBILCDCMG_A %in% 1 | TBIHLSBMC_A %in% 1) &
      NOTCOV_A %in% 1 &
      TBIEVAL_A %in% c(1, 2)
  ))
}

counts <- mapply(count_pilot_year, files, years)
count_2023_2024 <- sum(counts[1:2])
original_count_file <- "results/pilot_count.csv"
if (!file.exists(original_count_file)) {
  stop("Could not find the archived 2023–2024 pilot count: ", original_count_file)
}
original_pilot <- read.csv(original_count_file)
if (
  nrow(original_pilot) != 1L ||
    !isTRUE(original_pilot$survey_years == "2023-2024") ||
    !isTRUE(original_pilot$pilot_n == count_2023_2024)
) {
  stop("The recalculated 2023–2024 count differs from the archived pilot record.")
}

input_hashes <- tools::md5sum(files)
if (anyNA(input_hashes)) {
  stop("Could not calculate a checksum for every input file.")
}

run_time <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
pilot_counts <- data.frame(
  run_time_utc = run_time,
  n_2023_2024 = count_2023_2024,
  n_2025 = unname(counts[3]),
  n_2023_2025 = sum(counts)
)

write.csv(pilot_counts, "results/pilot_count_2025.csv", row.names = FALSE)
writeLines(c(
  paste("Run time (UTC):", run_time),
  "Input file MD5 checksums:",
  paste(names(input_hashes), unname(input_hashes), sep = "  "),
  "",
  capture.output(sessionInfo())
), "results/pilot_2025_run.txt")
print(pilot_counts, row.names = FALSE)
