# Build Table 1 from the saved analysis results.
files <- c(
  "primary_analysis.csv",
  "sensitivity_2023_2024.csv",
  "sensitivity_age_18_64.csv"
)
labels <- c(
  "Primary analysis, 2023–2025",
  "2023–2024 only",
  "Ages 18–64, 2023–2025"
)

rows <- Map(function(file, label) {
  result <- read.csv(file.path("results", file))
  if (nrow(result) != 1L || !isTRUE(result$status == "estimated") ||
      !isTRUE(result$failed_fits == 0L)) {
    stop("Expected one successful estimate in ", file)
  }
  counts <- format(
    c(result$analytic_records, result$n_uninsured), big.mark = ",", trim = TRUE
  )
  interval <- sprintf("%.1f to %.1f", result$ci_lower_pp, result$ci_upper_pp)
  sprintf(
    "| %s | %s | %s | %.1f | %.1f | %+.1f (%s) | %.1f |",
    label, counts[1], counts[2], result$uninsured_no_evaluation_pct,
    result$insured_no_evaluation_pct, result$difference_pp,
    sub("^-", "−", interval), result$ci_width_pp
  )
}, files, labels)

table_lines <- c(
  "# Table 1. Estimated probability of no professional evaluation under each insurance status, standardized to uninsured adults with concussion symptoms in the United States, 2023–2025",
  "",
  paste0(
    "| Analysis | Total, n | Uninsured, n ",
    "| If uninsured, % | If insured, % ",
    "| Adjusted difference, pp (95% CI) | CI width, pp |"
  ),
  "|---|---:|---:|---:|---:|---:|---:|",
  unlist(rows, use.names = FALSE),
  "",
  paste(
    "Counts are unweighted. Both percentages are model estimates for the same uninsured adults in each sample.",
    "Insurance status is set to uninsured or insured in the model, with other characteristics held fixed.",
    "Differences are uninsured minus insured, in percentage points (pp), and describe an association with insurance status at interview.",
    "The 95% confidence intervals (CIs) use stratified jackknife replicates built from NHIS strata and primary sampling units",
    "and a t distribution with domain degrees of freedom. The protocol set a maximum CI width of 20 pp."
  )
)
output <- file.path("docs", "manuscript_results_table.md")
writeLines(enc2utf8(table_lines), output, useBytes = TRUE)
cat("Table saved to", output, "\n")
