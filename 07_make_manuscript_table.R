# Build Table 1 from the saved analysis results.
files <- c(
  "primary_analysis.csv",
  "sensitivity_2023_2024.csv",
  "sensitivity_age_18_64.csv",
  "sensitivity_stable_coverage.csv"
)
labels <- c(
  "Primary analysis, 2023–2025",
  "2023–2024 only",
  "Ages 18–64, 2023–2025",
  "Stable coverage, 2023–2025*"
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
  "**Table 1.** Standardized percentage with no professional evaluation among adults with concussion symptoms, by insurance status at interview, standardized to uninsured adults in each analytic sample, United States, 2023–2025",
  "",
  paste0(
    "| Analysis | Total, n | Uninsured, n ",
    "| Standardized % with no evaluation: uninsured | Standardized % with no evaluation: insured ",
    "| Difference, pp (95% CI) | CI width, pp |"
  ),
  "|---|---:|---:|---:|---:|---:|---:|",
  unlist(rows, use.names = FALSE),
  "",
  paste(
    "Counts are unweighted. Percentages are covariate-adjusted, model-standardized estimates for the uninsured adults in each sample",
    "and describe an association with insurance status at interview. Differences are uninsured minus insured, in percentage points (pp).",
    "95% confidence intervals (CIs) use stratified jackknife replicates and a t distribution.",
    "Differences and widths were calculated from unrounded values.",
    "*The analysis in which insurance at interview corresponds to insurance at injury; it has its own target population",
    "and conditions on coverage history reported after injury."
  )
)
output <- file.path("docs", "manuscript_results_table.md")
writeLines(enc2utf8(table_lines), output, useBytes = TRUE)
cat("Table saved to", output, "\n")
