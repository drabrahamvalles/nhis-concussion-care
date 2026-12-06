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
  "**Table 1.** Percentage of adults with concussion symptoms who received no professional evaluation, by insurance status at interview, United States, 2023–2025",
  "",
  paste0(
    "| Analysis | Total, n | Uninsured, n ",
    "| No evaluation, uninsured, observed % | No evaluation, insured, standardized to uninsured adults, % ",
    "| Difference, pp (95% CI) | CI width, pp |"
  ),
  "|---|---:|---:|---:|---:|---:|---:|",
  unlist(rows, use.names = FALSE),
  "",
  paste(
    "Counts are unweighted. For uninsured adults, the averaged model prediction equals the observed weighted percentage.",
    "For insured adults, percentages are model predictions using the insured coefficient, averaged over the uninsured adults in each sample.",
    "Differences describe an association with insurance status at interview.",
    "Differences are uninsured minus insured, in percentage points (pp); differences and CI widths were calculated from unrounded values.",
    "95% confidence intervals (CIs) use stratified jackknife replicates and a t distribution.",
    "*Restricted to adults whose insurance status had not changed in the previous 12 months, so that insurance at interview matches insurance at injury.",
    "This analysis has its own target population (103 uninsured adults), conditions on coverage history reported after injury,",
    "and its CI exceeds the protocol's 20-point maximum width."
  )
)
output <- file.path("docs", "manuscript_results_table.md")
writeLines(enc2utf8(table_lines), output, useBytes = TRUE)
cat("Table saved to", output, "\n")
