if (!requireNamespace("detectseparation", quietly = TRUE)) {
  stop("Install the detectseparation package before running the primary analysis.")
}

source("R/prepare_nhis_design.R")

run_adjusted_analysis <- function(years, output_name, age_18_64_only = FALSE) {
  prepared <- prepare_nhis_design(years, include_outcome = TRUE)
  design <- prepared$domain_design
  if (age_18_64_only) {
    design <- subset(design, AGEP_A >= 18 & AGEP_A <= 64)
    design$variables$age_group <- droplevels(design$variables$age_group)
  }
  fit_adjusted_design(design, prepared$covariates, output_name)
}

fit_adjusted_design <- function(design, covariates, output_name) {
  domain <- design$variables
  uninsured <- domain$insurance == "Uninsured"
  if (anyNA(domain[c("insurance", "no_evaluation", covariates)])) {
    stop("The analytic domain contains missing model variables.")
  }
  formula <- reformulate(c("insurance", covariates), "no_evaluation")
  predictors <- delete.response(terms(formula))
  observed_matrix <- model.matrix(predictors, domain)

  # Make both predictions for each adult in the uninsured standard population.
  standard <- domain[uninsured, ]
  uninsured_matrix <- model.matrix(predictors, standard)
  standard$insurance[] <- "Insured"
  insured_matrix <- model.matrix(predictors, standard)

  estimate <- function(w, data) {
    positive <- w > 0
    outcome <- data$no_evaluation[positive]
    observed <- observed_matrix[positive, , drop = FALSE]
    if (length(unique(outcome)) < 2L || length(unique(data$insurance[positive])) < 2L) {
      stop("Both response values and both insurance groups must have positive weight.")
    }

    # Zero-weight records cannot affect separation. Positive weights do not
    # change whether the remaining response and predictor patterns separate.
    patterns <- unique(cbind(observed, outcome = outcome))
    separation <- detectseparation::detect_separation(
      x = patterns[, seq_len(ncol(observed)), drop = FALSE],
      y = patterns[, "outcome"], family = binomial()
    )
    if (isTRUE(separation$outcome)) {
      stop("The logistic model has complete or quasi-complete separation.")
    }
    if (!identical(separation$outcome, FALSE) || any(!is.finite(coef(separation)))) {
      stop("The separation check did not return a finite result.")
    }

    fit_weights <- w[positive] / mean(w[positive])
    fit <- glm.fit(observed, outcome, weights = fit_weights, family = quasibinomial())
    if (!fit$converged || fit$rank < ncol(observed) || any(!is.finite(fit$coefficients))) {
      stop("The logistic model did not converge or has unestimated coefficients.")
    }

    p_uninsured <- plogis(drop(uninsured_matrix %*% fit$coefficients))
    p_insured <- plogis(drop(insured_matrix %*% fit$coefficients))
    target_weights <- w[uninsured]
    point <- 100 * c(
      uninsured_pct = weighted.mean(p_uninsured, target_weights),
      insured_pct = weighted.mean(p_insured, target_weights),
      difference_pp = weighted.mean(p_uninsured - p_insured, target_weights)
    )
    if (any(!is.finite(c(p_uninsured, p_insured, point)))) {
      stop("A prediction or standardized contrast was not finite.")
    }
    point
  }

  n_replicates <- ncol(design$repweights)
  log <- data.frame(
    fit = c("Full sample", paste("Replicate", seq_len(n_replicates))),
    status = "not_run", reason = "", warning = ""
  )
  next_fit <- 0L
  record_fit <- function(w, data) {
    next_fit <<- next_fit + 1L
    i <- next_fit
    tryCatch({
      point <- withCallingHandlers(estimate(w, data), warning = function(warning) {
        log$warning[i] <<- paste(c(log$warning[i][nzchar(log$warning[i])],
                                  conditionMessage(warning)), collapse = " | ")
        invokeRestart("muffleWarning")
      })
      log$status[i] <<- "ok"
      point
    }, error = function(error) {
      log$status[i] <<- "failed"
      log$reason[i] <<- conditionMessage(error)
      c(uninsured_pct = NA_real_, insured_pct = NA_real_, difference_pp = NA_real_)
    })
  }

  # Keep a failed fit from being silently omitted from the variance calculation.
  previous_options <- options(na.action = "na.fail")
  on.exit(options(previous_options), add = TRUE)
  estimate_and_variance <- tryCatch(
    survey::withReplicates(design, record_fit), error = identity
  )

  df <- survey::degf(design)
  summary <- data.frame(
    status = "not_estimable", analytic_records = nrow(domain),
    n_uninsured = sum(uninsured), n_insured = sum(!uninsured),
    replicates = n_replicates, failed_fits = sum(log$status == "failed"),
    domain_df = df, mse = design$mse,
    uninsured_no_evaluation_pct = NA_real_, insured_no_evaluation_pct = NA_real_,
    difference_pp = NA_real_, standard_error_pp = NA_real_,
    ci_lower_pp = NA_real_, ci_upper_pp = NA_real_, ci_width_pp = NA_real_,
    meets_precision_rule = NA, reason = ""
  )

  if (summary$failed_fits > 0L) {
    summary$reason <- "One or more model fits failed. See the fit log."
  } else if (inherits(estimate_and_variance, "error")) {
    summary$reason <- conditionMessage(estimate_and_variance)
  } else if (any(log$status != "ok")) {
    summary$reason <- "The model did not run for the full sample and every replicate."
  } else {
    point <- estimate_and_variance
    variance <- attr(point, "var")
    contrast_index <- match("difference_pp", names(point))
    contrast_variance <- variance[contrast_index, contrast_index]
    if (!is.finite(df) || df <= 0 || !is.finite(contrast_variance) || contrast_variance < 0) {
      summary$reason <- "The contrast variance or domain degrees of freedom are invalid."
    } else {
      summary$status <- "estimated"
      summary$uninsured_no_evaluation_pct <- point[["uninsured_pct"]]
      summary$insured_no_evaluation_pct <- point[["insured_pct"]]
      summary$difference_pp <- point[["difference_pp"]]
      summary$standard_error_pp <- sqrt(contrast_variance)
      margin <- qt(0.975, df) * summary$standard_error_pp
      summary$ci_lower_pp <- summary$difference_pp - margin
      summary$ci_upper_pp <- summary$difference_pp + margin
      summary$ci_width_pp <- 2 * margin
      summary$meets_precision_rule <- summary$ci_width_pp <= 20
    }
  }

  dir.create("results", showWarnings = FALSE)
  write.csv(summary, file.path("results", paste0(output_name, ".csv")), row.names = FALSE)
  write.csv(log, file.path("results", paste0(output_name, "_fit_log.csv")), row.names = FALSE)

  cat("Analytic records:", summary$analytic_records, "\n")
  cat("Uninsured:", summary$n_uninsured, "| Insured:", summary$n_insured, "\n")
  cat("JKn replicates:", summary$replicates, "| Failed fits:", summary$failed_fits, "\n")
  if (summary$status == "estimated") {
    cat(sprintf("Adjusted difference (uninsured minus insured): %.2f pp\n", summary$difference_pp))
    cat(sprintf("95%% CI: %.2f to %.2f pp | Width: %.2f pp\n",
                summary$ci_lower_pp, summary$ci_upper_pp, summary$ci_width_pp))
    cat("Meets the 20 pp precision rule:", summary$meets_precision_rule, "\n")
  } else {
    cat("Adjusted estimate unavailable:", summary$reason, "\n")
  }
  invisible(summary)
}
